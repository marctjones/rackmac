#lang racket/base
;; Recovery store (#74): a snapshot of every modified document's text plus enough metadata to
;; reopen it (original path or its display name, the time, its Language and its cursor), kept
;; under <config dir>/recovery/ -- never next to the user's own files, so a folder synced by
;; iCloud/Dropbox never picks it up (docs/REPLAN.md S3, "the recovery store lives in the
;; config dir"). Written atomically (temp file, then rename, via fileio.rkt's
;; safe-write-bytes!, the same mechanism a real Save uses).
;;
;; An autosave timer (#75) debounces per document: each edit restarts a one-shot timer at the
;; `autosave-interval` setting (off when #f), matching buffer.rkt's own highlight-timer
;; pattern; when it fires, a still-modified document's snapshot is (re)written. Saving, or
;; closing a document that is no longer modified, deletes its snapshot (#76), and so does
;; Don't Save, as in Word and Pages -- on quit only once the whole quit is confirmed.
;;
;; On launch (#77), any snapshots left behind (a crash or `kill -9`) are offered back through `recover-on-launch!`, which asks `recovery-decide!` (a parameter,
;; like commands.rkt's confirm-* dialogs) what to do with each one, so tests and scripts can
;; answer without the real window.
;;
;; A tab in the new text engine (text-engine/document.rkt; TEXT-ENGINE-DESIGN §8 Phase 3 item 4) is
;; backed up off the GUI thread: the timer takes the state's immutable text and the caret (O(1)),
;; a worker thread writes them to a temporary file, and the GUI thread renames it into place, only
;; if nothing (a Save, Don't Save) made the backup stale meanwhile. Its backup keeps the text and the
;; file's encoding apart (the `format` field and a UTF-8 payload, below), so it never encodes the
;; text as the file is and a Latin-1 file holding a character Latin-1 lacks still has a backup.
(require racket/class racket/gui/base racket/path racket/file racket/os racket/list racket/port racket/system
         "hook.rkt" "settings.rkt" "platform.rkt" "fileio.rkt" "editor.rkt" "mode.rkt"
         (only-in "text-lib.rkt" text-length text-byte-length text-ref-string)
         (only-in "text-engine/document.rkt" engine-document-of)
         (only-in "buffer.rkt" claimed-engine-language/ancestors)
         (only-in "backup-restorers.rkt" backup-restorer-ref)
         (only-in "eval.rkt" failed-builtin-extensions builtins-wanted)
         (only-in "buffer-caret.rkt" buffer-selection-or-false text-model-document)
         (only-in "ui/layout.rkt" dialog-border dialog-spacing bar-spacing)
         (only-in "ui/controls/main.rkt" label-control% checkbox-control% button-control% focus-margin))
(provide (struct-out snapshot) recovery-dir list-snapshots delete-snapshot! make-recovery-dialog
         recovery-decide! recover-on-launch! enable-autosave-recovery! add-hooks-or-none!
         snapshot-buffer! autosave-buffer! forget-buffer-snapshot! buffer-recovery-id
         autosave-in-flight? backup-slice-chars)

(define-setting autosave-interval
  #:contract (lambda (v) (or (not v) (and (real? v) (positive? v))))
  #:default 30
  #:doc "How often Rackmac saves an automatic backup of a document's unsaved changes, in seconds. Off (#f) turns autosave off."
  #:category "Files")

;; ---- the store on disk -----------------------------------------------------------------

;; path/name/mode/cursor mirror a document's identity closely enough to reopen it: `path` is
;; #f for a document that has never been saved (an "untitled" tab); `name` is always set, so
;; an untitled document still has something to show in the recovery list. `#:prefab` so `write`
;; and `read` round-trip it directly, with no custom (de)serializer to keep in sync.
;;
;; `file-mtime` is the file's modify-seconds when the snapshot was taken (#f when there was no
;; file on disk yet), so a restore can tell whether the file was changed elsewhere since and
;; must not be overwritten by Save. `owner` is the process id of the Rackmac that wrote it, so
;; a second running Rackmac never offers (or discards) the first one's live backups.
;; Snapshots written before these two fields existed have 7 fields; read-snapshot upgrades them
;; with file-mtime 'unknown and owner #f (see stale-reason for what 'unknown means).
;; `text` is the document's text, or, for a Language whose file is not its text, the bytes its
;; codec's save half made (buffer% `backup-contents`, DESIGN.md §1, Shared foundations item 2);
;; a restore hands it back through the same Language (`restore-backup!`).
;;
;; `format` (#f in snapshots written before it, and for every tab but the new engine's) says the
;; text and the file's encoding are kept apart: (list encoding eol byte-count), the encoding and
;; line endings the file is saved with, and the text itself as UTF-8 after the datum (a newline,
;; then byte-count bytes), never encoded as the file is. In memory `text` is then the text; on
;; disk the datum holds "" in its place. A payload shorter or longer than byte-count is a damaged
;; file. Writing the payload raw, a slice at a time, is what lets a worker thread write a 100 MB
;; text without holding the GUI thread (no escaping, no one large string; §8 Phase 3's measurement).
(struct snapshot (id path name mode cursor saved-at text file-mtime owner format) #:prefab)

(define (recovery-dir) (build-path (config-dir) "recovery"))
(define (snapshot-file-path id) (build-path (recovery-dir) (format "~a.rktd" id)))

(define id-counter 0)
(define (fresh-id!)
  (set! id-counter (add1 id-counter))
  (format "~a-~a" (current-milliseconds) id-counter))

;; A document keeps the same recovery id for its whole life (a weak table: a closed document's
;; id does not keep it alive), so repeated autosaves overwrite one file instead of piling up.
(define ids (make-weak-hasheq))
;; A document has an id only once a snapshot of it has actually been written, so the id is
;; also the proof that a backup exists on disk (tests/recovery-worker.rkt waits on it).
(define (buffer-recovery-id b) (hash-ref ids b #f))

;; Snapshots hold what the user typed, so the store is private: folder 0700, files 0600, whatever the umask (an existing
;; folder only loses group/other bits). Windows has no such modes; its per-user profile folder's ACL keeps it private.
(define posix-modes? (not (eq? (system-type 'os) 'windows)))
(define (ensure-recovery-dir!)
  (define d (recovery-dir))
  (unless (directory-exists? d) (make-directory* d))
  (define bits (file-or-directory-permissions d 'bits))
  (unless (or (not posix-modes?) (zero? (bitwise-and bits #o077)))
    (file-or-directory-permissions d (bitwise-and bits #o700))))

(define (write-snapshot! s)
  (ensure-recovery-dir!)
  (define out (open-output-bytes))
  (write s out)
  (safe-write-bytes! (snapshot-file-path (snapshot-id s)) (get-output-bytes out) #:permissions (and posix-modes? #o600)))

;; ---- the payload format: written by any thread, put in place by the GUI thread ----

;; Characters per slice of the text written at a time: each slice is one short-lived string, so the
;; writer never holds one large string (a pause for the collector) and yields between slices.
(define backup-slice-chars 65536)

;; Writes s's datum (format filled in, text "") and then `text` (a rackmac-text text, immutable) as
;; UTF-8 to a new temporary file in the recovery folder, private (0600) before any text goes in.
;; -> the temporary file's path. Runs on the worker thread; touches no tab, state or GUI object.
(define (write-payload-temp! s text)
  (define dir (recovery-dir))
  (define tmp (make-temporary-file (string-append "." (snapshot-id s) ".~a.tmp") #f dir))
  (with-handlers ([(lambda (e) #t) (lambda (e) (when (file-exists? tmp) (delete-file tmp)) (raise e))])
    (when posix-modes? (file-or-directory-permissions tmp #o600))
    (call-with-output-file tmp #:exists 'truncate
      (lambda (o)
        (write (struct-copy snapshot s [text ""]) o)
        (newline o)
        (define n (text-length text))
        (let loop ([a 0])
          (when (< a n)
            (define b (min n (+ a backup-slice-chars)))
            (write-string (text-ref-string text a b) o)
            (unless (eq? (current-thread) gui-thread) (sleep 0))   ; let the GUI thread run
            (loop b)))))
    tmp))
(define gui-thread (current-thread))

;; Puts a written temporary file in place as s's snapshot file (a rename: atomic, as Save's is).
(define (commit-temp! tmp id)
  (rename-file-or-directory tmp (snapshot-file-path id) #t))

;; For a tab in the new engine: its snapshot (text: the state's immutable text) and that text, taken
;; on the GUI thread in O(1). #f for any other tab.
(define (engine-capture b id)
  (define d (engine-document-of b))
  (and d
       (let-values ([(text caret) (send d backup-source)])
         (define p (send b get-path))
         (snapshot id (and p (path->string p)) (send b get-name) (send b get-mode)
                   caret (current-seconds) text (and p (file-seconds p)) (getpid)
                   (list (send b local-ref 'encoding 'utf-8) (send b local-ref 'eol "\n") (text-byte-length text))))))

(define (delete-snapshot! id)
  (define p (snapshot-file-path id))
  (when (file-exists? p)
    (with-handlers ([exn:fail? (lambda (e) (report-error! 'recovery e))]) (delete-file p))))

;; Moves a snapshot file aside (never deletes it: it may still hold text worth digging out by
;; hand) and says so in the Activity log.
(define (quarantine! p why)
  (define aside (string->path (format "~a.corrupt-~a" (path->string p) (current-seconds))))
  (with-handlers ([exn:fail? void]) (rename-file-or-directory p aside #t))
  (report-error! 'recovery (format "~a: ~a; moved aside to ~a" (path->string p) why (path->string aside))))

;; The id names the snapshot's own file (delete-snapshot! builds a path from it), so it must be
;; exactly that file's name: never a path of its own.
(define (valid-snapshot-fields? p id path name mode cursor saved-at text file-mtime owner fmt)
  (and (string? id) (regexp-match? #px"^[A-Za-z0-9_-]+$" id)
       (equal? (path->string (file-name-from-path p)) (format "~a.rktd" id))
       (or (not path) (and (string? path) (absolute-path? path)))
       (string? name) (symbol? mode) (exact-nonnegative-integer? cursor) (real? saved-at)
       (or (string? text) (bytes? text))
       (or (not file-mtime) (eq? file-mtime 'unknown) (exact-integer? file-mtime))
       (or (not owner) (exact-positive-integer? owner))
       (or (not fmt)
           (and (list? fmt) (= (length fmt) 3) (symbol? (car fmt)) (string? (cadr fmt))
                (exact-nonnegative-integer? (caddr fmt)) (string? text)))))

;; The payload after a datum whose format says there is one: exactly byte-count bytes of UTF-8 and
;; then the end of the file, or #f.
(define (read-payload in fmt)
  (define n (caddr fmt))
  (and (eqv? (read-char in) #\newline)
       (let ([bs (read-bytes n in)])          ; #"" when n is 0 (an emptied document), never eof
         (and (bytes? bs) (= (bytes-length bs) n)
              (eof-object? (peek-byte in))
              (bytes->string/utf-8 bs #\uFFFD)))))

;; A snapshot read from `p`, or #f (after quarantining the file, in the spirit of store.rkt's
;; corruption handling) when it is not a readable snapshot with fields of the right types -- a
;; half-written or hand-edited file must never crash startup.
(define (read-snapshot p)
  (define-values (v payload)
    (with-handlers ([exn:fail? (lambda (e) (values e #f))])
      (call-with-input-file p
        (lambda (in)
          (define v (read in))
          (define fields (and (eq? (prefab-struct-key v) 'snapshot) (cdr (vector->list (struct->vector v)))))
          (define fmt (and fields (= (length fields) 10) (list-ref fields 9)))
          (values v (and (list? fmt) (= (length fmt) 3) (exact-nonnegative-integer? (caddr fmt))
                         (or (read-payload in fmt) 'damaged)))))))
  (define fields (and (eq? (prefab-struct-key v) 'snapshot) (cdr (vector->list (struct->vector v)))))
  (define all-fields
    (and fields (not (eq? payload 'damaged))
         (case (length fields)
           [(10) (if payload (list-set fields 6 payload) fields)]
           [(9) (append fields (list #f))]                   ; written before format
           [(7) (append fields (list 'unknown #f #f))]       ; written before file-mtime/owner
           [else #f])))
  (cond
    [(and all-fields (apply valid-snapshot-fields? p all-fields))
     (apply snapshot (list-set all-fields 3 (renamed-language (list-ref all-fields 3))))]
    [else (quarantine! p "not a valid recovery snapshot") #f]))

;; A backup written before wave 3's rename (R) may name an engine Language by its name then: the old
;; name with "-engine" before "-mode" (Markdown's, a code Language's), or plain text's, "plain-text" with
;; it. It is read as the Language's name now, so the tab comes back in its own Language, not Plain Text.
;; Read-time only: nothing on disk changes. The suffix is built from parts so that
;; tools/rename-engine-languages.rkt, which renames every such name in the code, leaves this alone.
(define pre-rename-suffix (string-append "-engine" "-mode"))
(define (renamed-language m)
  (define s (symbol->string m))
  (define n (string-length pre-rename-suffix))
  (define k (- (string-length s) n))
  (cond
    [(not (and (> k 0) (string=? (substring s k) pre-rename-suffix))) m]
    [(find-mode m) m]                                   ; a Language of that name now (an extension's)
    [(string=? s (string-append "plain-text" pre-rename-suffix)) 'text-mode]
    [else (string->symbol (string-append (substring s 0 k) "-mode"))]))

;; Quarantined files are kept for a while in case someone wants to dig text out of them by
;; hand, then removed, so the private store does not grow forever. The age comes from the
;; seconds in the name (when it was moved aside), not the file's own time.
(define corrupt-keep-seconds (* 30 24 60 60))
(define (prune-corrupt-files!)
  (define cutoff (- (current-seconds) corrupt-keep-seconds))
  (for ([p (in-list (directory-list (recovery-dir) #:build? #t))])
    (define m (regexp-match #rx"[.]corrupt-([0-9]+)$" (path->string p)))
    (when (and m (< (string->number (cadr m)) cutoff))
      (with-handlers ([exn:fail? (lambda (e) (report-error! 'recovery e))]) (delete-file p))))
  ;; a backup being written when Rackmac stopped leaves its temporary file (the snapshot before it
  ;; is still in place); one a day old is no running Rackmac's
  (define tmp-cutoff (- (current-seconds) (* 24 60 60)))
  (for ([p (in-list (directory-list (recovery-dir) #:build? #t))]
        #:when (regexp-match? #rx"^[.].*[.]tmp$" (path->string (file-name-from-path p))))
    (with-handlers ([exn:fail? void])
      (when (< (file-or-directory-modify-seconds p) tmp-cutoff) (delete-file p)))))

(define (list-snapshots)
  (cond
    [(directory-exists? (recovery-dir))
     (prune-corrupt-files!)
     (filter values
             (for/list ([p (in-list (directory-list (recovery-dir) #:build? #t))]
                        #:when (regexp-match? #rx"[.]rktd$" (path->string p)))
               (read-snapshot p)))]
    [else '()]))

;; ---- writing snapshots for live documents -----------------------------------------------

;; Raises if the write fails, leaving the document without an id (or with its old one, whose
;; file still holds the previous snapshot).
;; A tab in the new engine is written in the payload format here too, on the calling thread
;; (external-change.rkt wants its backup on disk at once); its autosave goes to a worker instead.
(define (snapshot-buffer! b)
  (define id (or (buffer-recovery-id b) (hash-ref pending-ids b #f) (fresh-id!)))
  (define p (send b get-path))
  (define s (engine-capture b id))
  (cond
    [s (ensure-recovery-dir!)
       (commit-temp! (write-payload-temp! s (snapshot-text s)) id)
       ;; newer than a backup the worker may still be writing: that one must not land over it
       (hash-set! generations b (add1 (hash-ref generations b 0)))]
    [else
     (write-snapshot!
      (snapshot id (and p (path->string p)) (send b get-name) (send b get-mode)
                (let ([sel (buffer-selection-or-false b)]) (if sel (car sel) 0))
                (current-seconds) (send b backup-contents)
                (and p (file-seconds p)) (getpid) #f))])
  (hash-set! ids b id))

;; #f when there is no file at `p`.
(define (file-seconds p)
  (with-handlers ([exn:fail:filesystem? (lambda (e) #f)])
    (and (file-exists? p) (file-or-directory-modify-seconds p))))

(define (forget-buffer-snapshot! b)
  ;; a backup still being written is stale now: the worker's file is thrown away, not put in place
  (hash-set! generations b (add1 (hash-ref generations b 0)))
  (hash-remove! again b)
  (define id (buffer-recovery-id b))
  (when id (delete-snapshot! id)))

;; ---- autosave timer (#75): debounced, only while modified ---------------------------------

(define timers (make-weak-hasheq))  ; document -> timer%, mirrors buffer.rkt's highlight-timer

;; A failed autosave (full disk, unwritable folder) goes to the Activity log once, not every
;; tick; after a write succeeds again, the next failure is reported afresh.
(define failure-reported? #f)
(define (autosave-failed! b e)
  (unless failure-reported?
    (set! failure-reported? #t)
    (report-error! 'autosave
                   (format "Could not save an automatic backup of ~a: ~a"
                           (send b get-name) (exn-message e)))))
(define (autosave-buffer! b)
  (when (and (setting-ref 'autosave-interval) (send b is-modified?))
    (with-handlers ([exn:fail? (lambda (e) (autosave-failed! b e))])
      (cond
        [(engine-document-of b) (autosave-on-worker! b)]
        [else (snapshot-buffer! b)
              (set! failure-reported? #f)]))))

;; ---- an engine tab's autosave, on a worker thread ----
;; One write per tab at a time: a timer that fires while one is in flight marks the tab to be
;; written again when it ends. A generation per tab, raised by forget-buffer-snapshot! (Save, Don't
;; Save, closing), tells a write that ends after it that its file is stale.
(define in-flight (make-weak-hasheq))      ; tab -> #t while its backup is being written
(define again (make-weak-hasheq))          ; tab -> #t: edited again meanwhile, write once more
(define generations (make-weak-hasheq))    ; tab -> integer
(define pending-ids (make-weak-hasheq))    ; tab -> the id its first backup, still in flight, will have
(define (autosave-in-flight? b) (hash-ref in-flight b #f))

(define (autosave-on-worker! b)
  (cond
    [(hash-ref in-flight b #f) (hash-set! again b #t)]
    [else
     (define id (or (buffer-recovery-id b) (hash-ref pending-ids b #f) (fresh-id!)))
     (hash-set! pending-ids b id)
     (define s (engine-capture b id))
     (define gen (hash-ref generations b 0))
     (define es (current-eventspace))
     (ensure-recovery-dir!)
     (hash-set! in-flight b #t)
     (thread
      (lambda ()
        (define result (with-handlers ([(lambda (e) #t) values]) (write-payload-temp! s (snapshot-text s))))
        (parameterize ([current-eventspace es])
          (queue-callback (lambda () (finish-autosave! b id gen result))))))]))

;; On the GUI thread, once the worker is done: the file goes in place if the backup is still
;; wanted, and is deleted if not.
(define (finish-autosave! b id gen result)
  (hash-remove! in-flight b)
  (cond
    [(exn? result) (autosave-failed! b result)]
    [(not (path? result)) (autosave-failed! b (exn:fail (format "~a" result) (current-continuation-marks)))]
    [(= gen (hash-ref generations b 0))
     (with-handlers ([exn:fail? (lambda (e)
                                  (with-handlers ([exn:fail? void]) (delete-file result))
                                  (autosave-failed! b e))])
       (commit-temp! result id)
       (hash-set! ids b id)
       (set! failure-reported? #f))]
    [else (with-handlers ([exn:fail? void]) (delete-file result))])
  (when (hash-ref again b #f)
    (hash-remove! again b)
    (autosave-buffer! b)))

;; Restarted on every edit (racket/gui's timer% start replaces a pending one-shot), so a burst
;; of keystrokes writes one snapshot after things go quiet, not one per keystroke.
(define (schedule-autosave! b)
  (define secs (setting-ref 'autosave-interval))
  (when secs
    (define t (or (hash-ref timers b #f)
                  (let ([t (new timer% [notify-callback (lambda () (autosave-buffer! b))])])
                    (hash-set! timers b t) t)))
    (send t start (inexact->exact (round (* secs 1000))) #t)))

;; ---- save/close (#76) ----------------------------------------------------------------------

(define (on-text-changed b) (schedule-autosave! b))
(define (on-after-save b) (forget-buffer-snapshot! b))
;; Don't Save (on close or on quit) announces 'changes-discarded, and the snapshot goes with the
;; changes, as in Word and Pages. A document closed while still modified without that answer
;; (never through the UI today) keeps its snapshot, the safe default.
(define (on-before-close b) (unless (send b is-modified?) (forget-buffer-snapshot! b)))
;; The debounced timer the last keystroke started is still pending here; left running, it would
;; find the closed document still marked modified and write the backup back a moment later, so
;; the next launch offers a document the person chose not to keep (tests/workflow-test.rkt).
(define (on-changes-discarded b)
  (define t (hash-ref timers b #f))
  (when t (send t stop))
  (forget-buffer-snapshot! b))   ; also makes a backup still being written stale

;; Adds each (hook-name proc) of `pairs`, all or nothing: if anything raises, what this call added is taken back and the
;; raise goes on (a launch function that raises is recorded in failed-launch-handlers), so no half start is left
;; running unseen. Used by this file's and the session and file-change extension's enables.
(define (add-hooks-or-none! pairs)
  (define added '())
  (with-handlers ([(lambda (e) #t)
                   (lambda (e)
                     (for ([h (in-list added)]) (remove-hook! (car h) (cadr h)))
                     (raise e))])
    (for ([h (in-list pairs)])
      (add-hook! (car h) (cadr h))
      (set! added (cons h added)))))

(define (enable-autosave-recovery!)
  (add-hooks-or-none! (list (list 'text-changed on-text-changed)
                            (list 'after-save on-after-save)
                            (list 'before-close-buffer on-before-close)
                            (list 'changes-discarded on-changes-discarded))))

;; ---- restore on launch (#77) ----------------------------------------------------------------

(define (snapshot-display-name s)
  (or (and (snapshot-path s) (path->string (file-name-from-path (string->path (snapshot-path s)))))
      (snapshot-name s)))

;; A Language this Rackmac no longer has (an extension since removed) falls back to the one
;; the file name suggests.
(define (snapshot-language s)
  (define m (snapshot-mode s))
  (cond [(find-mode m) m]
        [(snapshot-path s) (or (mode-for-path (string->path (snapshot-path s))) 'text-mode)]
        [else 'text-mode]))

;; Why the snapshot's file must not be written over by Save any more, or #f when it is safe to
;; keep the path. For a snapshot from before file-mtime existed ('unknown) the only clue is the
;; backup's own time: a file modified after that was certainly changed elsewhere; one that is
;; gone cannot be told apart from one that was moved or deleted on purpose, so both detach.
(define (stale-reason s p)
  (define now (file-seconds p))
  (define then (snapshot-file-mtime s))
  (cond
    [(not now) (and then "its file has been moved or deleted since")]
    [(not then) "a file with its name was created since"]
    [(eq? then 'unknown) (and (> now (snapshot-saved-at s)) "its file was changed since")]
    [(= now then) #f]
    [else "its file was changed since"]))

;; Puts the snapshot's text back. With a trustworthy file, the document is (re)opened from it
;; first -- or reused, if the file was already opened from the command line -- so its encoding
;; and line endings come from the file and Save writes them back unchanged; then the text is
;; replaced by the backup's. Otherwise the text goes into a new document with no file, so Save
;; asks where to put it instead of silently overwriting someone else's changes.
;;
;; A backup in the payload format (an engine tab's: the text and its encoding apart) comes back as a
;; state built with the caret (lang-plain-text.rkt's engine-restore!), or, when its Language is gone,
;; as plain text; either way with the encoding and line endings the backup kept, so a document with no
;; file still saves as its file was.
;;
;; The Language that wrote such a backup restores it, through the core registry backup-restorers.rkt
;; (each engine Language registers its own there), so this module does not load it. A tab in the
;; engine takes ANY backup through its Language's restore.
;; The restore for a backup of a mode tab: its own Language's, else the one of the engine Language its
;; nearest claimed ancestor opens as (buffer.rkt's tab-codec asks the same way). So an extension's
;; child Language on its parent's engine, and a CSV shown as text in the Table Language, come back in
;; their own Language (K2 review, finding 5).
(define (restorer-for mode)
  (or (backup-restorer-ref mode)
      (let ([e (claimed-engine-language/ancestors #f mode)]) (and e (backup-restorer-ref e)))))

(define (restore-snapshot! s)
  (define p (and (snapshot-path s) (string->path (snapshot-path s))))
  (define open (and p (find-buffer-by-path p)))
  (define why (and p (or (stale-reason s p)
                         (and open (send open is-modified?) "it is already open with other unsaved changes"))))
  (define fmt (snapshot-format s))
  (when p (prepare-open! p)) ; a deferred built-in (Word, Docling, Publishing) loads before its restorer is looked up
  (define restorer (and fmt (restorer-for (snapshot-mode s))))
  (define engine? (and restorer #t))
  ;; a backup whose Language is gone comes back as plain text (decisions §10: never lost because an extension is missing)
  (define lang (let ([l (if (and fmt (not engine?)) 'text-mode (snapshot-language s))]) (if (known-mode? l) l 'text-mode)))
  ;; open-file! gives #f for a file Rackmac can't open any more (it became binary): no file, then
  (define b (or (and p (not why) (open-file! p))
                (new-buffer! (snapshot-display-name s) #:mode lang)))
  ;; a tab already in lang's Language, or in the engine's Language a generated tab of lang gets
  ;; (plain text -> plain text in the engine), keeps it: setting lang there would take the tab out of
  ;; the engine
  (unless (memq (send b get-mode) (list lang (generated-tab-mode lang))) (send b set-mode! lang))
  (define restore
    (cond
      [(engine-document-of b)
       (define r (restorer-for (send b get-mode)))
       (unless r (error 'restore-snapshot! "no way to restore a backup into a ~a tab" (send b get-mode)))
       r]
      [engine? restorer]
      [else #f]))
  (cond
    [restore
     (define text (snapshot-text s))
     (restore b (if (bytes? text) (bytes->string/utf-8 text #\?) text)
              (if fmt (car fmt) (send b local-ref 'encoding 'utf-8))
              (if fmt (cadr fmt) (send b local-ref 'eol "\n"))
              (snapshot-cursor s))]
    [else
     (when fmt
       (send b local-set! 'encoding (car fmt))
       (send b local-set! 'eol (cadr fmt)))
     (send b restore-backup! (snapshot-text s))  ; through the Language's codec
     (define d (text-model-document b))
     (when d (send d set-position (min (snapshot-cursor s) (send d text-length))))])
  ;; Only now, once the text is back: a restore that raised leaves a tab that does not own the backup, so closing it
  ;; unmodified (before-close-buffer) or autosaving it cannot delete or overwrite the file a kept backup lives in.
  (hash-set! ids b (snapshot-id s))          ; keep autosaving to the file it came from
  (send b set-modified #t)
  (set-current-buffer! b)
  (if why
      (message "Restored ~a from an automatic backup as a document with no file, because ~a. Use Save As to keep it."
               (send b get-name) why)
      (message "Restored ~a from an automatic backup." (send b get-name))))

;; A real dialog: one row per recovered document, a checkbox defaulting to Restore, one OK
;; button that applies every row's current choice. Its label, checkboxes and button are Rackmac's
;; own controls (ui/controls/; docs/TEXT-ENGINE-DESIGN.md §8, "The chrome", step 2). OK is the
;; default button (Return presses it) and has the focus when the dialog opens, so a stray Space
;; presses OK rather than turning the first document's Restore off.
;; -> (values dialog decisions-thunk checkboxes ok-button), made but not shown (tests use it so).
(define (make-recovery-dialog snaps)
  (define decisions (make-hash (for/list ([s (in-list snaps)]) (cons (snapshot-id s) 'restore))))
  (define dlg (new dialog% [label "Recover Documents"] [parent (ui-parent)] [width 460]
                   [border dialog-border] [spacing (- dialog-spacing (* 2 focus-margin))]))
  (new label-control% [parent dlg]
       [label (if (= (length snaps) 1)
                 "Rackmac closed before this document was saved:"
                 "Rackmac closed before these documents were saved:")])
  (define boxes
    (for/list ([s (in-list snaps)])
      (define row (new horizontal-panel% [parent dlg] [alignment '(left center)] [stretchable-height #f]
                       [spacing (- bar-spacing (* 2 focus-margin))]))
      (new label-control% [parent row]
           [label (format "~a — ~a" (snapshot-display-name s) (mode-display-name (snapshot-language s)))])
      (new checkbox-control% [parent row] [label "Restore"] [value #t]
           [callback (lambda (cb e) (hash-set! decisions (snapshot-id s) (if (send cb get-value) 'restore 'discard)))])))
  (define buttons (new horizontal-panel% [parent dlg] [alignment '(right center)] [stretchable-height #f]))
  (define ok (new button-control% [parent buttons] [label "OK"] [default? #t]
                  [callback (lambda (b e) (send dlg show #f))]))
  (values dlg (lambda () (hash-map decisions cons)) boxes ok))

(define (recovery-dialog snaps)
  (define-values (dlg decisions boxes ok) (make-recovery-dialog snaps))
  (queue-callback (lambda () (send ok focus)))   ; runs once the modal dialog is up
  (send dlg show #t)
  (decisions))

;; "Restore or Discard each" (#77's acceptance criterion), as a parameter so tests and scripts
;; can answer without the real dialog -- (listof snapshot) -> (listof (cons id 'restore/'discard)).
(define recovery-decide! (make-parameter recovery-dialog))

;; #t when process `pid` exists. macOS/Linux: `kill -0` (sends nothing, only checks). Where
;; that cannot be run (Windows, deferred) the answer is #f, so snapshots are still offered as
;; before: skipping them there would turn recovery off entirely. A pid reused by an unrelated
;; process after a reboot makes a snapshot wait (hidden, not deleted) until that process ends.
(define kill-program
  (for/or ([p (list "/bin/kill" "/usr/bin/kill")]) (and (file-exists? p) p)))
(define (process-running? pid)
  (and kill-program
       (with-handlers ([exn:fail? (lambda (e) #f)])
         (parameterize ([current-output-port (open-output-nowhere)]
                        [current-error-port (open-output-nowhere)])
           (system* kill-program "-0" (number->string pid))))))

;; A snapshot another Rackmac is still keeping up to date: not ours to offer, nor to discard.
(define (owned-by-running-instance? s)
  (define owner (snapshot-owner s))
  (and owner (not (= owner (getpid))) (process-running? owner)))

;; Launch points (fast-path rule 5). This file is core, so its functions run first on a point, in the order added: the
;; autosave starts before the window; the offer comes once the documents named on the command line are open, and before
;; the session's restore (session.rkt, an extension). Recovery never unloads, so no undo is kept for its timers.
(add-hook! 'launch-enable (lambda () (enable-autosave-recovery!)))
(add-hook! 'launch-documents-opened (lambda (args) (recover-on-launch!)))

;; A launch where some built-in extension failed to load or was left out (RACKMAC_BUILTINS): the Language a backup was
;; written in may be missing only for now. On such a launch, and only on such a launch, a backup whose Language cannot
;; restore it is kept and not offered (it would come back as plain text, and closing that tab or choosing Discard
;; would delete a backup the next good launch restores properly), and a restore that raises keeps its file.
(define (some-built-in-missing?)
  (or (pair? (failed-builtin-extensions)) (not (eq? (builtins-wanted) 'all))))

;; Can this backup come back in its own Language now? A payload backup needs its restorer; an older one, the Language.
(define (restorable-now? s)
  (if (snapshot-format s)
      (and (restorer-for (snapshot-mode s)) #t)
      (and (find-mode (snapshot-mode s)) #t)))

(define (recover-on-launch!)
  (define missing? (some-built-in-missing?))
  (define-values (live found) (partition owned-by-running-instance? (list-snapshots)))
  (define-values (snaps kept) (if missing?
                                  (partition restorable-now? found)
                                  (values found '())))
  (when (pair? kept)
    (message "~a automatic backup~a left alone: ~a Language did not start this time, and will be offered when it does."
             (length kept) (if (= (length kept) 1) "" "s") (if (= (length kept) 1) "its" "their")))
  (when (pair? live)
    (log-message "Left ~a automatic backup~a alone: ~a to another copy of Rackmac that is still running."
                 (length live) (if (= (length live) 1) "" "s") (if (= (length live) 1) "it belongs" "they belong")))
  (when (pair? snaps)
    (define decisions ((recovery-decide!) snaps))
    ;; One snapshot that cannot be restored is moved aside and reported; the rest still are.
    (for ([s (in-list snaps)])
      (with-handlers ([exn:fail? (lambda (e)
                                   (if missing?
                                       (report-error! 'recovery
                                                      (format "~a could not be restored (~a); kept for the next launch"
                                                              (path->string (snapshot-file-path (snapshot-id s)))
                                                              (exn-message e)))
                                       (quarantine! (snapshot-file-path (snapshot-id s))
                                                    (format "could not be restored (~a)" (exn-message e)))))])
        (case (cond [(assoc (snapshot-id s) decisions) => cdr] [else 'discard])
          [(restore) (restore-snapshot! s)]
          [(discard) (delete-snapshot! (snapshot-id s))])))))
