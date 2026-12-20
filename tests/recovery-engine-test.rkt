#lang racket/base
;; Autosave, recovery and session restore for a tab in the new text engine (docs/TEXT-ENGINE-DESIGN.md
;; §8 Phase 3 item 4; rackmac/recovery.rkt, rackmac/lang-plain-text.rkt, rackmac/text-engine/document.rkt):
;; the autosave takes the state's immutable text on the GUI thread and a worker thread writes it, so
;; nothing is encoded there; the backup keeps the text and the file's encoding apart, so a Latin-1 file
;; holding a character Latin-1 lacks still has one; a backup made stale meanwhile (Save, Don't Save) is
;; never put in place; restore builds a state with the caret, attached or detached. Every check reads the backup back from disk.
;; The crash itself (a real SIGKILL) is crash-test.rkt's.
(require "no-front.rkt")   ; first: GUI tests must never take keyboard focus
(require "isolated-home.rkt")
(require (only-in "../rackmac/ext/markdown/lang-markdown-engine.rkt"))   ; Markdown's Language, so a note opens in it
(require rackunit racket/class racket/gui/base racket/file racket/list racket/string
         "../rackmac/recovery.rkt" "../rackmac/editor.rkt" "../rackmac/frame.rkt" "../rackmac/settings.rkt"
         "../rackmac/ext/base/commands.rkt" "../rackmac/hook.rkt"
         "../rackmac/buffer-caret.rkt" "../rackmac/lang-plain-text.rkt"
         (only-in "../rackmac/ext/session-and-file-changes/session.rkt" save-session! restore-session!)
         "../rackmac/text-engine/document.rkt"
         (only-in "../rackmac/mode.rkt" define-mode)
         (only-in "../rackmac/ext/tables/lang-table.rkt")
         (only-in "../rackmac/ext/tables/table-document.rkt" table-document-of))

(define f (make-main-frame))                ; hidden: show is never called
(define (pump [n 5]) (for ([i n]) (sleep/yield 0.01)))
(define dir (make-temporary-file "recovery-engine-~a" 'directory))
(define (write-file! name content)
  (define p (build-path dir name))
  (call-with-output-file p (lambda (o) (if (bytes? content) (write-bytes content o) (write-string content o))) #:exists 'truncate)
  p)
(define (open! p) (let ([b (open-file! p)]) (set-current-buffer! b) (pump) b))
(define (snapshot-for id) (and id (findf (lambda (s) (equal? (snapshot-id s) id)) (list-snapshots))))
(define (clear-recovery!) (for ([s (list-snapshots)]) (delete-snapshot! (snapshot-id s))))
;; Yields (as the GUI thread's event loop would) until the tab's backup is written and put in place.
(define (wait-for-autosave! b [secs 20])
  (define deadline (+ (current-inexact-milliseconds) (* secs 1000)))
  (let loop ()
    (when (and (autosave-in-flight? b) (< (current-inexact-milliseconds) deadline))
      (sleep/yield 0.01) (loop)))
  (pump 2))
(define (temp-files) (filter (lambda (p) (regexp-match? #rx"[.]tmp$" (path->string p)))
                             (if (directory-exists? (recovery-dir)) (directory-list (recovery-dir)) '())))

(enable-autosave-recovery!)
(setting-set! 'autosave-interval 30 #:save? #f)   ; on; the tests call autosave-buffer! themselves

(test-case "an engine tab's autosave is written by a worker: the GUI thread only takes the text"
  (clear-recovery!)
  (define b (open! (write-file! "worker.txt" "one\n")))
  (define d (engine-document-of b))
  (check-not-false d "the file is in the new engine")
  (send d insert "typed ")
  (autosave-buffer! b)
  (check-true (autosave-in-flight? b) "handed to the worker: autosave-buffer! did not write it")
  (check-false (buffer-recovery-id b) "no backup is claimed before it is on disk")
  (wait-for-autosave! b)
  (define s (snapshot-for (buffer-recovery-id b)))
  (check-not-false s "the GUI thread put the worker's file in place")
  (check-equal? (snapshot-text s) "typed one\n")
  (check-equal? (snapshot-cursor s) 6 "the state's caret")
  (check-equal? (snapshot-format s) (list 'utf-8 "\n" 10))
  (check-equal? (temp-files) '() "no temporary file is left behind")
  (send b set-modified #f)
  (kill-buffer! b))

(test-case "a Latin-1 file holding a character Latin-1 lacks: its backup cannot fail"
  (clear-recovery!)
  (define p (write-file! "latin1.txt" #"Caf\351\n"))
  (define b (open! p))
  (define d (engine-document-of b))
  (check-eq? (send b local-ref 'encoding) 'latin-1)
  (send d set-position 4)
  (send d insert " 契約")
  (check-exn exn:fail? (lambda () (send b file-bytes)) "Save cannot encode it, rightly")
  (autosave-buffer! b)
  (wait-for-autosave! b)
  (define id (buffer-recovery-id b))
  (define s (snapshot-for id))
  (check-not-false s "yet the backup was written")
  (check-equal? (snapshot-text s) "Café 契約\n" "the text itself, not the file's bytes")
  (check-equal? (take (snapshot-format s) 2) (list 'latin-1 "\n") "the encoding kept beside it")
  ;; the synchronous path (external-change.rkt's) writes the same format
  (snapshot-buffer! b)
  (check-equal? (snapshot-text (snapshot-for id)) "Café 契約\n")
  ;; restored over the reopened file: a state with the caret, the encoding the backup kept. Closed
  ;; while still modified, as a crash leaves it: the backup stays.
  (kill-buffer! b)
  (parameterize ([recovery-decide! (lambda (snaps) (map (lambda (s) (cons (snapshot-id s) 'restore)) snaps))])
    (recover-on-launch!))
  (define b2 (find-buffer-by-path (simplify-path p)))
  (check-not-false (engine-document-of b2) "back in the new engine")
  (check-equal? (buffer-text b2) "Café 契約\n")
  (check-equal? (buffer-selection-or-false b2) '(7 . 7) "the caret where the backup had it")
  (check-eq? (send b2 local-ref 'encoding) 'latin-1)
  (check-true (send b2 is-modified?))
  (send (engine-document-of b2) undo)
  (check-equal? (buffer-text b2) "Café\n" "one Undo returns to the file's text")
  (send b2 set-modified #f)
  (forget-buffer-snapshot! b2)
  (kill-buffer! b2))

(test-case "a backup still being written when the document is saved is never put in place"
  (clear-recovery!)
  (define p (write-file! "stale.txt" "x\n"))
  (define b (open! p))
  (send (engine-document-of b) insert "edit ")
  (autosave-buffer! b)
  (check-true (autosave-in-flight? b))
  (check-true (save-buffer! b) "Save while the worker writes")
  (wait-for-autosave! b)
  (check-false (snapshot-for (buffer-recovery-id b)) "the stale backup did not come back after Save")
  (check-equal? (list-snapshots) '())
  (check-equal? (temp-files) '() "its file was deleted")
  (kill-buffer! b))

(test-case "edited again while a backup is being written: it is written once more, with the edit"
  (clear-recovery!)
  (define b (open! (write-file! "again.txt" "")))
  (define d (engine-document-of b))
  (send d insert "first")
  (autosave-buffer! b)
  (send d insert " second")
  (autosave-buffer! b)              ; the timer fires again before the worker is done
  (wait-for-autosave! b)
  (wait-for-autosave! b)
  (check-equal? (snapshot-text (snapshot-for (buffer-recovery-id b))) "first second")
  (send b set-modified #f)
  (forget-buffer-snapshot! b)
  (kill-buffer! b))

(test-case "a backup whose file changed since comes back as an engine document with no file, encoding kept"
  (clear-recovery!)
  (define p (write-file! "moved.txt" #"r\351sum\351\n"))
  (define b (open! p))
  (send (engine-document-of b) set-position 3)
  (send (engine-document-of b) insert "→")
  (autosave-buffer! b)
  (wait-for-autosave! b)
  (kill-buffer! b)                                  ; still modified: the backup stays
  (delete-file p)                                   ; its file is gone: restore must not reuse the path
  (parameterize ([recovery-decide! (lambda (snaps) (map (lambda (s) (cons (snapshot-id s) 'restore)) snaps))])
    (recover-on-launch!))
  (define b2 (current-buffer))
  (check-false (send b2 get-path) "a document with no file")
  (check-not-false (engine-document-of b2) "built as a state in the new engine")
  (check-equal? (buffer-text b2) "rés→umé\n")
  (check-equal? (buffer-selection-or-false b2) '(4 . 4))
  (check-eq? (send b2 local-ref 'encoding) 'latin-1 "Save As will offer the file's encoding")
  (send b2 set-modified #f)
  (forget-buffer-snapshot! b2)
  (kill-buffer! b2))

(test-case "an emptied document's backup reads back: an empty payload is not a damaged one"
  (clear-recovery!)
  (define b (open! (write-file! "emptied.txt" "all of this goes\n")))
  (define d (engine-document-of b))
  (send d select-all)
  (send d delete)
  (check-equal? (buffer-text b) "")
  (snapshot-buffer! b)
  (define s (snapshot-for (buffer-recovery-id b)))
  (check-not-false s "not moved aside as damaged")
  (check-equal? (snapshot-text s) "")
  (check-equal? (snapshot-format s) (list 'utf-8 "\n" 0))
  (send b set-modified #f)
  (kill-buffer! b))

(test-case "a damaged payload is moved aside, not restored"
  (clear-recovery!)
  (define b (open! (write-file! "damaged.txt" "")))
  (send (engine-document-of b) insert "some text")
  (snapshot-buffer! b)
  (define file (build-path (recovery-dir) (format "~a.rktd" (buffer-recovery-id b))))
  (define bs (file->bytes file))
  (call-with-output-file file (lambda (o) (write-bytes (subbytes bs 0 (- (bytes-length bs) 3)) o)) #:exists 'truncate)
  (check-equal? (list-snapshots) '() "a short payload is not a snapshot")
  (check-true (for/or ([n (directory-list (recovery-dir))]) (regexp-match? #rx"corrupt" (path->string n)))
              "kept aside for digging out by hand")
  (send b set-modified #f)
  (kill-buffer! b))

(test-case "a snapshot written before the format field (9 fields) still reads"
  (clear-recovery!)
  (make-directory* (recovery-dir))
  (call-with-output-file (build-path (recovery-dir) "old-1.rktd")
    (lambda (o) (write-string "#s(snapshot \"old-1\" #f \"untitled\" text-mode 0 0 \"old text\" #f #f)" o))
    #:exists 'truncate)
  (define s (snapshot-for "old-1"))
  (check-not-false s)
  (check-equal? (snapshot-text s) "old text")
  (check-false (snapshot-format s))
  (clear-recovery!))

(test-case "session restore: the caret comes back, and a view made afterwards shows it"
  (define p (write-file! "long.txt" (string-append* (for/list ([i 400]) (format "line ~a\n" i)))))
  (define b (open! p))
  (define pos (string-length (string-append* (for/list ([i 350]) (format "line ~a\n" i)))))
  (send (engine-document-of b) set-position pos)
  (save-session!)
  (kill-buffer! b)
  (pump)
  (restore-session!)
  (pump 20)
  (define b2 (find-buffer-by-path (simplify-path p)))
  (define d (engine-document-of b2))
  (check-equal? (buffer-selection-or-false b2) (cons pos pos))
  (define v (send d current-view))
  (check-not-false v "the restored tab is shown")
  (check-true (> (send v get-top) 0) "the view scrolled to the caret, not left at the top")
  (kill-buffer! b2))

;; ---- how long the GUI thread waits (TEXT-ENGINE-DESIGN §8 Phase 3 item 4's measurement) ----
;; A smaller file than the measured 100 MB (tools/autosave-measure.rkt), so the suite stays quick:
;; the GUI thread's autosave call returns at once, and while the worker writes, the longest gap
;; between its turns stays far under what today's synchronous encoding of the same text takes.
(test-case "while the worker writes a 10 MB backup, the GUI thread keeps running"
  (clear-recovery!)
  (define line "Lorem ipsum dolor sit amet, café naïve — 契約書 consectetur.\n")
  (define text (string-append* (for/list ([i (quotient 10000000 (string-length line))]) line)))
  (define p (write-file! "big.txt" "start\n"))
  (define b (open! p))
  (define d (engine-document-of b))
  (send d insert text)
  (collect-garbage)
  (define t0 (current-inexact-milliseconds))
  (autosave-buffer! b)
  (define call-ms (- (current-inexact-milliseconds) t0))
  (check-true (< call-ms 50) (format "autosave-buffer! returned in ~a ms" call-ms))
  (define gaps
    (let loop ([last (current-inexact-milliseconds)] [acc '()])
      (cond
        [(autosave-in-flight? b)
         (sleep/yield 0.001)
         (define now (current-inexact-milliseconds))
         (loop now (cons (- now last) acc))]
        [else acc])))
  (define worst (if (null? gaps) 0 (apply max gaps)))
  (printf "10 MB backup on the worker: autosave call ~a ms, ~a turns of the GUI thread, longest gap ~a ms\n"
          (round call-ms) (length gaps) (round worst))
  (check-true (< worst 250) (format "the longest gap was ~a ms" worst))
  (pump 2)
  (check-equal? (string-length (snapshot-text (snapshot-for (buffer-recovery-id b)))) (+ 6 (string-length text)))
  (send b set-modified #f)
  (forget-buffer-snapshot! b)
  (kill-buffer! b))

;; K2 review, finding 5: a backup whose Language has no restorer of its own fell back to Plain Text. An
;; extension's child Language on its parent's engine, and a CSV shown as text in the Table Language, come
;; back in their own Language.
(define-mode memo-k2-test-mode
  #:label "Memo (K2 test)"
  #:parent 'text-mode)

(define (restore-all!)
  (parameterize ([recovery-decide! (lambda (snaps) (for/list ([s snaps]) (cons (snapshot-id s) 'restore)))])
    (recover-on-launch!)))

(test-case "an extension's child Language comes back as itself, not as Plain Text"
  (clear-recovery!)
  (define b (new-buffer! "memo" #:mode 'memo-k2-test-mode))
  (check-eq? (send b get-mode) 'memo-k2-test-mode)
  (send (engine-document-of b) insert "memo words")
  (snapshot-buffer! b)
  (kill-buffer! b)
  (restore-all!)
  (define r (findf (lambda (x) (equal? (buffer-text x) "memo words")) (all-buffers)))
  (check-not-false r)
  (check-eq? (send r get-mode) 'memo-k2-test-mode)
  (check-true (send r is-modified?))
  (kill-buffer! r)
  (clear-recovery!))

(test-case "a CSV shown as text in the Table Language comes back in the Table Language"
  (clear-recovery!)
  (define p (write-file! "unclosed.csv" "a,\"b\nc,d\n"))      ; a quote that never closes: shown as text
  (define b (open! p))
  (check-eq? (send b get-mode) 'table-mode)
  (check-false (table-document-of b) "shown as text")
  (send (engine-document-of b) insert "typed ")
  (snapshot-buffer! b)
  (kill-buffer! b)
  (restore-all!)
  (define r (find-buffer-by-path (simplify-path p)))
  (check-not-false r)
  (check-eq? (send r get-mode) 'table-mode)
  (check-equal? (buffer-text r) "typed a,\"b\nc,d\n")
  (check-true (send r is-modified?))
  (kill-buffer! r)
  (clear-recovery!))

;; Wave 3, R: a backup written before the rename names Markdown's engine Language by its name then. It is
;; read as markdown-mode, so the note comes back as a note, not as Plain Text. The old names are built from
;; parts, so that tools/rename-engine-languages.rkt leaves this test alone.
(define (pre-rename name) (string-append name "-engine" "-mode"))
(test-case "a backup naming an engine Language by its name before the rename comes back in that Language"
  (clear-recovery!)
  (define p (write-file! "pre-rename.md" "# Note\n"))
  (define b (open! p))
  (check-eq? (send b get-mode) 'markdown-mode)
  ;; at the end, an explicit place: the caret's own depends on the view (Formatted keeps it out of the hidden `# `)
  (let ([d (engine-document-of b)]) (send d insert "typed" (send d text-length)))
  (snapshot-buffer! b)
  (define id (buffer-recovery-id b))
  (kill-buffer! b)                                  ; still modified: the backup stays
  (define f (build-path (recovery-dir) (format "~a.rktd" id)))
  (define bs (file->bytes f))
  (define old (regexp-replace #rx#" markdown-mode " bs (string->bytes/utf-8 (format " ~a " (pre-rename "markdown")))))
  (check-not-equal? old bs "the backup now names the engine Language as before the rename")
  (call-with-output-file f #:exists 'truncate (lambda (o) (write-bytes old o)))
  (check-eq? (snapshot-mode (snapshot-for id)) 'markdown-mode "read as the name it has now")
  (restore-all!)
  (define r (find-buffer-by-path (simplify-path p)))
  (check-not-false r)
  (check-eq? (send r get-mode) 'markdown-mode "a note, not Plain Text")
  (check-equal? (buffer-text r) "# Note\ntyped")
  (send r set-modified #f)
  (forget-buffer-snapshot! r)
  (kill-buffer! r)
  ;; plain text's had another stem; a code Language's is its own
  (make-directory* (recovery-dir))
  (for ([old (list (pre-rename "plain-text") (pre-rename "racket"))] [id '("pre-1" "pre-2")])
    (call-with-output-file (build-path (recovery-dir) (format "~a.rktd" id)) #:exists 'truncate
      (lambda (o) (write-string (format "#s(snapshot ~s #f \"untitled\" ~a 0 0 \"old text\" #f #f)" id old) o))))
  (check-eq? (snapshot-mode (snapshot-for "pre-1")) 'text-mode)
  (check-eq? (snapshot-mode (snapshot-for "pre-2")) 'racket-mode)
  (clear-recovery!))
