#lang racket/base
;; Changes to several notes at once that belong together, as when one is renamed and others link to it, or words are replaced in all of them, and the
;; command that takes the last of them back (rackmac #767, #897). Before anything is written, what each note has and what is about to happen are written in one file of
;; Rackmac's own, which the next such change replaces, so it can be taken back also after the program ended. Of a note's text it has only the
;; words that were changed. A note that changed since it was looked at is left alone, both ways.
;;
;; In a note that is open the change is a step of Undo. It is saved when the note had nothing unsaved.
(require racket/contract/base racket/file racket/list racket/match racket/path racket/string file/sha1
         (only-in "../rally/rally/main.rkt" ask-choice call-soon signal signal-peek signal-ref signal-set!)
         (only-in "../rally/rally/documents.rkt" document-save! document-set-ref document-unsaved)
         (only-in "../rally/rally/text.rkt" apply-edits edit) (only-in "../rally/rally/platform/paths.rkt" app-dirs-data app-paths)
         "../rackmac-kernel/main.rkt" (only-in "../rackmac-kernel/files.rkt" write-whole-file!) (only-in "../rackmac-sheets/encoding.rkt" bytes->text text->bytes)
         (only-in "../rackmac-kernel/part/kernel.rkt" file-read file-write! folder-file folder-rename!)
         "files.rkt" "folders.rkt" "menus.rkt" "new-names.rkt" "note-texts.rkt" "typing.rkt" "versions.rkt" "workspace.rkt")
(provide undo-rename
         (contract-out
          ;; path: where the note is when it is written. before: its text. edits: (list from to words), in order.
          [struct note-change ([path path?] [before string?] [edits (listof (list/c exact-nonnegative-integer? exact-nonnegative-integer? string?))])]
          ;; Changes a note that is open or not, as if it were one of those, but the last change stays the one to take back. It raises when the note has another text.
          [change-note! (-> note-change? void?)]
          [text-now (-> path? string?)]
          [kept-rename (-> (or/c #f (cons/c string? string?)))]          ; what the next run of Rackmac can undo: the old words and the new
          ;; from, to: the words of what is renamed. files: (list old new) for each file that gets another name or place, when that is what is renamed. For the window's thread. Raises when
          ;; nothing was done; notes that could not be changed are told. Without a file the first change is in the note whose heading it is.
          [change-notes! (->* (string? string? (listof note-change?)) (#:files (listof (list/c path? path?))) void?)]
          ;; The same for words that are replaced. counted!: called on the window's thread with how many notes were changed, once each has been or was refused: at
          ;; once, unless a command holds up the change of one that is open.
          [replace-in-notes! (-> string? string? (non-empty-listof note-change?) (-> exact-nonnegative-integer? any) void?)]
          ;; A section goes from one file to another: what is put in that one, then what is taken from this. When the second cannot be, the first is taken back. title: the section's.
          ;; also: the notes whose links change with it.
          [move-section! (->* (string? #:to note-change? #:from note-change?) (#:also (listof note-change?)) void?)]
          ;; Then the last change cannot be taken back, when it has the text of a file that this is true of.
          [forget-last-change! (-> (-> path? any/c) void?)]))

(struct note-change (path before edits) #:transparent)

;; ---- what was done last -----------------------------------------------------------------------------------

;; (done from to files notes): files is a list of (list old new), in strings, or #f for a heading, or 'words when they were replaced, or 'section for one that was moved, whose `to` is the file it came from; notes is a list of (list path back before after): the edits that make its text of
;; before out of the one it was given, in positions that count every line's end as one, and the prints of both.
(struct done (from to files notes) #:prefab)
(define edits/c (listof (list/c exact-nonnegative-integer? exact-nonnegative-integer? string?)))
(define done/c (struct/c done string? string? (or/c #f 'words 'section (non-empty-listof (list/c path-string? path-string?))) (listof (list/c path-string? edits/c string? string?))))
(define kept-in (build-path (app-dirs-data (app-paths application-name)) "last-rename.rktd"))
(define (read-done) (with-handlers ([exn:fail? (lambda (_) #f)]) (let ([v (up-to-date (call-with-input-file kept-in read))]) (and ((flat-contract-predicate done/c) v) v))))
;; One that was written before several files could be renamed at once has the one alone.
(define (up-to-date v)
  (match v
    [(done from to (list (? string? old) (? string? new)) notes) (done from to (list (list old new)) notes)]
    [_ v]))
(define last-done (signal (read-done) #:equal? eq?))        ; of an earlier run, at first
(define (kept-rename) (let ([d (read-done)]) (and d (cons (done-from d) (done-to d)))))
(define (the-last) (signal-ref last-done))
(define (renamed-files d) (if (pair? (done-files d)) (done-files d) '()))
;; The one that was renamed, when it was one.
(define (renamed-file d) (let ([all (renamed-files d)]) (and (pair? all) (null? (rest all)) (first all))))
(define (several d) (let ([n (length (renamed-files d))]) (and (> n 1) n)))
(define (replaced? d) (eq? (done-files d) 'words))
(define (section? d) (eq? (done-files d) 'section))
(define (keep-done! d)
  (make-directory* (path-only kept-in))
  (write-whole-file! kept-in (let ([out (open-output-bytes)]) (write d out) (get-output-bytes out)))
  (unless (eq? (system-type) 'windows) (file-or-directory-permissions kept-in #o600))       ; it has the person's texts
  (signal-set! last-done d))
(define (forget-done!)
  (signal-set! last-done #f)
  (when (file-exists? kept-in) (delete-file kept-in)))
(define (forget-last-change! of?)
  (define d (signal-peek last-done))
  (when (and d (ormap (lambda (n) (of? (string->path (first n)))) (done-notes d))) (forget-done!)))

;; An open note has line ends of one kind, whatever its file has.
(define (plain-lines s) (string-replace s "\r\n" "\n"))
(define (print-of s) (bytes->hex-string (sha256-bytes (string->bytes/utf-8 (plain-lines s)))))

;; ---- the texts -------------------------------------------------------------------------------------------

;; As the text of an open note is: without the mark that some programs on Windows put first, and in whatever encoding the file has.
(define (text-of bytes)
  (define text (bytes->text bytes))
  (unless (equal? (text->bytes text bytes) bytes) (raise-user-error "its file is damaged, or is no text"))
  text)
(define (on-disk path) (call-with-writing path (lambda (g way) (text-of (file-read (folder-file g way))))))
(define (text-now path) (or (open-text path) (on-disk path)))

;; Gives the note the text that edits make of `before`. Raises when it has another one now. over!: called with whether it has the new one, once that is known.
(define (put! path before edits [over! void])
  (define (check now) (unless (string=? now before) (raise-user-error "it was changed meanwhile")))
  (cond
    [(open-text path)
     => (lambda (now)
          (check now)
          (define view (view-of-file path))
          (define d (document-set-ref files view))
          (define saved? (not (signal-peek (document-unsaved d))))
          ;; one that waits for its turn may still be refused, and is then not to be in the file
          (define (save!) (when saved? (call-soon (lambda () (show-latest!) (document-save! d)))))
          (case (send-edits! view 'replace-text edits save! #:later (lambda (outcome) (over! (eq? outcome 'done))))
            [(done) (over! #t)]
            [(running) (void)]
            [else (raise-user-error "it cannot be changed now")]))]
    [else
     (call-with-writing path
       (lambda (g way)
         (define file (folder-file g way))
         (define was (file-read file))
         (define its-time (file-or-directory-modify-seconds path))
         (check (text-of was))         ; right before it is written
         (define new (text->bytes (apply-edits before (map (lambda (e) (apply edit e)) edits)) was))
         (file-write! file new)
         (when (keeps-versions? path) (saved! path (cons was its-time) new))))
     (over! #t)]))
;; Does each with proc, which takes one and put!'s over!. Those that failed are told. Gives what takes a procedure and calls it with their names, once all are over.
(define (each! notes path-of proc)
  (define failed '())
  (define then void)
  (define left (add1 (length notes)))
  (define (over! name made?)
    (unless made? (set! failed (cons name failed)))
    (set! left (sub1 left))
    (when (zero? left) (then (reverse failed))))
  (for ([n (in-list notes)])
    (define name (name-of (path-of n)))
    (with-handlers ([exn:fail? (lambda (e) (tell! (format "\u201C~a\u201D was not changed: ~a." name (string-trim (exn-message e) "." #:left? #f))) (over! name #f))])
      (proc n (lambda (made?) (over! name made?)))))
  (lambda (what-then) (set! then what-then) (over! #f #t)))

;; ---- doing it --------------------------------------------------------------------------------------------

(define (notes-kept changes)
  (for/list ([c (in-list changes)])
    (define before (note-change-before c))
    (list (path->string (note-change-path c)) (back-edits before (note-change-edits c)) (print-of before)
          (print-of (apply-edits before (map (lambda (e) (apply edit e)) (note-change-edits c)))))))
(define (change-note! c [over! void]) (void (put! (note-change-path c) (note-change-before c) (note-change-edits c) over!)))
(define (put-all! changes) (each! changes note-change-path change-note!))
(define (replace-in-notes! from to changes counted!)
  (keep-done! (done from to 'words (notes-kept changes)))
  ((put-all! changes) (lambda (failed) (counted! (- (length changes) (length failed))))))
;; What was there is written down first, so that the section is never in neither file.
(define (move-section! title #:to to #:from from #:also [also '()])
  (define was (the-last))
  (keep-done! (done title (name-of (note-change-path from)) 'section (notes-kept (list* from to also))))
  (define (not-done e) (if was (keep-done! was) (forget-done!)) (raise e))
  (with-handlers ([exn:fail? not-done])
    (change-note! to)
    (with-handlers ([exn:fail? (lambda (e)
                                 (define path (note-change-path to))
                                 (define now (text-now path))
                                 (put! path now (edits-in now (back-edits (note-change-before to) (note-change-edits to))))
                                 (raise e))])
      (change-note! from)))
  ((put-all! also) void))
(define (change-notes! from to changes #:files [renames '()])
  (define notes (notes-kept changes))
  (define was (the-last))
  (keep-done! (done from to (and (pair? renames) (for/list ([r (in-list renames)]) (map path->string r))) notes))
  (with-handlers ([exn:fail? (lambda (e) (if was (keep-done! was) (forget-done!)) (raise e))]) (rename-files! renames))
  (define settle! (put-all! changes))
  (define its-own (if (pair? renames) (map second renames) (list (note-change-path (first changes)))))
  (settle!
   (lambda (failed)
     (define others (count (lambda (c) (not (or (member (note-change-path c) its-own) (member (name-of (note-change-path c)) failed)))) changes))
     (when (positive? others)
       (change-workspace! (message-change (make-message (format "Links were changed in ~a. Undo Rename, Move or Replace takes it all back." (if (= others 1) "1 note" (format "~a notes" others))))))))))

;; All of them or, when one cannot be, none.
(define (rename-files! pairs)
  (define (key p) (name-key (path->string p)))
  (define (aside p)
    (for*/first ([i (in-naturals 1)] [at (in-value (build-path (path-only p) (format ".renaming-~a-~a" i (name-of p))))] #:unless (or (file-exists? at) (link-exists? at))) at))
  (for/fold ([made '()] #:result (void)) ([p (in-list (in-turn pairs key aside))])
    (with-handlers ([exn:fail? (lambda (e)
                                 (for ([p (in-list made)]) (rename-file! (second p) (first p)))
                                 (raise e))])
      (rename-file! (first p) (second p)))
    (cons p made)))
;; From one added folder to another too: then the grant is for the one that has both, for as long as this takes.
(define (folder-of-both a b)
  (define same (for/list ([x (in-list (explode-path a))] [y (in-list (explode-path b))] #:break (not (equal? x y))) x))
  (when (null? same) (raise-user-error "These folders are on different disks."))
  (apply build-path same))
(define (rename-file! old new)
  (define view (view-of-file old))
  (define-values (from its-way) (added-folder-of old))
  (define-values (to way) (added-folder-of new))
  (unless (and its-way way) (raise-user-error "It is in none of your folders of notes."))
  (define both (folder-of-both from to))
  (define g (make-grant (list 'folder (string->immutable-string (path->string both)) 'read-write)))
  (define (way-to folder way) (path->string (apply build-path (append (list-tail (explode-path folder) (length (explode-path both))) (list way)))))
  (dynamic-wind void (lambda () (folder-rename! g (way-to from its-way) (way-to to way))) (lambda () (revoke-grant! g)))
  (file-moved! old new)
  (when view (file-renamed! view new)))

;; ---- taking it back --------------------------------------------------------------------------------------

(define-command (undo-rename)
  #:title "Undo Re&name, Move or Replace\u2026"
  #:help "Takes back the last rename of a note, a heading or several files, the last move of a note or of a heading to another file, or the last Replace in All Notes, in all the notes that it changed, after asking." #:repeatable? #f
  #:applies (lambda (_ctx) (and (the-last) #t))
  (let ([d (the-last)])
    (unless d (raise-user-error "Nothing was renamed or replaced."))
    (define leaving (for/hash ([f (in-list (renamed-files d))]) (values (name-key (second f)) #t)))
    (for ([f (in-list (renamed-files d))])
      (define-values (old new) (values (string->path (first f)) (string->path (second f))))
      (unless (file-exists? new) (raise-user-error (format "\u201C~a\u201D is not there any more." (name-of new))))
      (unless (hash-ref leaving (name-key (first f)) #f) (check-free old)))
    (call-soon
     (lambda ()
       (define n (length (done-notes d)))
       (ask-choice #f (question-of d) (list (cond [(replaced? d) "Undo Replace"] [(section? d) "Undo Move"] [else "Undo Rename"]) "Cancel")
                   (lambda (answer) (when (eqv? answer 0) (try! (cond [(replaced? d) "The words were not put back"] [(section? d) "It was not moved back"] [else "The rename was not undone"]) (lambda () (take-back! d)))))
                   #:detail (cond [(zero? n) "No other note is changed."] [(and (section? d) (= n 2)) "Both files get back the text from before."] [else (format "~a the text from before. A note that was changed since then is left as it is." (if (= n 1) "1 note gets back" (format "~a notes get back" n)))])
                   #:default 0)))))

;; The folder that a note was in, when it was moved and not renamed.
(define (moved-folder d)
  (define file (renamed-file d))
  (define-values (was is) (if file (values (path-only (string->path (first file))) (path-only (string->path (second file)))) (values #f #f)))
  (and file (not (equal? was is)) (path->string (last (explode-path was)))))
(define (question-of d)
  (cond [(replaced? d) (format "Put \u201C~a\u201D back where it was replaced with \u201C~a\u201D?" (done-from d) (done-to d))]
        [(section? d) (format "Move \u201C~a\u201D back to \u201C~a\u201D?" (done-from d) (done-to d))]
        [(moved-folder d) (format "Move \u201C~a\u201D back to \u201C~a\u201D?" (name-of (string->path (second (renamed-file d)))) (moved-folder d))]
        [(several d) => (lambda (n) (format "Give ~a files their old names again?" n))]
        [else (format "Name \u201C~a\u201D \u201C~a\u201D again?" (done-to d) (done-from d))]))
(define (take-back! d)
  (define (back! note [over! void])
    (define path (string->path (first note)))
    (match-define (list _path back before-print after-print) note)
    (define now (text-now path))
    (define its (print-of now))
    (cond [(string=? its before-print) (over! #t)]
          [(string=? its after-print) (put! path now (edits-in now back) over!)]
          [else (raise-user-error "it was changed since then")]))
  ;; both files or none: with one of them alone the section would be lost, or there twice
  (define section (if (section? d) (take (done-notes d) 2) '()))      ; the others only had links changed
  (when (section? d)
    (for ([n (in-list section)])
      (define path (string->path (first n)))
      (unless (string=? (print-of (text-now path)) (fourth n)) (raise-user-error (format "\u201C~a\u201D was changed since then" (name-of path))))))
  (for-each back! section)
  (define settle! (each! (drop (done-notes d) (length section)) (lambda (n) (string->path (first n))) back!))
  (rename-files! (for/list ([f (in-list (renamed-files d))]) (list (string->path (second f)) (string->path (first f)))))
  (forget-done!)
  (settle! (lambda (failed) (when (null? failed) (change-workspace! (message-change (make-message (cond [(replaced? d) (format "\u201C~a\u201D is back." (done-from d))] [(section? d) (format "\u201C~a\u201D is in \u201C~a\u201D again." (done-from d) (done-to d))] [(several d) => (lambda (n) (format "~a files have their old names again." n))] [(moved-folder d) (format "It is in \u201C~a\u201D again." (moved-folder d))]
                                                          [else (format "It is named \u201C~a\u201D again." (done-from d))]))))))))
;; The edits that take these back, of a text that these were made in.
(define (back-edits before edits)
  (define plain (plain-lines before))
  ;; breaks: where the line ends of two characters end that are after the edits before; passed: how many are not
  (for/fold ([back '()] [shift 0] [breaks (map cdr (regexp-match-positions* #rx"\r\n" before))] [passed 0] #:result (reverse back)) ([e (in-list edits)])
    (define (skip breaks passed at) (if (and (pair? breaks) (<= (first breaks) at)) (skip (rest breaks) (add1 passed) at) (values breaks passed)))
    (define-values (breaks-from passed-from) (skip breaks passed (first e)))
    (define-values (breaks-to passed-to) (skip breaks-from passed-from (second e)))
    (define-values (from to words) (values (- (first e) passed-from) (- (second e) passed-to) (plain-lines (third e))))
    (define start (+ from shift))
    (values (cons (list start (+ start (string-length words)) (substring plain from to)) back) (+ shift (- (string-length words) (- to from))) breaks-to passed-to)))
;; The same in a text whose lines may end in two characters.
(define (edits-in now edits)
  (cond [(string-contains? now "\r\n")
         (define places          ; of each character of the plain text in this one, and of the end
           (for/vector ([c (in-string now)] [i (in-naturals)] #:unless (and (char=? c #\newline) (positive? i) (char=? (string-ref now (sub1 i)) #\return))) i))
         (define (place at) (if (< at (vector-length places)) (vector-ref places at) (string-length now)))
         (for/list ([e (in-list edits)]) (list (place (first e)) (place (second e)) (string-replace (third e) "\n" "\r\n")))]
        [else edits]))

(void (register! 'menu-item 'undo-rename (menu-item 'undo-rename 'file 20 7)))
