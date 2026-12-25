#lang racket/base
;; Changes to several notes at once that belong together, as when one is renamed and others link to it, and the command that takes the last of them back
;; (rackmac #767). Before anything is written, what each note has is kept in Rackmac's own folder (files.rkt, keep-original!), and what is about to happen in
;; a file beside it, so it can be taken back also after the program ended. A note that changed since it was looked at is left alone, both ways.
;;
;; In a note that is open the change is a step of Undo. It is saved when the note had nothing unsaved.
(require racket/contract/base racket/file racket/list racket/path racket/string file/sha1
         (only-in "../rally/rally/main.rkt" ask-choice call-soon document-save! document-set-ref document-unsaved signal signal-peek signal-ref signal-set!)
         (only-in "../rally/rally/text.rkt" apply-edits edit) (only-in "../rally/rally/platform/paths.rkt" app-dirs-data app-paths)
         "../rackmac-kernel/main.rkt" (only-in "../rackmac-kernel/files.rkt" write-whole-file!)
         (only-in "../rackmac-kernel/part/kernel.rkt" file-read file-write! folder-file folder-rename!)
         "files.rkt" "folders.rkt" "menus.rkt" "note-texts.rkt" "workspace.rkt")
(provide undo-rename
         (contract-out
          ;; path: where the note is when it is written. before: its text. edits: (list from to words), in order.
          [struct note-change ([path path?] [before string?] [edits (listof (list/c exact-nonnegative-integer? exact-nonnegative-integer? string?))])]
          [kept-rename (-> (or/c #f (cons/c string? string?)))]          ; what the next run of Rackmac can undo: the old words and the new
          ;; from, to: the words of what is renamed. old, new: its file before and after, when that is what is renamed. For the window's thread. Raises when
          ;; nothing was done; notes that could not be changed are told. Without a file the first change is in the note whose heading it is.
          [change-notes! (->* (string? string? (listof note-change?)) (#:file (or/c #f (list/c path? path?))) void?)]))

(struct note-change (path before edits) #:transparent)

;; ---- what was done last -----------------------------------------------------------------------------------

;; (done from to file notes): file is #f or (list old new), in strings; notes is a list of (list path kept after): where its text before is, and the print of
;; the one it was given.
(struct done (from to file notes) #:prefab)
(define done/c (struct/c done string? string? (or/c #f (list/c path-string? path-string?)) (listof (list/c path-string? path-string? string?))))
(define kept-in (build-path (app-dirs-data (app-paths application-name)) "last-rename.rktd"))
(define (read-done) (with-handlers ([exn:fail? (lambda (_) #f)]) (let ([v (call-with-input-file kept-in read)]) (and ((flat-contract-predicate done/c) v) v))))
(define last-done (signal (read-done) #:equal? eq?))        ; of an earlier run, at first
(define (kept-rename) (let ([d (read-done)]) (and d (cons (done-from d) (done-to d)))))
(define (the-last) (signal-ref last-done))
(define (keep-done! d)
  (make-directory* (path-only kept-in))
  (write-whole-file! kept-in (let ([out (open-output-bytes)]) (write d out) (get-output-bytes out)))
  (signal-set! last-done d))
(define (forget-done!)
  (signal-set! last-done #f)
  (when (file-exists? kept-in) (delete-file kept-in)))

;; An open note has line ends of one kind, whatever its file has.
(define (plain-lines s) (string-replace s "\r\n" "\n"))
(define (print-of s) (bytes->hex-string (sha256-bytes (string->bytes/utf-8 (plain-lines s)))))

;; ---- the texts -------------------------------------------------------------------------------------------

(define (on-disk path) (call-with-writing path (lambda (g way) (bytes->string/utf-8 (file-read (folder-file g way))))))
(define (text-now path) (or (open-text path) (on-disk path)))

;; Gives the note the text that edits make of `before`. Raises when it has another one now.
(define (put! path before edits)
  (define (check now) (unless (string=? now before) (raise-user-error "it was changed meanwhile")))
  (cond
    [(open-text path)
     => (lambda (now)
          (check now)
          (define view (view-of-file path))
          (define d (document-set-ref files view))
          (define saved? (not (signal-peek (document-unsaved d))))
          (unless (eq? (run! view 'replace-text edits) 'done) (raise-user-error "it cannot be changed now"))
          (when saved? (call-soon (lambda () (document-save! d)))))]
    [else
     (define new (string->bytes/utf-8 (apply-edits before (map (lambda (e) (apply edit e)) edits))))
     (call-with-writing path
       (lambda (g way)
         (define file (folder-file g way))
         (check (bytes->string/utf-8 (file-read file)))         ; right before it is written
         (file-write! file new)))]))
;; Does each, and gives the names of those that failed, which are told.
(define (each! notes path-of proc)
  (for/fold ([failed '()] #:result (reverse failed)) ([n (in-list notes)])
    (define name (name-of (path-of n)))
    (with-handlers ([exn:fail? (lambda (e) (tell! (format "\u201C~a\u201D was not changed: ~a." name (string-trim (exn-message e) "." #:left? #f))) (cons name failed))])
      (proc n)
      failed)))

;; ---- doing it --------------------------------------------------------------------------------------------

(define (change-notes! from to changes #:file [file #f])
  (define notes
    (for/list ([c (in-list changes)])
      (define before (note-change-before c))
      (list (path->string (note-change-path c)) (path->string (keep-original! (note-change-path c) (string->bytes/utf-8 before)))
            (print-of (apply-edits before (map (lambda (e) (apply edit e)) (note-change-edits c)))))))
  (define was (the-last))
  (keep-done! (done from to (and file (map path->string file)) notes))
  (when file
    (with-handlers ([exn:fail? (lambda (e) (if was (keep-done! was) (forget-done!)) (raise e))]) (rename-file! (first file) (second file))))
  (define failed (each! changes note-change-path (lambda (c) (put! (note-change-path c) (note-change-before c) (note-change-edits c)))))
  (define its-own (if file (second file) (note-change-path (first changes))))
  (define others (count (lambda (c) (not (or (equal? (note-change-path c) its-own) (member (name-of (note-change-path c)) failed)))) changes))
  (when (positive? others)
    (change-workspace! (message-change (make-message (format "Links were changed in ~a. Undo Rename takes it all back." (if (= others 1) "1 note" (format "~a notes" others))))))))

(define (rename-file! old new)
  (define view (view-of-file old))
  (call-with-writing old
    (lambda (g way)
      (define-values (base _name _dir?) (split-path way))
      (folder-rename! g way (path->string (if (path? base) (build-path base (name-of new)) (string->path (name-of new)))))))
  (when view (file-renamed! view new)))

;; ---- taking it back --------------------------------------------------------------------------------------

(define-command (undo-rename)
  #:title "Undo Re&name\u2026" #:help "Gives the note or the heading that was renamed last its old name, and the links to it, after asking." #:repeatable? #f
  #:applies (lambda (_ctx) (and (the-last) #t))
  (let ([d (the-last)])
    (unless d (raise-user-error "Nothing was renamed."))
    (define file (done-file d))
    (when file
      (define-values (old new) (values (string->path (first file)) (string->path (second file))))
      (unless (file-exists? new) (raise-user-error (format "\u201C~a\u201D is not there any more." (name-of new))))
      (unless (string-ci=? (first file) (second file)) (check-free old)))
    (call-soon
     (lambda ()
       (define n (length (done-notes d)))
       (ask-choice #f (format "Name \u201C~a\u201D \u201C~a\u201D again?" (done-to d) (done-from d)) '("Undo Rename" "Cancel")
                   (lambda (answer) (when (eqv? answer 0) (try! "The rename was not undone" (lambda () (take-back! d)))))
                   #:detail (format "~a the text from before. A note that was changed since then is left as it is." (if (= n 1) "1 note gets back" (format "~a notes get back" n)))
                   #:default 0)))))

(define (take-back! d)
  (define (back! note)
    (define path (string->path (first note)))
    (define before (bytes->string/utf-8 (file->bytes (second note))))
    (define now (text-now path))
    (cond [(string=? (plain-lines now) (plain-lines before)) (void)]
          [(string=? (print-of now) (third note)) (put! path now (list (difference now (with-line-ends-of now before))))]
          [else (raise-user-error "it was changed since then")]))
  (define failed (each! (done-notes d) (lambda (n) (string->path (first n))) back!))
  (when (done-file d) (rename-file! (string->path (second (done-file d))) (string->path (first (done-file d)))))
  (forget-done!)
  (when (null? failed) (change-workspace! (message-change (make-message (format "It is named \u201C~a\u201D again." (done-from d)))))))
(define (with-line-ends-of now text) (if (string-contains? now "\r\n") text (plain-lines text)))
;; One edit that makes the second text of the first.
(define (difference a b)
  (define most (min (string-length a) (string-length b)))
  (define start (let loop ([i 0]) (if (and (< i most) (char=? (string-ref a i) (string-ref b i))) (loop (add1 i)) i)))
  (define end
    (let loop ([i 0])
      (if (and (< i (- most start)) (char=? (string-ref a (- (string-length a) i 1)) (string-ref b (- (string-length b) i 1)))) (loop (add1 i)) i)))
  (list start (- (string-length a) end) (substring b start (- (string-length b) end))))

(void (register! 'menu-item 'undo-rename (menu-item 'undo-rename 'file 20 7)))
