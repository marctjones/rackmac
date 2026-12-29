#lang racket/base
;; All the files of a part's own kind in the person's folders of notes, for a panel or a search of the part's own, such as an agenda (rackmac #1023). The part says what it makes of a text:
;;
;;   (register! 'text-readers 'org (lambda (name text) ...))
;;
;; for a kind that it says the tasks of as well (text-tasks.rkt), which is why Rackmac lists its files, and asks for it with texts-read, from the library rackmac/note-questions, in what its panel shows. Rackmac reads the files, with what is open and not saved, and looks again when one
;; changes. A text is given to the part once, until it changes. So the part opens no file and is given no path, and one part cannot ask for what another made.
(require racket/contract/base racket/list
         (only-in "../rally/rally/main.rkt" call-soon signal signal-peek signal-ref signal-set!) (only-in "../rally/rally/editor.rkt" selection-cursor)
         "../rackmac-kernel/main.rkt" (only-in "../rackmac-kernel/owner.rkt" current-owner) (only-in "../rackmac-kernel/part/text.rkt" document?) (only-in "../rackmac-kernel/window.rkt" call-window kernels-own)
         "files.rkt" "folders.rkt" "jumps.rkt" "note-changes.rkt" "note-texts.rkt" "text-tasks.rkt" "workspace.rkt")
(provide read-text? read-text-name read-text-kind read-text-data read-text-text open-found-in-text
         (contract-out
          ;; What the calling part's entry made of each file of this kind, in the order of their names, or #f while they are read for the first time. For what a panel shows: it is asked
          ;; again when that is another.
          [texts-read (-> context? symbol? (or/c #f (listof read-text?)))]
          ;; For the value of a row (panel-item): a place of a text that was read, and its words. A panel of them has the type 'found-in-text.
          [struct found-in-text ([text read-text?] [place exact-nonnegative-integer?] [title string?])]
          [found-in-text-type presentation-type?]
          ;; Of what is chosen where a command is run, the first one that is in a text of this kind, or #f: for #:applies of a command that has one as its argument.
          [found-in-text-in (-> context? symbol? (or/c #f found-in-text?))]
          ;; Makes these edits in the file, open or not, when it still has the text that was read. In an open one they are a step of Undo. When it cannot, the person is
          ;; told why, after the words `not-done`, such as "The task was not changed".
          [change-read-text! (-> read-text? (listof (list/c exact-nonnegative-integer? exact-nonnegative-integer? string?)) string? any)]))

;; name: the file's, without its ending. kind: of document. data: what the part made of it, or #f when it failed.
(struct read-text (name kind data text path))

(define-registry-kind text-readers
  #:key symbol? #:value (-> string? string? any/c) #:role 'task #:access '(notes tasks)
  #:doc "Reads a text of a kind of the part's own, for a panel or a search over all such files in the folders of notes.")

(define (reader-of kind) (own-format 'text-readers kind))
(define (check-asker! kind)            ; only the part that brought it
  (define entry (registry-lookup 'text-readers kind))
  (unless (and entry (reader-of kind) (eq? (entry-owner entry) (current-owner)))
    (raise-arguments-error 'texts-read "the part has no text-readers for this kind of its own" "kind" kind)))

;; For each kind, what was found last: a signal of read-texts or #f; what that is the answer to; and whether they are being read.
(struct state (found [wanted #:mutable] [looking? #:mutable]))
(define states (make-hasheq))
(define pause 0.5)                     ; seconds without a change before all are looked through again

(define (texts-read ctx kind)
  (check-asker! kind)
  (call-window
   (lambda ()
     (define its (hash-ref! states kind (lambda () (state (signal #f #:equal? eq?) #f #f))))
     (define texts
       (for/hash ([(number r) (in-hash (workspace-documents (context-workspace ctx)))] #:when (and (path? (document-record-source r)) (document? (document-record-value r))))
         (values number (document-record-version r))))
     (define question (list (listed-task-files) texts (notes-written) (reader-of kind)))
     (unless (equal? question (state-wanted its))
       (set-state-wanted! its question)
       (unless (state-looking? its)
         (set-state-looking?! its #t)
         (if (signal-peek (state-found its)) (look-soon! kind its) (call-soon (lambda () (look! kind its))))))
     (signal-ref (state-found its)))))
(define (look-soon! kind its)
  (void (spawn-task #:name 'wait-for-texts
          (lambda (_w)
            (let wait ([question (state-wanted its)]) (sleep pause) (unless (equal? question (state-wanted its)) (wait (state-wanted its))))
            (call-soon (lambda () (look! kind its)))))))
(define (look! kind its)
  (define question (state-wanted its))
  (define reader (reader-of kind))
  (define (done answer)
    (signal-set! (state-found its) answer)
    (if (equal? question (state-wanted its)) (set-state-looking?! its #f) (look-soon! kind its)))
  (call-with-notes! #:tasks? #t
    (lambda (files)
      (define own (filter (lambda (f) (let ([path (string->path (cadr (grant-request f)))]) (eq? kind (document-kind-name (kind-for path))))) files))
      (if (and reader (pair? own))
          (with-note-texts! own (lambda (notes _left-out) (map (lambda (n) (made-of n kind reader)) notes)) done)
          (done '())))))

;; Each text is read once by each reader. Only the one task that looks at the notes uses it.
(define kept (make-weak-hasheq))       ; note-text -> (cons reader read-text)
(define (made-of n kind reader)
  (define had (hash-ref kept n #f))
  (cond [(and had (eq? (car had) reader)) (cdr had)]
        [else
         (define path (note-text-path n))
         (define name (regexp-replace #rx"[.][^.]*$" (name-of path) ""))
         (define data (with-handlers ([exn:fail? (lambda (e) (log-warning "rackmac: ~a was not read by its part: ~a" path (exn-message e)) #f)]) (reader name (note-text-text n))))
         (define its (read-text name kind data (note-text-text n) path))
         (hash-set! kept n (cons reader its))
         its]))

;; ---- what is done with one ------------------------------------------------------------------------------

;; The value of a row of a part's panel: a place in such a file. A click on it goes there, and the part's own commands take it as what they are about.
(struct found-in-text (text place title)
  #:transparent
  #:methods gen:presentable [(define (present-title f) (found-in-text-title f)) (define (present-text f) (found-in-text-title f))])
(define-presentation-type found-in-text
  #:contract found-in-text? #:noun "place in a file" #:default 'open-found-in-text
  #:doc "A place in a file of the person's folders that a part read, such as a heading.")
(define (found-in-text-in ctx kind)
  (for*/or ([p (in-list (subject-selection (context-subject ctx)))] [v (in-value (if (presented? p) (presented-value p) p))])
    (and (found-in-text? v) (eq? (read-text-kind (found-in-text-text v)) kind) v)))
(define-command (open-found-in-text [found found-in-text-type #:from-subject])
  #:title "Go to This Place" #:help "Opens the file, with the caret at this place." #:repeatable? #f
  (let ([t (found-in-text-text found)])
    (leaving!)
    (call-soon (lambda ()
                 (define view (open-file! (read-text-path t)))
                 (when view (update-view! view #:selection (selection-cursor (place-now (read-text-text t) (found-in-text-place found) (text-now (read-text-path t))))))))))
;; The same line in the text as it is now: where it was, or else the nearest one that reads the same; and when there is none, that place.
(define (place-now before place now)
  (define at (min place (string-length before)))
  (define (line-start s i) (if (or (= i 0) (char=? (string-ref s (sub1 i)) #\newline)) i (line-start s (sub1 i))))
  (define from (line-start before at))
  (define line (car (regexp-match #rx"^[^\r\n]*" before from)))
  (define places (map (lambda (m) (+ (car m) (if (and (< (car m) (string-length now)) (char=? (string-ref now (car m)) #\newline)) 1 0)))
                      (regexp-match-positions* (regexp (string-append "(?:^|\n)" (regexp-quote line) "(?=[\r\n]|$)")) now)))
  (if (null? places) (min at (string-length now)) (+ (argmin (lambda (p) (abs (- p from))) places) (- at from))))
(define change-read-text!
  (kernels-own
   (lambda (t edits not-done)
     (unless (null? edits)
       (call-soon (lambda () (try! not-done (lambda () (change-note! (note-change (read-text-path t) (read-text-text t) edits))))))))))
