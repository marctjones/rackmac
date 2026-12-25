#lang racket/base
;; Renaming a note (rackmac #767). The person is asked whether the links to it change with it. The note remembers its old name in its front matter, under
;; aliases, and a link to a note that is not there opens the one beside it that had the name.
(require racket/contract/base racket/list racket/path racket/string
         (only-in "../rally/rally/main.rkt" ask-choice call-soon)
         "../rackmac-kernel/main.rkt"
         "folders.rkt" "links.rkt" "note-changes.rkt" "note-links.rkt" "note-texts.rkt")
(provide rename-note
         (contract-out
          ;; Asks whether to change the links in so many notes, unless there are none. on-answer: is given whether to; it is not called for Cancel.
          [ask-about-links! (-> string? exact-nonnegative-integer? exact-nonnegative-integer? string? (-> boolean? any) any)]))

(define (stem-of path) (path->string (path-replace-extension (string->path (name-of path)) #"")))
(define (path-of g) (string->path (cadr (grant-request g))))

(define (name-now ctx)
  (define it (subject-focus (context-subject ctx)))
  (define chosen (or it (let ([all (subject-selection (context-subject ctx))]) (and (pair? all) (first all)))))
  (define v (if (presented? chosen) (presented-value chosen) chosen))
  (and (grant-for? 'file v) (stem-of (path-of v))))
(define-command (rename-note [note note-file-type #:from-subject] [name string-type #:prompt "New name" #:default name-now])
  #:title "Rename Note\u2026" #:help "Gives the note another name, in the same folder, and changes the links to it if you want. If it is open it stays open." #:repeatable? #f
  (let ()
    (define old (path-of note))
    (check-name (string-trim name))
    (define full (with-ending name (let ([e (path-get-extension old)]) (if e (bytes->string/utf-8 e #\?) ""))))
    (check-name full)
    (define new (build-path (path-only old) full))
    (unless (equal? old new)
      ;; the door takes other capitals for the same name, where the disk does
      (unless (string=? (string-foldcase (name-of old)) (string-foldcase full)) (check-free new))
      (call-soon (lambda () (start! old new))))))

(define (start! old new)
  (define (changes-in notes left-out)
    (define itself (findf (lambda (n) (equal? (note-text-path n) old)) notes))
    (define names (if itself (names-of-note old (note-text-text itself) notes) (list old)))
    (define (link-edits n) (for/list ([l (in-list (links-to names (note-text-links n)))]) (renamed-link (note-text-text n) l (name-of new))))
    (define alias
      (and itself (regexp-match? #rx"(?i:[.](?:md|markdown))$" (name-of new)) (not (same-file? old new)) (alias-edit (note-text-text itself) (stem-of old) (stem-of new))))
    (define (change n edits) (note-change (if (eq? n itself) new (note-text-path n)) (note-text-text n) (sort edits < #:key first)))
    (define linking (for*/list ([n (in-list notes)] [edits (in-value (link-edits n))] #:when (pair? edits)) (cons n edits)))
    (define others (filter (lambda (p) (not (eq? (car p) itself))) linking))
    (define its-own (append (if alias (list alias) '()) (let ([p (assq itself linking)]) (if p (cdr p) '()))))
    (list (if (pair? its-own) (list (change itself its-own)) '())
          (map (lambda (p) (change (car p) (cdr p))) others)
          left-out))
  (define (go! answer)
    (define-values (its-own others left-out) (values (first answer) (second answer) (third answer)))
    (ask-about-links! (name-of old) (length others) left-out
                      (if (null? its-own) "Links that are left lead nowhere then." "Links that are left still work in Rackmac, by the old name.")
                      (lambda (change?)
                        (try! "The note was not renamed"
                              (lambda () (change-notes! (stem-of old) (stem-of new) (if change? (append its-own others) its-own) #:file (list old new)))))))
  (call-with-notes! (lambda (grants) (with-note-texts! grants changes-in go!))))

(define (ask-about-links! name n left-out if-left on-answer)
  (if (zero? n)
      (on-answer #f)
      (ask-choice #f (format "Change the links to \u201C~a\u201D too?" name) '("Change Links" "Leave Links" "Cancel")
                  (lambda (answer) (case answer [(0) (on-answer #t)] [(1) (on-answer #f)] [else (void)]))
                  #:detail (format "~a to it. ~a~a" (if (= n 1) "1 other note links" (format "~a other notes link" n)) if-left
                                   (case left-out [(0) ""] [(1) " 1 note could not be looked at."] [else (format " ~a notes could not be looked at." left-out)]))
                  #:default 0)))

;; ---- an old name in a link -------------------------------------------------------------------------------

(find-notes-with!
 (lambda (path answer)
   (define (had-it notes _left-out)
     (for/first ([n (in-list notes)] #:when (ormap (lambda (p) (same-file? p path)) (names-of-note (note-text-path n) (note-text-text n) notes))) (note-text-path n)))
   (if (any-notes-folder?)
       (call-with-notes! (lambda (grants) (with-note-texts! grants had-it answer)))
       (answer #f))))
