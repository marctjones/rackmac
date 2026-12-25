#lang racket/base
;; Renaming a note, and moving it to another folder (rackmac #767). The person is asked whether the links to it change with it. The note remembers its old name in its front matter, under
;; aliases, and a link to a note that is not there opens the one beside it that had the name.
(require racket/contract/base racket/list racket/path racket/string
         (only-in "../rally/rally/main.rkt" ask-choice call-soon)
         "../rackmac-kernel/main.rkt"
         "folders.rkt" "links.rkt" "note-changes.rkt" "note-links.rkt" "note-texts.rkt")
(provide rename-note move-note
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

(define-command (move-note [note note-file-type #:from-subject] [folder folder-with-notes-type #:prompt "Move to the folder"])
  #:title "Move Note\u2026" #:help "Puts the note in another of your folders of notes, and keeps the links in it and to it right." #:repeatable? #f
  (let ()
    (define old (path-of note))
    (define new (build-path (path-of folder) (name-of old)))
    (unless (equal? old new)
      (check-free new)
      (call-soon (lambda () (start! old new))))))

;; The links in the note itself change without a question: they say the same as before.
(define (start! old new)
  (define renamed? (not (equal? (name-of old) (name-of new))))
  (define (changes-in notes left-out)
    (define (moved p) (if (same-file? p old) new p))
    (define before (notes-index notes left-out))
    (define after (make-note-index (append (map (lambda (n) (cons (moved (note-text-path n)) (aliases-in (note-text-text n)))) notes) (map (lambda (p) (list (moved p))) left-out))))
    (define itself (findf (lambda (n) (same-file? (note-text-path n) old)) notes))
    (define alias
      (and itself renamed? (regexp-match? #rx"(?i:[.](?:md|markdown))$" (name-of new)) (not (same-file? old new)) (alias-edit (note-text-text itself) (stem-of old) (stem-of new))))
    (define all
      (for*/list ([n (in-list notes)]
                  [links (in-value (link-edits before after (note-text-text n) (note-text-path n) (note-text-links n) old new))]
                  [edits (in-value (if (and alias (eq? n itself)) (cons alias links) links))] #:when (pair? edits))
        (note-change (moved (note-text-path n)) (note-text-text n) (sort edits < #:key first))))
    (define-values (its-own others) (partition (lambda (c) (equal? (note-change-path c) new)) all))
    (list its-own others (length left-out) (and alias #t)))
  (define what (if renamed? "The note was not renamed" "The note was not moved"))
  (define (go! answer)
    (define-values (its-own others left-out alias?) (apply values answer))
    (ask-about-links! (name-of old) (length others) left-out
                      (if alias? "Links that are left still work in Rackmac, by the old name." "Links that are left lead nowhere then.")
                      (lambda (change?)
                        (define-values (from to) (if renamed? (values (stem-of old) (stem-of new)) (values (path->string old) (path->string new))))
                        (try! what (lambda () (change-notes! from to (if change? (append its-own others) its-own) #:file (list old new)))))))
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
 (lambda (path target answer)
   (define anywhere? (regexp-match? #rx"^[.]/[^/]*$" target))         ; as [[Name]] is given (note-links.rkt, wiki-target)
   (if (any-notes-folder?)
       (call-with-notes! (lambda (grants) (with-note-texts! grants (lambda (notes left-out) (note-at (notes-index notes left-out) path anywhere?)) answer)))
       (answer #f))))
