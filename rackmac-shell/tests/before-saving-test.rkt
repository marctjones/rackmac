#lang racket/base
;; What parts change in a text right before it is saved (before-saving.rkt), and patterns that never end (pattern-marks.rkt).
(require "isolated.rkt" "support.rkt" rackunit rackcheck racket/file racket/list racket/string
         (only-in "../../rally/rally/editor.rkt" decoration-from decoration-set->list decoration-to selection-main selection-single sel-range-head)
         "../../rackmac-kernel/main.rkt" "../before-saving.rkt" "../decorations.rkt" "../files.rkt" "../parts.rkt" "../window.rkt" "../workspace.rkt")

(define (made old edits)
  (define-values (at done)
    (for/fold ([at 0] [done '()]) ([e (in-list edits)])
      (check-true (<= at (first e) (second e) (string-length old)))
      (values (second e) (list* (third e) (substring old at (first e)) done))))
  (string-append* (reverse (cons (substring old at) done))))

(test-case "the edits between two texts make the second of the first, and leave alone what is the same"
  (check-equal? (edits-between "one  \ntwo\nthree\t" "one\ntwo\nthree") '((3 5 "") (15 16 "")))
  (check-equal? (edits-between "a\nb\nc" "a\nc") '((2 4 "")))
  (check-equal? (edits-between "a" "a\n") '((1 1 "\n")))
  (check-equal? (edits-between "same" "same") '())
  (define text (gen:map (gen:list (gen:one-of '("a" "b" "a b" "" "  ")) #:max-length 8) (lambda (lines) (string-join lines "\n"))))
  (check-property (make-config #:tests 500) (property ([old text] [new text]) (check-equal? (made old (edits-between old new)) new))))

(start-shell!)
(void (open-shell!))
(turns)
(define (part! id needs . forms)
  (define at (part-folder id `((needs ,@needs)) `(require rackmac/shell) (cons 'begin forms)))
  (load-approved! at #:callback-ms 400))
(define (save! view) (check-equal? (run! view 'save) 'done) (until "it to be saved" (lambda () (not (unsaved? view)))))

(test-case "the caret stays where it was, and what fails or refuses does not keep a text from being saved"
  (part! 'tidy '((documents change))
         '(before-saving! 'tidy (lambda (text) (regexp-replace* #px" +(?=\n|$)" text "")))
         '(before-saving! 'broken (lambda (text) (error "no"))))
  (define view (open-file! (put! "tidy.txt" "")))
  (type! view "one  \ntwo and more")
  (update-view! view #:selection (selection-single 9 9))
  (save! view)
  (check-equal? (file->string (file "tidy.txt")) "one\ntwo and more")
  (check-equal? (sel-range-head (selection-main (view-state-selection (view-of (current-workspace) view)))) 7)
  (check-true (ormap (lambda (r) (regexp-match? #rx"no" (report-message r))) (recent-reports 9)))
  (withdraw! 'tidy))

(test-case "a pattern that takes for ever is stopped, and the text is there all the while"
  (part! 'endless '((documents read)) '(mark-pattern! 'endless #px"(a+)+$" #:color 'danger))
  (define view (open-file! (put! "endless.txt" (string-append (make-string 40 #\a) "!"))))
  (until "it to be told" (lambda () (ormap (lambda (r) (and (eq? 'endless (owner-id (report-owner r))) (regexp-match? #rx"stopped after" (report-message r)))) (recent-reports 20))))
  (type! view "b")
  (check-regexp-match #rx"^ba" (text-in view))
  (withdraw! 'endless))
