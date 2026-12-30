#lang racket/base
;; What a screen reader says of the place of the caret in a .docx document, besides the text (rackmac-shell/heard.rkt, rackmac-parts/wordprocessor/heard.rkt).
(require "isolated.rkt" "support.rkt" rackunit racket/list racket/string
         (only-in "../../rally/rally/editor.rkt" selection-cursor selection-single)
         (only-in "../../rally/rally/main.rkt" window-content)
         (only-in "../../rally/rally/test.rkt" accessibility-node-live accessibility-node-children accessibility-node-name accessibility-root find-all handle-element window-run-frame!)
         "../../rackmac-kernel/main.rkt" "../files.rkt" "../parts.rkt" "../start.rkt" (only-in "../window.rkt" open-shell!) (only-in "../../rackmac-docx/tests/build.rkt" docx-bytes)
         (only-in "../../rally/rally/element.rkt" element-bounds element-semantics rect-h semantics-extras) "../workspace.rkt")

(start-shell!)
(close-all!)
(define shell (open-shell!))
(define (frame!) (turns) (window-run-frame! shell))
(define (place view words) (caar (or (regexp-match-positions (regexp-quote words) (text-in view)) (error 'place "no ~s in ~s" words (text-in view)))))
(define (go! view at) (update-view! view #:selection (selection-cursor at)) (frame!))
;; Words that are said again have a space at their end.
(define (heard? words) (frame!) (pair? (find-all shell #:role 'label #:name (regexp (string-append "^" (regexp-quote words) "\u00A0?$")))))
;; What the whole window has a screen reader say, Rally's own words too.
(define (all-heard)
  (frame!)
  (let heard ([nodes (list (accessibility-root (window-content shell)))])
    (append* (for/list ([n (in-list nodes)]) (append (if (and (accessibility-node-live n) (accessibility-node-name n)) (list (accessibility-node-name n)) (list)) (heard (accessibility-node-children n)))))))
(define (headings-heard) (filter (lambda (s) (string-contains? s "Heading")) (all-heard)))
(define (is-heard! words) (until words (lambda () (heard? words))))
;; It is found out in the background, so the caret comes from the first line until it is.
(define (hears! view at words)
  (until words (lambda () (go! view 0) (go! view at) (heard? words))))

(define (p . inside) (string-append "<w:p>" (string-append* inside) "</w:p>"))
(define (r s) (string-append "<w:r><w:t xml:space=\"preserve\">" s "</w:t></w:r>"))
(define (tracked what s)
  (format "<w:~a w:id=\"7\" w:author=\"Bo\" w:date=\"2026-10-02T10:00:00Z\"><w:r><w:~a xml:space=\"preserve\">~a</w:~a></w:r></w:~a>" what (if (string=? what "del") "delText" "t") s (if (string=? what "del") "delText" "t") what))
(define letter
  (docx-bytes (string-append (p (r "To all staff")) (p (r "The office closes at noon.")) (p (r "First thing")) (p (r "Second thing")) (p (r "Pay ") (tracked "del" "ten ") (tracked "ins" "twenty ") (r "euros now."))
                             (p (r "Regards")))))

(test-case "the caret in a heading, a list, a comment and a tracked change"
  (define view (open-file! (put! "heard.docx" letter)))
  (define (on! words name . arguments)
    (define at (place view words))
    (update-view! view #:selection (selection-single at (+ at (string-length words))))
    (check-equal? (apply run! view name arguments) 'done))
  (on! "To all" 'wordprocessor-heading-1)
  (on! "The office" 'wordprocessor-heading-1)
  (on! "closes" 'wordprocessor-comment "Is this so?")
  (on! "First thing\nSecond" 'wordprocessor-numbering)
  (on! "Regards" 'wordprocessor-bullets)
  (hears! view (place view "Regards") "Bullet")
  (go! view (place view "The office"))
  (is-heard! "1 comment")
  (check-equal? (headings-heard) '("Heading 1") "Rally says it, and nobody else")
  (go! view (place view "closes"))
  (is-heard! "Comment by Author: Is this so?")
  (go! view (place view "To all"))
  (check-equal? (headings-heard) '("Heading 1"))
  (go! view (place view "Second"))
  (is-heard! "2.")
  (go! view (place view "Pay"))
  (is-heard! "2 tracked changes")
  (go! view (place view "ten "))
  (is-heard! "Deleted by Bo")
  (go! view (place view "twenty "))
  (is-heard! "Inserted by Bo")
  (close-all!))

(test-case "typing says nothing, and what is said takes no room"
  (define view (open-file! (put! "typed.docx" letter)))
  (hears! view (place view "Pay") "2 tracked changes")
  (check-equal? (rect-h (element-bounds (handle-element (car (find-all shell #:role 'label #:name #rx"^2 tracked changes"))))) 0)
  (type! view "x" (place view "Pay"))
  (is-heard! "2 tracked changes"))

(test-case "a text has the name of its file, also while it has unsaved changes"
  (define view (open-file! (put! "named.md" "words")))
  (until "the text" (lambda () (frame!) (pair? (find-all shell #:role 'text-input #:name "named.md"))))
  (type! view "x" 0)
  (frame!)
  (check-true (unsaved? view))
  (check-equal? (length (find-all shell #:role 'text-input #:name "named.md")) 1))

(test-case "a tab says that its document is not saved"
  (define view (open-file! (put! "tabbed.md" "words")))
  (define (described) (for*/first ([h (in-list (find-all shell #:role 'tab #:name #rx"^tabbed.md"))] [its (in-value (assq 'description (semantics-extras (element-semantics (handle-element h)))))]) (and its (cdr its))))
  (frame!)
  (check-false (described))
  (type! view "x" 0)
  (until "the tab to say it" (lambda () (frame!) (equal? (described) "Unsaved changes"))))
