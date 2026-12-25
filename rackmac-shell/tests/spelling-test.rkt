#lang racket/base
;; The part spelling and what it stands on: spelling.rkt, `derived` with a setting, `text-decorations` with a selection (rackmac #901).
;; The words that count as right are isolated.rkt's: the system's checker is never asked.
(require "isolated.rkt" "support.rkt" rackunit racket/list racket/string
         (only-in "../../rally/rally/editor.rkt" decoration-from decoration-set? decoration-set->list decoration-to selection-cursor)
         "../../rackmac-kernel/main.rkt" (only-in "../../rackmac-kernel/part/text.rkt" document-text rope->string)
         "../decorations.rkt" "../files.rkt" "../settings.rkt" "../spelling.rkt" "../window.rkt" "../workspace.rkt")

(start-shell!)
(define shell (open-shell!))
(define (record-of view) (view-record (current-workspace) view))
(define (computed view) (hash-ref (document-record-derived (record-of view)) 'spelling #f))
;; the words that are marked, as the view is given them
(define (marked view)
  (define w (current-workspace))
  (define text (text-in view))
  (for*/list ([s (in-list (selection-decorations-for (record-of view) w view (view-state-selection (view-of w view))))] #:when (decoration-set? s)
              [d (in-list (decoration-set->list s))])
    (substring text (decoration-from d) (decoration-to d))))
(define (marks-are view . words) (until (format "~s" words) (lambda () (and (computed view) (equal? (marked view) words)))))
(define (caret! view at) (update-view! view #:selection (selection-cursor at)) (turns))

(test-case "words that are not known are marked, over several lines, and the marks follow the text"
  (define view (open-file! (put! "a.txt" "the caat sat\non the mzt\n")))
  (marks-are view "caat" "mzt")
  (caret! view 0)
  (type! view "xq ")
  (marks-are view "xq" "caat" "mzt"))

(test-case "a word is not marked while the caret is at its end"
  (define view (open-file! (put! "b.txt" "the ")))
  (caret! view 4)
  (run! view 'type-at-caret "caat")
  (until "the check" (lambda () (let ([d (computed view)]) (and d (pair? (decoration-set->list d))))))
  (check-equal? (marked view) '())
  (run! view 'type-at-caret " ")
  (check-equal? (marked view) '("caat"))
  (caret! view 6)
  (check-equal? (marked view) '("caat") "in the middle of it, it stays"))

(test-case "in a note, code, addresses, tags and HTML are not looked at"
  (define view (open-file! (put! "c.md" (string-append "---\ntitle: frnt\n---\n\n# Hedding\n\nThe caat `cde` [lnk](http://plce.example) [[wki]] #tgg <b>\n\n"
                                                      "```racket\n(blck)\n```\n\nhttps://adrs.example and **mzt**\n"))))
  (marks-are view "Hedding" "caat" "lnk" "mzt"))

(test-case "a program's file is not prose, though it opens as text, and one without an ending is"
  (define program (open-file! (put! "d.py" "dfe caat\n")))
  (check-false (prose-in (record-of program)))
  (check-equal? (prose-in (record-of (open-file! (put! "README" "the caat")))) "the caat"))

(test-case "the setting takes the marks away and gives them back"
  (define view (open-file! (put! "e.txt" "the caat")))
  (caret! view 0)
  (marks-are view "caat")
  (set-setting! 'spelling.check #f)
  (until "no marks" (lambda () (not (computed view))))
  (check-equal? (marked view) '())
  (set-setting! 'spelling.check #t)
  (marks-are view "caat"))

(test-case "a long line is checked in pieces, and the places are right"
  (define text (string-append (string-append* (make-list 300 "the cat ")) "caat " (string-append* (make-list 300 "on mat ")) "mzt\nxq"))
  (check-equal? (for/list ([m (in-list (misspellings text))]) (substring text (misspelled-from m) (misspelled-to m))) '("caat" "mzt" "xq"))
  (check-equal? (misspellings "") '())
  (check-equal? (misspelled-suggestions (first (misspellings "caat"))) '("cat" "mat" "sat")))

(test-case "nothing failed in the background"
  (check-equal? (for/list ([r (in-list (recent-reports 100))] #:unless (eq? (report-level r) 'slow)) (report-message r)) '()))
