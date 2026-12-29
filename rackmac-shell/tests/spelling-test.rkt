#lang racket/base
;; The part spelling and what it stands on: spelling.rkt, `derived` with a setting, `text-decorations` with a selection (rackmac #901).
;; The words that count as right are isolated.rkt's: the system's checker is never asked.
(require "isolated.rkt" "support.rkt" rackunit racket/list racket/string
         (only-in "../../rally/rally/editor.rkt" decoration-from decoration-kind decoration-set? decoration-set->list decoration-to sel-range-from sel-range-to selection-cursor selection-main)
         (only-in "../../rally/rally/test.rkt" accessibility-node-name click! find find-all handle-node press!) (only-in "../../rally/rally/platform/spelling.rkt" check-spelling current-spelling-backend make-spelling-backend)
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
              [d (in-list (decoration-set->list s))] #:when (eq? (decoration-kind d) 'mark))      ; not what stands for a note's front matter
    (substring text (decoration-from d) (decoration-to d))))
(define (whole view)     ; also what is not shown yet
  (define text (text-in view))
  (define all (computed view))
  (and all (for/list ([d (in-list (decoration-set->list all))]) (substring text (decoration-from d) (decoration-to d)))))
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
  (run! view 'type-at-caret "z")
  (check-equal? (marked view) '() "nor when more of it is typed after a pause")
  (until "the next check" (lambda () (equal? (whole view) '("caatz"))))
  (run! view 'delete-at-caret 'back)
  (check-equal? (marked view) '())
  (run! view 'type-at-caret " ")
  (check-equal? (marked view) '("caat"))
  (caret! view 6)
  (check-equal? (marked view) '("caat") "in the middle of it, it stays"))

(test-case "in a note, code, addresses, tags and HTML are not looked at"
  (define view (open-file! (put! "c.md" (string-append "---\ntitle: frnt\n---\n\n# Hedding\n\nThe caat `cde` [lnk](http://plce.example) [[wki]] #tgg <b>\n\n"
                                                      "```racket\n(blck)\n```\n\nhttps://adrs.example and **mzt**\n"))))
  (marks-are view "Hedding" "caat" "lnk" "mzt"))

(test-case "in a long note too, which is asked for a part at a time"
  (define prose (string-append* (make-list 1200 "the cat sat on the mat\n")))
  (define view (open-file! (put! "long.md" (string-append prose "\n`mzt` caat **xq**\n\n```\nmzt\n" (string-append* (make-list 900 "mzt mzt mzt mzt mzt mzt\n")) "```\n\nmzt\n"))))
  (define all (misspellings-of (record-of view)))
  (check-equal? (map misspelled-word all) '("caat" "xq" "mzt"))
  (check-equal? (for/list ([m (in-list all)]) (substring (text-in view) (misspelled-from m) (misspelled-to m))) '("caat" "xq" "mzt")))

(test-case "a program's file is not prose, though it opens as text, and one without an ending is"
  (define program (open-file! (put! "d.py" "dfe caat\n")))
  (check-equal? (misspellings-of (record-of program)) '())
  (check-equal? (map misspelled-word (misspellings-of (record-of (open-file! (put! "README" "the caat"))))) '("caat")))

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

(define (hand view) (call-service 'documents 'hand (document-record-ref (record-of view)) '(read commit-one)))
;; What a right click shows, as the key for it does.
(define (menu-items) (press! shell '(shift f10)) (turns 20) (find-all shell #:role 'menu-item))
(define (own-items _view)
  (begin0 (filter (lambda (t) (member t '("cat" "mat" "sat" "Learn Spelling" "Ignore Spelling"))) (map (lambda (h) (accessibility-node-name (handle-node h))) (menu-items)))
          (press! shell 'escape)
          (turns)))
(define (choose! _view title)
  (menu-items)
  (click! (find shell #:role 'menu-item #:name title))
  (turns 30))

(test-case "a right click on a misspelled word offers others, and the chosen one takes its place as one step"
  (define view (open-file! (put! "f.txt" "the cat\nthe caat sat\n")))
  (marks-are view "caat")
  (caret! view 2)
  (check-equal? (own-items view) '() "nothing on a word that is right")
  (caret! view 14)
  (check-equal? (own-items view) '("cat" "mat" "sat" "Learn Spelling" "Ignore Spelling"))
  (choose! view "cat")
  (until "the word" (lambda () (equal? (text-in view) "the cat\nthe cat sat\n")))
  (run! view 'undo)
  (check-equal? (text-in view) "the cat\nthe caat sat\n"))

(test-case "a right click is about the word under the pointer, wherever the caret was"
  ;; one paragraph, so that every row is full and there is a word in the middle of the window
  (define view (open-file! (put! "k.txt" (string-append "mzt\n" (string-append* (make-list 2400 "caat "))))))
  (turns 30)
  (caret! view 1)
  (click! (last (find-all shell #:role 'text-input #:name "k.txt")) #:button 'right)
  (turns 20)
  (check-equal? (for/list ([h (in-list (find-all shell #:role 'menu-item))] #:when (member (accessibility-node-name (handle-node h)) '("cat" "mat" "sat"))) (accessibility-node-name (handle-node h)))
                '("cat" "mat" "sat") "for mzt, mat would be the first")
  (press! shell 'escape)
  (turns))

(test-case "with checking off, a right click offers the same"
  (define view (open-file! (put! "g.txt" "the caat")))
  (set-setting! 'spelling.check #f)
  (caret! view 6)
  (check-equal? (first (own-items view)) "cat")
  (set-setting! 'spelling.check #t))

(test-case "the next misspelled word is selected, and after the last one the first again"
  (define view (open-file! (put! "h.txt" "the caat sat on mzt")))
  (define (chosen) (let ([r (selection-main (view-state-selection (view-of (current-workspace) view)))]) (list (sel-range-from r) (sel-range-to r))))
  (caret! view 0)
  (for ([place (in-list '((4 8) (16 19) (4 8)))])
    (check-equal? (run! view 'next-misspelled) 'done)
    (turns)
    (check-equal? (chosen) place))
  (check-equal? (run! view 'correct-spelling "cat" (hand view)) 'done "of what is selected too")
  (check-equal? (text-in view) "the cat sat on mzt"))

(test-case "a word that is ignored or learned is no longer marked, in any document"
  (define one (open-file! (put! "i.txt" "the caat mzt xq")))
  (define two (open-file! (put! "j.txt" "a mzt Caat")))
  (marks-are one "caat" "mzt" "xq")
  (caret! one 5)
  (run! one 'ignore-spelling)
  (marks-are one "mzt" "xq")
  (marks-are two "mzt")
  (caret! one 10)
  (run! one 'learn-spelling)
  (marks-are one "xq")
  (check-equal? (check-spelling "mzt") '() "the system, here its stand-in, knows it"))

(test-case "without a checker nothing is marked, and why is known"     ; the last that checks: it is not tried again
  (define tries 0)
  (define (none . _) (set! tries (add1 tries)) (raise (exn:fail:unsupported "no dictionary" (current-continuation-marks))))
  (parameterize ([current-spelling-backend (make-spelling-backend #:name 'none #:check none #:languages list #:learn! void #:forget! void)])
    (check-equal? (misspellings "thhe\nczt") '())
    (check-equal? tries 1))
  (check-equal? (spelling-problem) "no dictionary"))

(test-case "nothing failed in the background"
  (check-equal? (for/list ([r (in-list (recent-reports 100))] #:unless (eq? (report-level r) 'slow)) (report-message r)) '()))
