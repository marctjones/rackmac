#lang racket/base
;; The edit planners and clipboard filters, keyed by document kind (text-engine/edit-planners.rkt; ENGINE-CUT 4, rule 8).
(require "no-front.rkt")
(require "isolated-home.rkt")   ; second: before any ../rackmac module reads a setting
(require rackunit
         (only-in "../rackmac/ext/markdown/md-engine-edit.rkt")   ; Markdown's planner and filters for 'markdown
         "../rackmac/text-engine/edit-planners.rkt"
         (only-in "../rackmac/text-engine/state-kind.rkt" state-kind)
         (only-in "../rackmac/text-engine/document.rkt" make-engine-state)
         (only-in "../rackmac/owner.rkt" make-extension unload-extension! current-extension)
         (only-in "../rally/rally-text/state.rkt" make-editor-state))

(define s (make-editor-state "hello world"))

(test-case "a second planner registered for another document kind does not replace Markdown's"
  (define md (edit-planners 'markdown))
  (check-equal? (length md) 1 "Markdown's own")
  (define e (make-extension 'other-kind-planner))
  (define (other s op from to str) (cons (list (list from to "!")) (add1 from)))
  (parameterize ([current-extension e]) (register-edit-planner! 'probe-kind 'other other))
  (check-equal? (edit-planners 'markdown) md "Markdown's is still the only 'markdown planner")
  (check-equal? (edit-planners 'probe-kind) (list other))
  (check-equal? (plan-edit 'probe-kind s 'insert '((0 . 5)) "x") (cons '((0 5 "!")) '(1)))
  (check-false (plan-edit 'plain-text s 'insert '((0 . 5)) "x") "a kind with no planner: the view edits as usual")
  (unload-extension! e)
  (check-equal? (edit-planners 'probe-kind) '() "gone with its extension")
  (check-equal? (edit-planners 'markdown) md))

(test-case "planners of one kind: by priority, the first answer wins; #f passes on; a raise refuses"
  (define e (make-extension 'priorities))
  (define seen '())
  (define (hi s op from to str) (set! seen (cons 'hi seen)) #f)
  (define (mid s op from to str) (set! seen (cons 'mid seen)) (cons (list (list from to "M")) from))
  (define (lo s op from to str) (set! seen (cons 'lo seen)) (cons (list (list from to "L")) from))
  (parameterize ([current-extension e])
    (register-edit-planner! 'probe-prio 'lo lo #:priority 10)
    (register-edit-planner! 'probe-prio 'hi hi #:priority 300)
    (register-edit-planner! 'probe-prio 'mid mid #:priority 200))
  (check-equal? (plan-edit 'probe-prio s 'range '((1 . 2)) "") (cons '((1 2 "M")) '(1)))
  (check-equal? (reverse seen) '(hi mid) "lo was never asked")
  (define reported #f)
  (parameterize ([current-extension e])
    (register-edit-planner! 'probe-prio 'boom (lambda (s op from to str) (error 'boom "no")) #:priority 400))
  (parameterize ([planner-error-reporter (lambda (name x) (set! reported name))])
    (check-eq? (plan-edit 'probe-prio s 'range '((1 . 2)) "") 'refused "a planner that raises refuses the edit"))
  (check-eq? reported 'boom)
  (unload-extension! e)
  (check-equal? (edit-planners 'probe-prio) '()))

(test-case "per range, last first, on one state: joined, raw edits for unanswered ranges, overlap refuses"
  (define e (make-extension 'ranges))
  (define order '())
  ;; answers only for ranges starting at an even position
  (define (even-only s op from to str)
    (set! order (cons from order))
    (and (even? from) (cons (list (list from to (string-upcase str))) (+ from (string-length str)))))
  (parameterize ([current-extension e]) (register-edit-planner! 'probe-ranges 'even even-only))
  (check-equal? (plan-edit 'probe-ranges s 'insert '((0 . 1) (3 . 4) (6 . 7)) "x")
                (cons '((6 7 "X") (3 4 "x") (0 1 "X")) '(1 4 7)))
  (check-equal? order '(0 3 6) "asked last range first")
  (check-false (plan-edit 'probe-ranges s 'insert '((1 . 2) (3 . 4)) "x") "no range answered: the view's own edit")
  (parameterize ([current-extension e])
    (register-edit-planner! 'probe-ranges 'wide (lambda (s op from to str) (cons (list (list 0 8 str)) 0)) #:priority 500))
  (check-eq? (plan-edit 'probe-ranges s 'insert '((0 . 1) (6 . 7)) "x") 'refused "two ranges' edits overlap")
  (unload-extension! e))

(test-case "clipboard filters by kind: copy first non-#f, paste chained, copied told; another kind untouched"
  (define e (make-extension 'clip))
  (define told 0)
  (parameterize ([current-extension e])
    (register-clipboard-filter! 'probe-clip 'a #:copy (lambda (s from to) #f) #:paste (lambda (s str) (string-append str "a"))
                                #:priority 200)
    (register-clipboard-filter! 'probe-clip 'b #:copy (lambda (s from to) "shown") #:paste (lambda (s str) (string-append str "b"))
                                #:copied (lambda () (set! told (add1 told)))))
  (check-equal? (kind-copy-filter 'probe-clip s 0 5) "shown")
  (check-equal? (kind-paste-filter 'probe-clip s "x") "xab")
  (kind-copied! 'probe-clip)
  (check-equal? told 1)
  (check-false (kind-copy-filter 'plain-text s 0 5))
  (check-equal? (kind-paste-filter 'plain-text s "x") "x")
  (unload-extension! e)
  (check-false (kind-copy-filter 'probe-clip s 0 5)))

(test-case "an engine state carries its kind; a bare state has none"
  (check-eq? (state-kind (make-engine-state "x" #:kind 'markdown)) 'markdown)
  (check-eq? (state-kind (make-engine-state "x")) 'plain-text)
  (check-false (state-kind s) "no planner applies to a state without the field"))
