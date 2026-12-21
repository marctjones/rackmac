#lang racket/base
;; Today (rackmac/ext/today.rkt): the Library's open tasks grouped by when they are due, read from the
;; Library index through its door. Loaded through the loader with Library and Markdown (rule 6: no
;; extension module is required here), on a temporary Library, with the day fixed by date-text's clock.
(require "no-front.rkt")   ; first: GUI tests must never take keyboard focus
(require "isolated-home.rkt")   ; second: before any ../rackmac module reads a setting
(require rackunit racket/class racket/date racket/file racket/list racket/runtime-path
         "with-builtin-extensions.rkt"
         "../rackmac/command.rkt" "../rackmac/editor.rkt" "../rackmac/panel.rkt"
         (only-in "../rackmac/settings.rkt" setting-set!)
         (only-in "../rackmac/date-text.rkt" current-clock)
         (only-in "../rackmac/buffer-api.rkt" goto-line!))

(define-runtime-path today-file "../rackmac/ext/today.rkt")

(define lib (make-temporary-directory "today-lib~a"))
(define (note! rel text)
  (define p (build-path lib rel))
  (display-to-file text p #:exists 'truncate)
  p)

;; Noon on 2026-12-20, local time: the day the tests call today.
(define today-secs (find-seconds 0 0 12 20 12 2026))

(define calls
  (note! "calls.md"
         (string-append "# Calls\n"
                        "- [ ] Call J. Roe due 2026-12-18\n"
                        "- [ ] Send the draft due 2026-12-20\n"
                        "- [x] Old done task due 2026-12-01\n"
                        "- [ ] Book the room due 2026-12-24\n"
                        "- [ ] File the brief due 2027-02-01\n"
                        "- [ ] Read the file\n")))
(define letter (note! "letter.md" "# Letter\n\n## TODO Draft the letter due 2026-12-20\n"))
(define plan (note! "plan.md" (string-append "# Plan\n"
                                             "- [ ] Not yet start 2027-03-01 due 2027-03-10\n"
                                             "- [ ] Filing due 2027-01-15 warn 4w\n"
                                             "- [/] Second due 2026-12-22 !2\n"
                                             "- [ ] First due 2026-12-22 !1\n")))

(define (panel-tree)
  (for/list ([r ((view-rows (panel-view (find-panel 'today))))])
    (list (car (row-cells r)) (map row-cells (row-children r)))))

(with-builtin-extensions '(base library markdown today)
  (setting-set! 'library-folders (list (path->string lib)))
  (run-launch-handlers-of 'library 'launch-enable)          ; the index opens, as at launch
  (let loop ([n 0])
    (unless (or (pair? ((view-rows (panel-view (find-panel 'today))))) (> n 500)) (sleep 0.02) (loop (add1 n))))

  (parameterize ([current-clock (lambda () today-secs)])
    (test-case "its commands and panel register, with plain-word titles"
      (check-not-false (find-command 'show-today))
      (check-equal? (command-title (find-command 'show-today)) "Today")
      (check-equal? (panel-place (find-panel 'today)) 'right)
      (check-equal? (map panel-action-label (panel-actions (find-panel 'today))) '("Open" "Mark Done")))

    (test-case "open tasks are grouped Overdue, Today, Next 7 days, Later, No date; done tasks are left out"
      (check-equal? (panel-tree)
                    '(("Overdue (1)" (("Call J. Roe" "2026-12-18" "Calls")))
                      ("Today (2)" (("Send the draft" "2026-12-20" "Calls")
                                    ("TODO Draft the letter" "2026-12-20" "Letter")))
                      ("Next 7 days (3)" (("First" "2026-12-22" "Plan") ("Second" "2026-12-22" "Plan")
                                          ("Book the room" "2026-12-24" "Calls")))
                      ("Coming up (1)" (("Filing" "2027-01-15" "Plan")))
                      ("Later (1)" (("File the brief" "2027-02-01" "Calls")))
                      ("No date (1)" (("Read the file" "" "Calls"))))
                    "in progress shows; a later start hides a task; warn brings it up; !1 before !2 on a day")))

  (test-case "Open goes to the task's line; a group row has nothing to open"
    (define rows ((view-rows (panel-view (find-panel 'today)))))
    (define open (car (panel-actions (find-panel 'today))))
    (check-true (panel-action-default? open))
    (check-false ((panel-action-enabled? open) (car rows)))
    (define task (car (row-children (car rows))))
    ((panel-action-proc open) task)
    (check-equal? (send (current-buffer) get-path) (simplify-path calls)))

  (test-case "dates in words, read against Sunday 2026-12-20"
    (define (p text [today "2026-12-20"]) ((extension-ref "today" 'parse-natural-date) text today))
    (check-equal? (p "today") "2026-12-20")
    (check-equal? (p "Tomorrow") "2026-12-21")
    (check-equal? (p "friday") "2026-12-25")
    (check-equal? (p "Fri") "2026-12-25")
    (check-equal? (p "next Friday") "2026-12-25")
    (check-equal? (p "sunday") "2026-12-27" "the same weekday as today is a week on")
    (check-equal? (p "in 3 days") "2026-12-23")
    (check-equal? (p "in 2 weeks") "2027-01-03")
    (check-equal? (p "1 week from now") "2026-12-27")
    (check-equal? (p "next month") "2027-01-20")
    (check-equal? (p "in 1 month" "2027-01-31") "2027-02-28" "a month on from the 31st is the month's last day")
    (check-equal? (p "end of month") "2026-12-31")
    (check-equal? (p "Dec 21") "2026-12-21")
    (check-equal? (p "Jan 5") "2027-01-05" "a day already passed this year is next year's")
    (check-equal? (p "21 December 2027") "2027-12-21")
    (check-equal? (p "December 21st, 2027") "2027-12-21")
    (check-equal? (p "2027-03-01") "2027-03-01")
    (check-false (p "Feb 30"))
    (check-false (p "2026-02-30"))
    (check-false (p "12/11") "slash dates read differently in different countries")
    (check-false (p "someday")))

  (test-case "Set Due Date writes the date on the current line, replacing one already there"
    (define set-due (extension-ref "today" 'set-due-text))
    (check-equal? (set-due "- [ ] Call J. Roe" "2026-12-21") "- [ ] Call J. Roe due 2026-12-21")
    (check-equal? (set-due "- [ ] Call due 2026-12-01 today" "2026-12-21") "- [ ] Call due 2026-12-21 today")
    (define p (note! "due.md" "# Due\n- [ ] Pay the invoice\n"))
    (define b (open-file! p))
    (set-current-buffer! b)
    (goto-line! 2 b)
    (parameterize ([current-clock (lambda () today-secs)])
      (call-with-answers '("next friday") (lambda () (run-command 'set-due-date))))
    (check-equal? (buffer-string b) "# Due\n- [ ] Pay the invoice due 2026-12-25\n"))

  (test-case "Mark Done ticks the task in its note and saves it"
    (define rows ((view-rows (panel-view (find-panel 'today)))))
    (define done (cadr (panel-actions (find-panel 'today))))
    ((panel-action-proc done) (car (row-children (car rows))))
    (check-regexp-match #rx"- \\[x\\] Call J. Roe due 2026-12-18" (file->string calls))))

(test-case "it reads only the public API (rackmac/api, the core's date text and the Library's door)"
  (define forms (call-with-input-file today-file
                  (lambda (in) (parameterize ([read-accept-reader #t]) (read in)))))
  (define specs (append* (for/list ([f (in-list (cdr (cadddr forms)))] #:when (and (pair? f) (eq? (car f) 'require)))
                           (cdr f))))
  (define (spec-ok? s)
    (cond [(string? s) (and (member s '("../api.rkt" "../date-text.rkt" "library/api.rkt")) #t)]
          [(symbol? s) (regexp-match? #rx"^racket/" (symbol->string s))]
          [else #f]))
  (check-true (pair? specs))
  (for ([s specs]) (check-true (spec-ok? s) (format "~s" s))))

(delete-directory/files lib)
