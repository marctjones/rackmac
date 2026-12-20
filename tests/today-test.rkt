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
         (only-in "../rackmac/date-text.rkt" current-clock))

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
                    '(("Overdue (1)" (("Call J. Roe due 2026-12-18" "2026-12-18" "Calls")))
                      ("Today (2)" (("Send the draft due 2026-12-20" "2026-12-20" "Calls")
                                    ("TODO Draft the letter due 2026-12-20" "2026-12-20" "Letter")))
                      ("Next 7 days (1)" (("Book the room due 2026-12-24" "2026-12-24" "Calls")))
                      ("Later (1)" (("File the brief due 2027-02-01" "2027-02-01" "Calls")))
                      ("No date (1)" (("Read the file" "" "Calls")))))))

  (test-case "Open goes to the task's line; a group row has nothing to open"
    (define rows ((view-rows (panel-view (find-panel 'today)))))
    (define open (car (panel-actions (find-panel 'today))))
    (check-true (panel-action-default? open))
    (check-false ((panel-action-enabled? open) (car rows)))
    (define task (car (row-children (car rows))))
    ((panel-action-proc open) task)
    (check-equal? (send (current-buffer) get-path) (simplify-path calls)))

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
