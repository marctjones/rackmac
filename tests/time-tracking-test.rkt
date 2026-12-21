#lang racket/base
;; Time Tracking (rackmac/ext/time-tracking.rkt): the log's lines and totals (pure), then the timer
;; commands against a Time Log note in the first Library folder, on disk and in its open tab. Loaded
;; through the loader (rule 6: no extension module is required here); the clock is fixed through
;; date-text's current-clock.
(require "no-front.rkt")   ; first: GUI tests must never take keyboard focus
(require "isolated-home.rkt")   ; second: before any ../rackmac module reads a setting
(require rackunit racket/date racket/file racket/list racket/runtime-path
         "with-builtin-extensions.rkt"
         "../rackmac/command.rkt" "../rackmac/editor.rkt"
         (only-in "../rackmac/date-text.rkt" current-clock)
         (only-in "../rackmac/settings.rkt" setting-set!))

(define-runtime-path tt-file "../rackmac/ext/time-tracking.rkt")

(define lib (make-temporary-directory "time-lib~a"))
(define log (build-path lib "Time Log.md"))

;; 2026-12-16 is a Wednesday.
(define (at day h m) (find-seconds 0 m h day 12 2026))
(define-syntax-rule (at-time day h m body ...) (parameterize ([current-clock (lambda () (at day h m))]) body ...))

(with-builtin-extensions '(base library markdown time-tracking)
  (define (tt name) (extension-ref 'time-tracking name))
  (define parse (tt 'parse-time-entry))
  (define line (tt 'time-entry-line))
  (define minutes (tt 'entry-minutes))
  (define hours (tt 'minutes->hours))
  (define week-start (tt 'week-start))
  (define totals (tt 'time-totals))
  (define report (tt 'time-report-text))
  (define entry-label (tt 'time-entry-label))

  (test-case "a finished line and a running line read back, and write out the same"
    (define a (parse "- 2026-12-20 09:15-10:00 (0:45) Lease review"))
    (check-equal? (minutes a) 45)
    (check-equal? (entry-label a) "Lease review")
    (check-equal? (line a) "- 2026-12-20 09:15-10:00 (0:45) Lease review")
    (define r (parse "- 2026-12-20 10:05-running Board minutes"))
    (check-equal? (line r) "- 2026-12-20 10:05-running Board minutes")
    (check-equal? (minutes r 625) 20 "a running entry counts to now")
    (check-equal? (minutes (parse "- 2026-12-20 9:15-10:00 Hand edited")) 45 "a hand-written line without its total reads")
    (check-false (parse "- Lease review"))
    (check-false (parse "- 2026-12-20 25:00-26:00 Bad hours"))
    (check-false (parse "Some prose 2026-12-20 09:15-10:00 x")))

  (test-case "a stretch past midnight counts to its end the next day"
    (check-equal? (minutes (parse "- 2026-12-20 23:30-00:15 (0:45) Late filing")) 45))

  (test-case "hours are decimal, to the tenth"
    (check-equal? (hours 45) "0.8")
    (check-equal? (hours 90) "1.5")
    (check-equal? (hours 0) "0.0")
    (check-equal? (hours 61) "1.0"))

  (test-case "the week starts on Monday"
    (check-equal? (week-start "2026-12-16") "2026-12-14")
    (check-equal? (week-start "2026-12-14") "2026-12-14")
    (check-equal? (week-start "2026-12-20") "2026-12-14")
    (check-equal? (week-start "2027-01-01") "2026-12-28"))

  (test-case "totals add finished entries in the range, most time first; running ones wait"
    (define es (map parse '("- 2026-12-14 09:00-10:00 (1:00) A"
                            "- 2026-12-15 09:00-09:30 (0:30) B"
                            "- 2026-12-16 09:00-10:30 (1:30) B"
                            "- 2026-12-16 11:00-running A"
                            "- 2026-12-10 09:00-17:00 (8:00) A")))
    (check-equal? (totals es "2026-12-14" "2026-12-16") '(("B" . 120) ("A" . 60)))
    (define text (report es "2026-12-16"))
    (check-true (regexp-match? #rx"This week, from 2026-12-14" text))
    (check-true (regexp-match? #rx"\\| B \\| 2:00 \\| 2.0 \\|" text))
    (check-true (regexp-match? #rx"Last week, 2026-12-07 to 2026-12-13" text))
    (check-true (regexp-match? #rx"\\| A \\| 8:00 \\| 8.0 \\|" text)))

  (test-case "with no Library folder nothing is written"
    (setting-set! 'library-folders '())
    (at-time 16 9 0 (call-with-answers '("Nowhere") (lambda () (run-command 'start-timer))))
    (check-false (file-exists? log)))

  (setting-set! 'library-folders (list (path->string lib)))

  (test-case "starting makes the log with a running line; starting another stops the first"
    (at-time 16 9 0 (call-with-answers '("Lease review") (lambda () (run-command 'start-timer))))
    (check-equal? (file->string log) "# Time Log\n\n- 2026-12-16 09:00-running Lease review\n")
    (check-equal? (entry-label ((tt 'running-entry))) "Lease review")
    (at-time 16 9 45 (call-with-answers '("Board minutes") (lambda () (run-command 'start-timer))))
    (check-equal? (file->string log)
                  (string-append "# Time Log\n\n- 2026-12-16 09:00-09:45 (0:45) Lease review\n"
                                 "- 2026-12-16 09:45-running Board minutes\n")))

  (test-case "stopping finishes the running line; stopping again changes nothing"
    (at-time 16 10 15 (run-command 'stop-timer))
    (define after (file->string log))
    (check-equal? after
                  (string-append "# Time Log\n\n- 2026-12-16 09:00-09:45 (0:45) Lease review\n"
                                 "- 2026-12-16 09:45-10:15 (0:30) Board minutes\n"))
    (check-false ((tt 'running-entry)))
    (at-time 16 10 20 (run-command 'stop-timer))
    (check-equal? (file->string log) after))

  (test-case "with the log open, a stop goes into its tab, unsaved, and one Undo takes it back"
    (at-time 16 11 0 (call-with-answers '("Call") (lambda () (run-command 'start-timer))))
    (define saved (file->string log))
    (run-command 'open-time-log)
    (define b (current-buffer))
    (at-time 16 11 10 (run-command 'stop-timer))
    (check-true (regexp-match? #rx"11:00-11:10 \\(0:10\\) Call\n$" (buffer-string b)))
    (check-equal? (file->string log) saved "the file is left for the person to save")
    (run-command 'undo)
    (check-equal? (buffer-string b) saved))

  (test-case "the report opens in its own tab"
    (at-time 16 12 0 (run-command 'show-time-report))
    (define text (buffer-string (current-buffer)))
    (check-true (regexp-match? #rx"^# Time Report" text))
    (check-true (regexp-match? #rx"\\| Lease review \\| 0:45 \\| 0.8 \\|" text))))

(test-case "it reads only the public API (rackmac/api, date-text and the Library's door)"
  (define forms (call-with-input-file tt-file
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
