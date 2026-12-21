#lang racket/base
;; Tasks (rackmac/ext/tasks.rkt): Complete, Start, Cancel and Reopen on the current line, with the note's own
;; workflow; a repeat advancing in place; one activity-log line per change; and Today reading the new fields
;; (start hides a task, warn brings it up, Mark Done completes through Tasks). Loaded through the loader with
;; Library, Markdown and Today (rule 6: no extension module is required here).
(require "no-front.rkt")   ; first: GUI tests must never take keyboard focus
(require "isolated-home.rkt")   ; second: before any ../rackmac module reads a setting
(require rackunit racket/date racket/file racket/list racket/runtime-path racket/string
         "with-builtin-extensions.rkt"
         "../rackmac/command.rkt" "../rackmac/editor.rkt" "../rackmac/panel.rkt"
         (only-in "../rackmac/date-text.rkt" current-clock)
         (only-in "../rackmac/settings.rkt" setting-set!)
         (only-in "../rackmac/buffer-api.rkt" goto-line!))

(define-runtime-path tasks-file "../rackmac/ext/tasks.rkt")

(define lib (make-temporary-directory "tasks-lib~a"))
(define lease (build-path lib "Lease.md"))
(define log (build-path lib "Activity.md"))
;; Sunday 2026-12-20, 14:03
(define now (find-seconds 0 3 14 20 12 2026))

(define (on-line! p line)
  (define b (open-file! p))
  (set-current-buffer! b)
  (goto-line! line b)
  b)
(define (line-of b n) (list-ref (string-split (buffer-string b) "\n" #:trim? #f) (sub1 n)))
(define (log-lines) (filter (lambda (l) (string-prefix? l "- ")) (file->lines log)))

(display-to-file (string-append "---\nworkflow: TODO WAITING | DOING | DONE | CANCELLED\n---\n"
                                "# Lease\n\n"
                                "- [ ] Call Bob due 2026-12-18 ^call\n"
                                "## WAITING Reply from the landlord\n"
                                "- [ ] Pay rent every month due 2026-12-01\n"
                                "- plain item\n")
                 lease)

(with-builtin-extensions '(base library markdown today tasks)
  (setting-set! 'library-folders (list (path->string lib)))

  (parameterize ([current-clock (lambda () now)])
    (test-case "its commands register, with plain-word titles"
      (for ([c (in-list '(complete-task start-task cancel-task reopen-task open-activity-log))])
        (check-not-false (find-command c) (symbol->string c)))
      (check-equal? (command-title (find-command 'complete-task)) "Complete Task"))

    (test-case "Complete Task ticks the box, writes done, and logs one line"
      (define b (on-line! lease 6))
      (run-command 'complete-task)
      (check-equal? (line-of b 6) "- [x] Call Bob due 2026-12-18 ^call done 2026-12-20")
      (check-equal? (log-lines) '("- 2026-12-20 14:03 DONE [[Lease]] Call Bob ^call")))

    (test-case "a heading task moves to the first keyword of the kind, in the note's workflow"
      (define b (on-line! lease 7))
      (run-command 'start-task)
      (check-equal? (line-of b 7) "## DOING Reply from the landlord")
      (run-command 'complete-task)
      (check-equal? (line-of b 7) "## DONE Reply from the landlord done 2026-12-20")
      (check-equal? (last (log-lines)) "- 2026-12-20 14:03 DONE [[Lease]] Reply from the landlord"))

    (test-case "a repeating task stays open with its date moved on; the log still says DONE"
      (define b (on-line! lease 8))
      (run-command 'complete-task)
      (check-equal? (line-of b 8) "- [ ] Pay rent every month due 2027-01-01")
      (check-equal? (last (log-lines)) "- 2026-12-20 14:03 DONE [[Lease]] Pay rent"))

    (test-case "Reopen removes done; Cancel writes it; a line that is no task is left alone"
      (define b (on-line! lease 6))
      (run-command 'reopen-task)
      (check-equal? (line-of b 6) "- [ ] Call Bob due 2026-12-18 ^call")
      (run-command 'cancel-task)
      (check-equal? (line-of b 6) "- [-] Call Bob due 2026-12-18 ^call done 2026-12-20")
      (define before (buffer-string b))
      (goto-line! 9 b)
      (run-command 'complete-task)
      (check-equal? (buffer-string b) before)
      (check-equal? (last (log-lines)) "- 2026-12-20 14:03 CANCELLED [[Lease]] Call Bob ^call"))

    (test-case "one Undo takes a change back"
      (define b (on-line! lease 6))
      (run-command 'reopen-task)
      (run-command 'undo)
      (check-equal? (line-of b 6) "- [-] Call Bob due 2026-12-18 ^call done 2026-12-20"))))

(test-case "it reads only the public API (rackmac/api, date text, Markdown's and the Library's doors)"
  (define forms (call-with-input-file tasks-file
                  (lambda (in) (parameterize ([read-accept-reader #t]) (read in)))))
  (define specs (append* (for/list ([f (in-list (cdr (cadddr forms)))] #:when (and (pair? f) (eq? (car f) 'require)))
                           (cdr f))))
  (define (spec-ok? s)
    (cond [(string? s) (and (member s '("../api.rkt" "../date-text.rkt" "markdown/api.rkt" "library/api.rkt")) #t)]
          [(symbol? s) (regexp-match? #rx"^racket/" (symbol->string s))]
          [else #f]))
  (check-true (pair? specs))
  (for ([s specs]) (check-true (spec-ok? s) (format "~s" s))))

(delete-directory/files lib)
