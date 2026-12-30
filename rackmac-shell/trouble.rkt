#lang racket/base
;; Telling the person when a part did not start, or was stopped or passed over because it kept failing (rackmac #942). The kernel says so to
;; the service `reporter`; what is of use only to who writes the part, such as a call that took long, goes to the Activity Log and to Racket's log. What
;; a part writes to the log itself comes the same way.
(require racket/path racket/string (only-in "../rally/rally/main.rkt" call-soon shortcut->string) (only-in "../rally/rally/element.rkt" menu-label-text)
         "../rackmac-kernel/main.rkt" "activity.rkt" "keys.rkt" "own-keys.rkt" "part-name.rkt" "trouble-bar.rkt" "workspace.rkt")

(define (told r)
  (define logged (logged-level r))
  (if logged
      (log-message (current-logger) logged (owner-id (report-owner r)) (report-message r) #f)      ; what a part wrote itself
      (log-message (current-logger) 'warning 'rackmac-kernel (format "~a: ~a: ~a" (report-level r) (owner-id (report-owner r)) (report-message r)) #f))
  (define words (for-the-person r))
  (report-happened! r words)
  ;; Not here: the kernel may be in the middle of a commit.
  (needs-answer! r words)
  (when words (call-soon (lambda () (change-workspace! (message-change (make-message words #:level 'warning)))))))

(define (for-the-person r)
  (define o (report-owner r))
  (define subject (report-subject r))
  (define part (format (if (eq? (owner-from o) 'shipped) "Rackmac\u2019s part \u201C~a\u201D" "The part \u201C~a\u201D") (part-name (owner-id o))))
  (cond
    [(eq? (report-detail r) 'turned-off)
     (format (if (eq? (owner-from o) 'shipped)
                 "~a kept failing and was stopped. If something is missing now, start Rackmac again."
                 "~a kept failing and was turned off. Tools > Parts turns it on again.")
             part)]
    ;; the subject is the part, and the message what it does that the person wants to be told of (docs/TRUST.md §17)
    [(eq? (report-detail r) 'permission) (format "The part \u201C~a\u201D uses what you want to be told of: ~a" (part-name subject) (report-message r))]
    [(eq? (report-detail r) 'set-aside) (format "~a kept failing, so another does its work until the next start." part)]
    ;; the subject is the part's folder, or the service that a part was to provide, or the file with what was allowed
    [(eq? (report-level r) 'load-failed)
     (cond [(path-string? subject) (format "The part \u201C~a\u201D did not start. ~a" (file-name-from-path subject) (report-message r))]
           [(eq? subject 'the-kernel-file) (format "Your own parts are off: ~a" (report-message r))]
           [else (format "The part that you chose for \u201C~a\u201D could not take its place. ~a" subject (report-message r))])]
    [(left-out? (report-detail r)) (without-its-key (left-out-entry (report-detail r)) (left-out-for (report-detail r)))]
    [else #f]))

;; A part's command has no key, since another's has it (#996). Another kind of entry that was left out is for who writes the part.
(define (without-its-key e has-it)
  (define chords (case (entry-kind e) [(key-binding) (list (entry-key e))] [(key-sequence) (entry-key e)] [else #f]))
  (define (title of)
    (define name (invocation-template-command (entry-value of)))
    (define c (registry-lookup 'command name))
    (if c (menu-label-text (command-title (entry-value c))) (symbol->string name)))
  (and chords
       (not (assq (invocation-template-command (entry-value e)) (own-keys-now)))     ; the person has seen to it
       (format "\u201C~a\u201D has no key: \u201C~a\u201D has ~a already. View > Keyboard Shortcuts gives it others. ~a"
               (title e) (title has-it) (string-join (for/list ([c (in-list chords)]) (shortcut->string (chord->shortcut c))) " ")
               (if (null? (cdr chords))
                   (format "To have it come with others, change the part \u201C~a\u201D, or put (replace (key-binding ~s)) into the needs of its part.rktd."
                           (owner-id (entry-owner e)) (key-chord->string (car chords)))
                   (format "To have it come with others, change the part \u201C~a\u201D." (owner-id (entry-owner e)))))))

(void (register! 'service 'reporter (make-provider 'window told "Rackmac's window")))
