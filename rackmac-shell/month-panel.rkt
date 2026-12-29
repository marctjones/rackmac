#lang racket/base
;; The panel Calendar (rackmac #1020): which days of a month have something due in the notes, or an appointment in a calendar file that shows in Today. A day that is chosen
;; there shows in the panel Today, before everything else. How the month is drawn says the service `calendar`, whose provider is a part.
(require racket/contract/base racket/list
         (only-in "../rally/rally/main.rkt" call-soon computed signal signal-map signal-observe! signal-peek signal-ref signal-set! signal-view text)
         "../rackmac-elements/main.rkt" (only-in "../rackmac-elements/kinds.rkt" make-element-view) "../rackmac-kernel/main.rkt" (only-in "../rackmac-kernel/window.rkt" kernels-own)
         (only-in "../rackmac-markdown/outline.rkt" date-add-days parse-date) "../rackmac-notes/calendar.rkt"
         "count-days.rkt" "date-words.rkt" "entries.rkt" "note-calendar.rkt" "note-tasks.rkt" "panel.rkt" "registry-changes.rkt" "views.rkt" "workspace.rkt" (only-in "../rackmac-elements/owners.rkt" while-attached!))

(define slot-doc "Draws the month of the panel Calendar.")
(void
 (register! 'service-slot 'calendar (make-service-slot 'calendar (-> calendar-request? view?) #f #:deadline 200 #:doc slot-doc) #:doc slot-doc)
 (register! 'setting 'services.calendar (make-setting-spec 'services.calendar symbol? 'default #:doc "Which provider the service calendar uses.")))

(define (month-of day) (let ([its (parse-date day)]) (cons (first its) (second its))))
(define (ends-of shown)         ; its first and its last day
  (define (first-of y m) (number->day (day->number (format "~a-~a-1" y m))))
  (define-values (y m) (values (car shown) (cdr shown)))
  (cons (first-of y m) (date-add-days (if (= m 12) (first-of (add1 y) 1) (first-of y (add1 m))) -1)))
(define (context-now) (let ([w (signal-ref workspace-signal)]) (make-context w #:view (active-view w) #:source 'menu)))

(define (marks-of shown)        ; day -> how many things
  (define ends (ends-of shown))
  (define due (for/fold ([all (hash)]) ([day (in-list (days-with-tasks (context-now)))] #:when (string<=? (car ends) day (cdr ends))) (hash-update all day add1 0)))
  (for*/fold ([all due]) ([n (in-range (day->number (car ends)) (add1 (day->number (cdr ends))))] [day (in-value (number->day n))] [its (in-value (length (appointments-on day)))]
                          #:unless (zero? its))
    (hash-update all day (lambda (had) (+ had its)) 0)))

(define provider (following (lambda (chain) (provider-of 'calendar chain)) active-view))
(define (build)
  (define month (signal (month-of (today))))
  (define marks (computed (lambda () (marks-of (signal-ref month))) #:equal? equal?))
  ;; asked again with each change of the workspace, so that the day is not that of the start for long
  (define day (computed (lambda () (signal-ref workspace-signal) (today)) #:equal? equal?))
  (define chosen (computed day-in-today))
  (define (turn! y m) (signal-set! month (cons y m)))
  (define request (calendar-request month marks day chosen (kernels-own (lambda (y m) (call-soon (lambda () (turn! y m))))) (kernels-own (lambda (d) (call-soon (lambda () (show-day-in-today! d))))) (kernels-own whole-day)))
  (define drawn
    (signal-view #:grow 1 provider
      (lambda (_)
        (with-handlers ([exn:fail? (lambda (_) (text "The calendar could not be shown."))])       ; the kernel has told of it
          (view-element ((service-ref 'calendar (context-scope (make-context (signal-peek workspace-signal) #:source 'menu))) request))))))
  (while-attached! drawn (lambda ()
                           (define stop (signal-observe! month (lambda (m) (look-at-calendars! #:month (ends-of m)))))
                           (look-at-calendars! #:month (ends-of (signal-peek month)))
                           (lambda () (stop) (look-at-calendars! #:month #f))))
  drawn)
(void (register! 'panel 'calendar (panel "Calendar" 'right (make-element-view "Calendar" build))))
