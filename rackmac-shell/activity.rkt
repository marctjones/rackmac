#lang racket/base
;; The Activity Log (rackmac #966): what the person was told since the start, and what the kernel reported of a part, newest first, each with its
;; time, how serious it is and whose it is. The panel is one of values, so Copy and Find work in it as in every panel: typing `error` or a
;; part's name into its Find leaves only those rows.
;;
;; It holds what the messages say and is not kept when Rackmac ends: a message can have words of a document in it.
(require racket/contract/base racket/list racket/string racket/treelist
         (only-in "../rally/rally/main.rkt" ask-choice call-soon signal signal-observe! signal-peek signal-ref signal-set!)
         "../rackmac-kernel/main.rkt" "error-place.rkt" "panel.rkt" "part-name.rkt" "workspace.rkt")
(provide activity-details clear-activity
         (contract-out
          ;; What the kernel reported. words: the message that the person is told of it, or #f. From any thread.
          [report-happened! (-> report? (or/c #f string?) void?)]
          ;; When a part wrote it to the log itself, how serious it said that is.
          [logged-level (-> report? (or/c #f 'info 'warning 'error))]))

;; at: seconds. what: a level of a message or of a report. part: the id of whose it is, or #f for Rackmac. own?: whether that part is the
;; person's. source: 'message or 'report. times: how often it happened in a row. place: the file and
;; the line where it went wrong, or #f.
(struct happening (id at what part own? text source times place)
  #:transparent
  #:methods gen:presentable
  [(define (present-text h) (string-join (list (clock (happening-at h)) (kind h) (whose h) (happening-text h)) "\t"))
   (define (present-title h) (happening-text h))
   (define (present-key h) (happening-id h))
   (define (present-cells h) (list (string-append (one-line (happening-text h)) (count-words h)) (whose h) (kind h) (clock (happening-at h))))])

(define (clock seconds)
  (define d (seconds->date seconds))
  (define (two n) (string-append (if (< n 10) "0" "") (number->string n)))
  (string-append (two (date-hour d)) ":" (two (date-minute d))))
(define (kind h)
  (case (happening-what h)
    [(error) "Error"] [(warning) "Warning"] [(load-failed) "Not started"] [(refused) "Refused"] [(slow) "Slow"] [(stopped) "Stopped"] [else "Note"]))
(define (whose h) (if (happening-part h) (part-name (happening-part h)) "Rackmac"))
(define (one-line s) (string-join (string-split s)))
(define (count-words h) (if (= 1 (happening-times h)) "" (format " (~a times)" (happening-times h))))

;; ---- what happened ----------------------------------------------------------------------------------

(define most 500)
(define happenings (signal '()))   ; newest first; only the interface thread changes it
(define last-id 0)

(define (happened! what owner text source [place #f])
  (define own? (and (memq (owner-from owner) '(person installed)) #t))
  (define part (and (not (eq? (owner-from owner) 'kernel)) (or own? (eq? source 'report)) (owner-id owner)))
  (define all (signal-peek happenings))
  (define now (current-seconds))
  (define twin (findf (lambda (h) (told-both-ways? h source text now)) (take all (min 5 (length all)))))
  (define again (and (pair? all) (let ([h (first all)]) (and (eq? (happening-source h) source) (or (not part) (eq? (happening-part h) part)) (equal? (happening-text h) text) h))))
  (cond
    [twin (when (and part (not (happening-part twin)))
            (signal-set! happenings (for/list ([h (in-list all)]) (if (eq? h twin) (struct-copy happening h [part part] [own? own?] [place place]) h))))]
    [again (signal-set! happenings (cons (struct-copy happening again [at now] [times (add1 (happening-times again))] [place place]) (rest all)))]
    [else (set! last-id (add1 last-id))
          (define new (cons (happening last-id now what part own? text source 1 place) all))
          (signal-set! happenings (if (> (length new) most) (take new most) new))])
  (void))
;; A command that fails is reported by the kernel, and the person is told of it: that is one row.
(define (told-both-ways? h source text now)
  (and (not (eq? (happening-source h) source)) (equal? (happening-text h) text) (<= (- now (happening-at h)) 2)))

(define (logged-level r)
  (case (report-detail r) [(logged-info) 'info] [(logged-warning) 'warning] [(logged-error) 'error] [else #f]))
;; The kernel also reports what is of use only to who writes a part. Of the person's own parts that belongs here too.
(define (report-happened! r words)
  (define owner (report-owner r))
  (define level (or (logged-level r) (report-level r)))
  (when (or words (logged-level r) (memq level '(error load-failed stopped))
            (and (memq level '(slow refused)) (memq (owner-from owner) '(person installed))))
    (define at (report-subject r))
    (define text (or words (if (and at (eq? level 'slow)) (format "~a ~a" at (report-message r)) (report-message r))))
    (define place (report-place r))
    (call-soon (lambda () (happened! level owner text 'report place))))
  (void))

(define heard #f)     ; the newest message that is in the log
(define (hear! w)
  (define new (let loop ([all (reverse (treelist->list (workspace-messages w)))])
                (if (or (null? all) (eq? (car all) heard)) '() (cons (car all) (loop (cdr all))))))
  (unless (null? new)
    (set! heard (first new))
    (for ([m (in-list (reverse new))]) (happened! (message-level m) (message-owner m) (message-text m) 'message))))
(void (signal-observe! workspace-signal hear!))

;; ---- the panel --------------------------------------------------------------------------------------

(define-presentation-type happening
  #:contract happening? #:noun "entry" #:default 'activity-details #:examples (list (happening 0 0 'warning #f #f "The file was not saved." 'message 1 #f))
  #:doc "Something that Rackmac told the person, or that went wrong in a part.")
(void
 (register! 'panel 'activity
            (panel "Activity Log" 'bottom (lambda (_ctx) (signal-ref happenings)) #:type 'happening
                   #:columns '(("What happened" #f) ("Part" 140) ("Kind" 90) ("Time" 60)) #:empty "Nothing to report")))

(define-command (activity-details [entry happening-type #:from-subject])
  #:title "Details\u2026" #:help "Shows all of what happened, and what can be done about the part." #:repeatable? #f
  (call-soon (lambda () (show-details entry))))

(define (show-details h)
  (define part (and (happening-own? h) (happening-part h)))
  (define can-go? (and part (not (part-off? part))))
  (define place (happening-place h))
  (define answers `(("OK" . ,void)
                    ,@(if place `((,(place-button place) . ,(lambda () (show-error-place! place)))) '())
                    ,@(if (and part (not place)) `(("Show Parts" . ,(lambda () (void (run-from-window! (active-view (signal-peek workspace-signal)) 'show-parts))))) '())
                    ,@(if can-go? `(("Turn Off Part" . ,(lambda () (turn-off-part! part)))) '())))
  (ask-choice #f
              (if (happening-part h) (format "~a in \u201C~a\u201D at ~a" (kind h) (whose h) (clock (happening-at h))) (format "~a at ~a" (kind h) (clock (happening-at h))))
              (map car answers) (lambda (answer) (when answer ((cdr (list-ref answers answer)))))
              #:detail (string-append (happening-text h) (count-words h) (if place (format "\n~a" (place-words place)) "")) #:default 0))

(define-command (clear-activity)
  #:title "Clear Activity Log" #:help "Takes everything out of the Activity Log." #:repeatable? #f
  (call-soon (lambda () (void (signal-set! happenings '())))))
