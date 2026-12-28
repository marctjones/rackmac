#lang racket/base
;; The time log (docs/OUTLINE-FORMAT.md, section 8): a note with a line for each stretch of work, which says from when until when, on what, and in which note.
;;
;;   - 2027-01-08 09:15-10:00 (0:45) [[Lease]] Read the draft ^read
;;   - 2027-01-08 23:30-2027-01-09 00:15 (0:45) [[Lease]] Call Bob
;;   - 2027-01-09 10:05-running [[Lease]] Budget
;;
;; What is running is in the log itself, so it goes on when the program ends. Times are those of the clock on the wall. Nothing here reads a file or a clock.
(require racket/contract/base racket/list racket/string "../rackmac-markdown/outline.rkt")
(define (time? s) (and (string? s) (regexp-match? #px"^(?:[01]\\d|2[0-3]):[0-5]\\d$" s)))
(define time/c (flat-named-contract 'time/c time?))
(define edits/c (listof (list/c exact-nonnegative-integer? exact-nonnegative-integer? string?)))
(provide
 (contract-out
  ;; to-day, to: when it ended, or #f while it runs. note: a note's name, or #f. what: a task, a heading or other words, "" for the note itself. id: a task's, or #f.
  ;; start, end: where its line is in the log, without the line's end.
  [struct stretch ([day date/c] [from time/c] [to-day (or/c #f date/c)] [to (or/c #f time/c)] [note (or/c #f string?)] [what string?] [id (or/c #f string?)]
                   [start exact-nonnegative-integer?] [end exact-nonnegative-integer?])]
  [stretches (-> string? (listof stretch?))]
  [running (-> (listof stretch?) (or/c #f stretch?))]                    ; what is timed now
  [stretch-days (-> stretch? (listof (cons/c date/c exact-nonnegative-integer?)))]       ; the minutes on each day; none while it runs
  ;; What changes in the log's text, or words that say why nothing can. The time is now. #f when nothing runs.
  [start-edits (-> string? date/c time/c #:note (or/c #f string?) #:what string? #:id (or/c #f string?) (or/c string? edits/c))]
  [stop-edits (-> string? date/c time/c (or/c #f string? edits/c))]
  [forget-edits (-> string? (or/c #f edits/c))]
  [stretch-name (-> stretch? string?)]                                   ; as people see it
  [hours-words (-> exact-nonnegative-integer? string?)]                  ; 75 minutes are 1:15
  [log-start string?]))                                                  ; what a new log begins with

(struct stretch (day from to-day to note what id start end) #:transparent)
(define log-start "# Time Log\n\n")

(define line-rx
  #px"^\\s*[-*+] (\\d{4}-\\d{2}-\\d{2}) (\\d{1,2}:\\d{2})-(?:(?:(\\d{4}-\\d{2}-\\d{2}) )?(\\d{1,2}:\\d{2})(?: \\(\\d+:\\d{2}\\))?|running)(?: \\[\\[([^]]+)\\]\\])?(?:\\s+(.*?))?\\s*$")
(define (in-full t) (if (= (string-length t) 4) (string-append "0" t) t))
(define (line->stretch s start)
  (define m (regexp-match line-rx s))
  (cond
    [(not m) #f]
    [else
     (define-values (day from said-day to note words) (values (second m) (in-full (third m)) (fourth m) (and (fifth m) (in-full (fifth m))) (sixth m) (or (seventh m) "")))
     (define with-id (regexp-match #px"^(.*?)(?:^|\\s+)\\^([A-Za-z0-9][A-Za-z0-9-]*)$" words))
     (and (parse-date day) (or (not said-day) (parse-date said-day)) (time? from) (or (not to) (time? to))
          ;; one that a person wrote may leave out that it ended on the next day
          (stretch day from (and to (or said-day (if (string<? to from) (date-add-days day 1) day))) to note (if with-id (second with-id) words) (and with-id (third with-id)) start (+ start (string-length s))))]))

(define (stretches text)
  (filter values (for/list ([p (in-list (regexp-match-positions* #px"[^\r\n]+" text))]) (line->stretch (substring text (car p) (cdr p)) (car p)))))
(define (runs? s) (not (stretch-to s)))
;; When the log was changed on two computers it has every line of both, and so one that runs beside the same one that ended. One that ended in the minute it began
;; is another: the person stopped and went on.
(define (ended-elsewhere? s all)
  (for/or ([o (in-list all)]) (and (stretch-to o) (not (string=? (stretch-to o) (stretch-from o))) (andmap (lambda (get) (equal? (get o) (get s))) (list stretch-day stretch-from stretch-note stretch-what stretch-id)))))
(define (running all) (for/last ([s (in-list all)] #:when (and (runs? s) (not (ended-elsewhere? s all)))) s))

(define (minute-of time) (+ (* 60 (string->number (substring time 0 2))) (string->number (substring time 3))))
(define (minutes-between day from to-day to) (+ (* 1440 (date-diff day to-day)) (- (minute-of to) (minute-of from))))
(define (stretch-days s)
  (cond
    [(or (runs? s) (negative? (minutes-between (stretch-day s) (stretch-from s) (stretch-to-day s) (stretch-to s)))) '()]
    [else
     (define last-day (date-diff (stretch-day s) (stretch-to-day s)))
     (for*/list ([i (in-range (add1 last-day))]
                 [n (in-value (- (if (= i last-day) (minute-of (stretch-to s)) 1440) (if (= i 0) (minute-of (stretch-from s)) 0)))] #:when (or (positive? n) (zero? last-day)))
       (cons (date-add-days (stretch-day s) i) n))]))

(define (hours-words n) (format "~a:~a" (quotient n 60) (let ([m (remainder n 60)]) (if (< m 10) (format "0~a" m) m))))
(define (stretch-name s) (if (string=? (stretch-what s) "") (or (stretch-note s) "") (stretch-what s)))
(define (line-of s)          ; of one that begins
  (string-append "- " (stretch-day s) " " (stretch-from s) "-running"
                 (if (stretch-note s) (format " [[~a]]" (stretch-note s)) "")
                 (if (string=? (stretch-what s) "") "" (string-append " " (stretch-what s)))
                 (if (stretch-id s) (string-append " ^" (stretch-id s)) "")))

;; ---- changes ----------------------------------------------------------------------------------------

(define (without-line text s)
  (define next (regexp-match-positions #px"\r?\n" text (stretch-end s)))
  (list (stretch-start s) (if next (cdar next) (stretch-end s)) ""))
;; Whatever runs ends now, also when a person or two computers left more than one.
(define (ends text all day time)
  (define its
    (for/list ([s (in-list all)] #:when (runs? s))
      (cond
        [(ended-elsewhere? s all) (without-line text s)]
        [(negative? (minutes-between (stretch-day s) (stretch-from s) day time))
         (format "\u201C~a\u201D is timed from ~a ~a, which is still to come. Correct that time in the note Time Log first." (stretch-name s) (stretch-day s) (stretch-from s))]
        ;; only the word is replaced, so what a person wrote in the line stays
        [else
         (define word (car (regexp-match-positions #rx"running" text (stretch-start s))))
         (list (car word) (cdr word) (time-words s day time))])))
  (or (findf string? its) its))
(define (time-words s day time)
  (format "~a~a (~a)" (if (string=? (stretch-day s) day) "" (string-append day " ")) time (hours-words (minutes-between (stretch-day s) (stretch-from s) day time))))

(define (stop-edits text day time)
  (define all (stretches text))
  (and (ormap runs? all) (ends text all day time)))
(define (start-edits text day time #:note note #:what what #:id id)
  (define all (stretches text))
  (define now (running all))
  (define new (stretch day time #f #f note (string-normalize-spaces what) id 0 0))
  (cond
    [(and now (equal? (stretch-note now) note) (string=? (stretch-what now) (stretch-what new))) (format "\u201C~a\u201D is being timed already." (stretch-name now))]
    [else
     (define others (ends text all day time))
     (define end (string-length text))
     (define break (if (regexp-match? #rx"\r\n" text) "\r\n" "\n"))
     (if (string? others) others
         (append others (list (list end end (string-append (if (regexp-match? #rx"(?:^|\n)$" text) "" break) (line-of new) break)))))]))
(define (forget-edits text)
  (define its (filter runs? (stretches text)))
  (and (pair? its) (map (lambda (s) (without-line text s)) its)))
