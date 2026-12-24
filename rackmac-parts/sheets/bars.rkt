#lang rackmac/part
;; The bars above a table that ask for more than a menu can: sorting by several columns, the filter, and the separator to split a column at.
(require racket/list rackmac/elements rackmac/sheets)
(provide sort-bar filter-bar split-bar kind-bar column-names (struct-out picked))

;; "B: Price", or "B" for a column without a heading: of an area with its headings, if it has them.
(define (column-names s where)
  (define headings? (has-headings? s where))
  (for/list ([c (in-inclusive-range (area-left where) (area-right where))])
    (define letters (column-letters (column-number s c)))
    (if headings? (format "~a: ~a" letters (cell-text s (area-top where) c)) letters)))

(define (bar name close! . inside)
  (column #:role 'group #:name name #:padding 6 #:align 'stretch #:keys (hash 'escape close!)
          (apply wrap-row #:gap 6 (append inside (list (icon-button 'dismiss #:name (string-append "Close " name) #:action close!))))))

;; ---- sorting ----------------------------------------------------------------------------------------

(define most-keys 3)
;; names: of the columns that can be chosen. first: which one is chosen at first. sort!: is given a list of (place-among-the-names . down?).
(define (sort-bar names first-one sort! close!)
  (define columns (for/list ([i (in-range most-keys)]) (signal (if (zero? i) (add1 first-one) 0))))      ; 0: none
  (define ways (for/list ([_ (in-range most-keys)]) (signal 0)))
  (define (chosen)
    (remove-duplicates (for/list ([c (in-list columns)] [w (in-list ways)] #:unless (zero? (signal-peek c))) (cons (sub1 (signal-peek c)) (= 1 (signal-peek w)))) #:key car))
  (apply bar "Sort" close!
         (append
          (append* (for/list ([c (in-list columns)] [w (in-list ways)] [i (in-naturals)])
                     (list (text (if (zero? i) "Sort by" "then by"))
                           (choice (cons "(none)" names) #:selection c #:on-change (lambda (n) (signal-set! c n)) #:name (format "Column ~a" (add1 i)))
                           (choice '("A to Z" "Z to A") #:selection w #:on-change (lambda (n) (signal-set! w n)) #:name (format "Order ~a" (add1 i))))))
          (list (button "Sort" #:action (lambda () (define keys (chosen)) (unless (null? keys) (sort! keys) (close!))))))))

;; ---- the filter -------------------------------------------------------------------------------------

;; column: the place among the names. test: as in a condition.
(struct picked (column test words) #:transparent)
(define tests '((contains . "contains") (contains-not . "does not contain") (is . "is") (is-not . "is not") (more . "is more than") (less . "is less than")
                (empty . "is empty") (not-empty . "is not empty")))
(define most-conditions 4)

;; now: the pickeds there are. changed!: is given those that there are then, at each change. counted: a signal of the words that say how many rows show.
(define (filter-bar names now changed! counted close!)
  (define all (signal now))
  (define (set-all! its) (signal-set! all its) (changed! its))
  (define (with i change) (set-all! (for/list ([p (in-list (signal-peek all))] [j (in-naturals)]) (if (= i j) (change p) p))))
  (define (condition-row i)
    (define p (list-ref (signal-peek all) i))
    (define asks? (signal (not (memq (picked-test p) '(empty not-empty)))))
    (row #:gap 6 #:align 'center
         (text (if (zero? i) "Show rows where" "and"))
         (choice names #:selection (picked-column p) #:name (format "Column ~a" (add1 i)) #:on-change (lambda (n) (with i (lambda (p) (picked n (picked-test p) (picked-words p))))))
         (choice (map cdr tests) #:selection (index-where tests (lambda (t) (eq? (car t) (picked-test p)))) #:name (format "Condition ~a" (add1 i))
                 #:on-change (lambda (n)
                               (define test (car (list-ref tests n)))
                               (signal-set! asks? (not (memq test '(empty not-empty))))
                               (with i (lambda (p) (picked (picked-column p) test (picked-words p))))))
         (text-field (picked-words p) #:name (format "Value ~a" (add1 i)) #:placeholder "Value" #:width 140 #:enabled? asks?
                     #:on-edit (lambda (w) (with i (lambda (p) (picked (picked-column p) (picked-test p) w)))))
         (icon-button 'subtract #:name "Remove Condition" #:action (lambda () (if (null? (cdr (signal-peek all))) (clear!) (set-all! (append (take (signal-peek all) i) (drop (signal-peek all) (add1 i)))))))))
  (define (clear!) (set-all! '()) (close!))
  (bar "Filter" close!
       ;; made again only when there are more or fewer, so that a field that is typed in stays
       (signal-view (signal-map length all) (lambda (n) (apply column #:gap 6 (for/list ([i (in-range n)]) (condition-row i)))))
       (button "Add Condition" #:enabled? (signal-map (lambda (its) (< (length its) most-conditions)) all)
               #:action (lambda () (set-all! (append (signal-peek all) (list (picked 0 'contains ""))))))
       (text counted #:live 'polite)
       (button "Clear Filter" #:action clear!)))

;; ---- splitting a column -----------------------------------------------------------------------------

(define separators '(("Space" . " ") ("Comma" . ",") ("Semicolon" . ";") ("Hyphen" . "-") ("Slash" . "/")))
(define (split-bar name split! close!)
  (define which (signal 0))
  (bar "Split Column" close!
       (text (format "Split ~a at each" name))
       (choice (map car separators) #:selection which #:on-change (lambda (n) (signal-set! which n)) #:name "Separator")
       (button "Split" #:action (lambda () (split! (cdr (list-ref separators (signal-peek which)))) (close!)))))

;; ---- the kind of a column ----------------------------------------------------------------------------

(define kinds '((#f . "Worked out from its cells") (text . "Text") (number . "Numbers") (dmy . "Dates, the day first") (mdy . "Dates, the month first") (ymd . "Dates, the year first")))
;; now: the kind that was given, or #f. set!: is given the kind that is chosen, at once.
(define (kind-bar name now set-kind! close!)
  (bar "Kind of Column" close!
       (text (format "Sort and filter ~a as" name))
       (choice (map cdr kinds) #:selection (index-where kinds (lambda (k) (eq? (car k) now))) #:on-change (lambda (n) (set-kind! (car (list-ref kinds n)))) #:name "Kind")
       (text "The file stays as it is." #:foreground 'text-2)))
