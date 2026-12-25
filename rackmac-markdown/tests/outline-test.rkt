#lang racket/base
;; The outline grammar (outline.rkt, rackmac #764): the numbered examples of docs/OUTLINE-FORMAT.md are the
;; conformance suite, read from the spec itself so the two cannot drift; then rackcheck properties: any text
;; reads and writes back byte for byte, fields written read back as written, a field set changes that field
;; only, and the parse does not depend on the keyword parameters a setting once pushed in.
(require rackunit rackcheck racket/list racket/string racket/file racket/port racket/runtime-path
         "../outline.rkt" (only-in "../ast.rkt" heading-keywords date-keywords))

(define-runtime-path spec "../../docs/OUTLINE-FORMAT.md")

;; ---- the spec's examples -------------------------------------------------------------------------------

;; (list kind number input expected-sexps): kind 'line or 'note, from ```example N and ```note-example N.
(define (spec-examples)
  (for/list ([m (in-list (regexp-match* #px"```(example|note-example) (\\d+)\n(.*?)\n=>\n(.*?)\n```"
                                        (file->string spec) #:match-select cdr))])
    (list (if (equal? (first m) "example") 'line 'note)
          (string->number (second m))
          (third m)
          (with-input-from-string (fourth m) (lambda () (for/list ([x (in-port read)]) x))))))

(define (summary-of-line s)
  (define l (parse-item-line s))
  (append (list (item-line-form l) (item-line-kind l builtin-workflow) (item-line-keyword l) (item-line-title-text l))
          (for/list ([f (in-list (item-line-fields l))]) (field->text (field-name f) (field-value f)))
          (if (item-line-braces l) (list (cons 'braces (braces-pairs (item-line-braces l)))) '())
          (if (item-line-mismatch? l builtin-workflow) '(mismatch) '())))

(define (summary-of-item i n)
  (define l (outline-item-item i))
  (take (list (outline-item-line i) (item-line-keyword l) (item-line-title-text l)
              (item-line-kind l (outline-item-workflow i)) (outline-item-tags i) (outline-item-people i))
        n))

(test-case "the spec's numbered examples (the conformance suite)"
  (define examples (spec-examples))
  (check-true (>= (length examples) 30) "the spec's examples were found")
  (check-equal? (map second examples) (range 1 (add1 (length examples))) "numbered 1, 2, 3 ... in order")
  (for ([ex (in-list examples)])
    (define-values (kind n input expected) (apply values ex))
    (case kind
      [(line)
       (check-equal? (summary-of-line input) (car expected) (format "example ~a" n))
       (check-equal? (item-line->string (parse-item-line input)) input (format "example ~a writes back" n))]
      [(note)
       (check-equal? (for/list ([i (in-list (outline-items input))]) (summary-of-item i (length (car expected))))
                     expected (format "example ~a" n))])))

;; ---- by hand ---------------------------------------------------------------------------------------------

(test-case "workflows read four groups, or nothing"
  (check-equal? (parse-workflow "TODO WAITING | DOING | DONE | CANCELLED")
                (workflow '("TODO" "WAITING") '("DOING") '("DONE") '("CANCELLED")))
  (check-equal? (parse-workflow "TODO | | DONE |") (workflow '("TODO") '() '("DONE") '()))
  (check-false (parse-workflow "TODO | DONE"))
  (check-false (parse-workflow "TODO | DOING | DONE | CANCELLED | X"))
  (check-false (parse-workflow "todo | doing | done | cancelled"))
  (check-false (parse-workflow "TODO | DOING | TODO | X"))
  (check-false (parse-workflow " | DOING | DONE | X") "open needs a keyword")
  (check-equal? (workflow->string builtin-workflow) "TODO | DOING | DONE | CANCELLED")
  (check-equal? (workflow-first (parse-workflow "TODO WAITING | DOING | DONE FILED | X") 'done) "DONE")
  (check-equal? (workflow-kind builtin-workflow "CANCELLED") 'cancelled))

(test-case "a note's workflow comes from its front matter, a bad one falls back to the built-in"
  (check-equal? (note-workflow '(("workflow" . "A | B | C | D"))) (workflow '("A") '("B") '("C") '("D")))
  (check-equal? (note-workflow '(("workflow" . "A | B"))) builtin-workflow)
  (check-equal? (note-workflow '()) builtin-workflow))

(test-case "editing a field changes that field's text only"
  (define l (parse-item-line "- [ ] Call Bob  due 2027-01-08\t@Jane {billable=2h}"))
  (check-equal? (item-line->string (set-item-field l 'due "2027-02-01"))
                "- [ ] Call Bob  due 2027-02-01\t@Jane {billable=2h}")
  (check-equal? (item-line->string (set-item-field l 'priority 'highest))
                "- [ ] Call Bob  due 2027-01-08\t@Jane !highest {billable=2h}")
  (check-equal? (item-line->string (remove-item-field l 'person)) "- [ ] Call Bob  due 2027-01-08 {billable=2h}")
  (check-equal? (item-line->string (set-item-box l 'done)) "- [x] Call Bob  due 2027-01-08\t@Jane {billable=2h}")
  (check-equal? (item-line->string (set-item-keyword (parse-item-line "## TODO x") "DONE")) "## DONE x")
  (check-equal? (item-line->string (set-item-keyword (parse-item-line "- [ ] x") "WAITING")) "- [ ] WAITING x"))

(test-case "a priority is one of five words, and a digit is prose (#915)"
  (for ([p (in-list priorities)])
    (define line (format "- [ ] Call Bob due 2027-01-08 !~a" p))
    (check-equal? (item-line-field-value (parse-item-line line) 'priority) p)
    (check-equal? (item-line->string (parse-item-line line)) line))
  (check-equal? (item-line-title-text (parse-item-line "- [ ] Call Bob !3")) "Call Bob !3")
  (check-false (item-line-field (parse-item-line "- [ ] Call Bob !High") 'priority)))

(test-case "a field word in mid-line is prose, and found for the hint (decision 6)"
  (check-equal? (mid-line-fields (parse-item-line "- [ ] Send draft due 2027-01-08 to landlord")) '((17 . "due")))
  (check-equal? (mid-line-fields (parse-item-line "- [ ] Ask @Jane about #tax")) '()))

(test-case "dates"
  (check-equal? (date-add-days "2026-12-31" 1) "2027-01-01")
  (check-equal? (date-add-days "2028-03-01" -1) "2028-02-29")
  (check-equal? (date-add-months "2027-01-31" 1) "2027-02-28")
  (check-equal? (date-add-months "2027-02-28" 1) "2027-03-31" "a month's last day stays its last day")
  (check-equal? (date-add-months "2027-01-30" 1) "2027-02-28")
  (check-equal? (date-add-months "2027-03-15" -3) "2026-12-15")
  (check-equal? (date-weekday "2026-12-21") 1 "a Monday")
  (check-false (parse-date "2027-02-29"))
  (check-equal? (parse-date "2028-02-29") '(2028 2 29)))

(test-case "repeats"
  (define (r unit #:n [n 1] #:from-done? [fd #f] #:until [u #f]) (repeat n unit fd u))
  (check-equal? (next-repeat-date (r 'week) "2026-12-01" "2026-12-21") "2026-12-22" "late: the next date after today, once")
  (check-equal? (next-repeat-date (r 'week) "2026-12-21" "2026-12-21") "2026-12-28")
  (check-equal? (next-repeat-date (r 'week #:n 2 #:from-done? #t) "2026-12-01" "2027-01-10") "2027-01-24")
  (check-equal? (next-repeat-date (r 'month) "2027-01-31" "2027-01-31") "2027-02-28")
  (check-equal? (next-repeat-date (r 'quarter) "2027-01-15" "2027-01-15") "2027-04-15")
  (check-equal? (next-repeat-date (r 'weekday) "2026-12-25" "2026-12-25") "2026-12-28" "Friday to Monday")
  (check-equal? (next-repeat-date (r 'monday) "2026-12-21" "2026-12-21") "2026-12-28")
  (check-false (next-repeat-date (r 'year #:until "2027-06-01") "2026-12-21" "2026-12-21")))

(test-case "durations"
  (define (est s) (item-line-field-value (parse-item-line (string-append "- [ ] x estimate " s)) 'estimate))
  (check-equal? (duration-minutes (est "1h30m")) 90)
  (check-equal? (duration-minutes (est "1d")) 480)
  (check-equal? (duration-minutes (est "1w")) 2400)
  (check-false (est "1h1h"))
  (check-false (est "0m"))
  (check-equal? (duration-days (item-line-field-value (parse-item-line "- [ ] x warn 1w") 'warn)) 7)
  (define (warn s) (item-line-field-value (parse-item-line (string-append "- [ ] x warn " s)) 'warn))
  (check-equal? (duration-minutes (warn "1h30m")) 90)
  (check-equal? (duration-days (warn "3h")) 0)
  (check-false (warn "1d2h") "days, or hours and minutes, but not both"))

;; ---- properties ----------------------------------------------------------------------------------------

;; Lines made of the grammar's own pieces, so the generator hits keywords, fields and braces often.
(define pieces
  '("- " "* " "1. " "> " "## " "# " "[ ] " "[x] " "[/] " "[-] " "TODO " "DONE " "WAITING " "due " "start " "on "
    "at " "every " "from " "done " "until " "warn " "estimate " "after " "2027-01-08" "2027-02-30" "14:00"
    "09:00-10:30" "2 " "weeks" "week" "monday" "1h30m" "3d" "@Jane" "@[[Jane Smith]]" "#tag" "#a/b" "!highest" "!low" "!3" "!urgent"
    "^id-1" "[[Note#H]]" "{a=b}" "{k=\"v w\"}" "{" "}" "=" "\"" " " "  " "\t" "x" "Call" "Bob" "." "#" "##" "\\"))
(define gen:line
  (gen:map (gen:list (gen:choice (gen:one-of pieces) (gen:map (gen:integer-in 32 126) (lambda (n) (string (integer->char n)))))
                     #:max-length 14)
           (lambda (ps) (apply string-append ps))))

(test-case "property: any line reads and writes back byte for byte"
  (check-property
   (make-config #:tests 2000)
   (property ([s gen:line])
     (check-equal? (item-line->string (parse-item-line s)) s)
     (check-equal? (item-line->string (parse-item-line s #:workflow (workflow '("WAITING") '() '("DONE") '()))) s))))

;; Valid fields, one of each single kind at most, then tags and people.
(define gen:date (gen:map (gen:tuple (gen:integer-in 1990 2090) (gen:integer-in 1 12) (gen:integer-in 1 28))
                          (lambda (t) (format "~a-~a-~a" (first t) (pad (second t)) (pad (third t))))))
(define (pad n) (if (< n 10) (format "0~a" n) (number->string n)))
(define gen:field
  (gen:choice
   (gen:map (gen:tuple (gen:one-of '(due start on done created)) gen:date) (lambda (t) (cons (first t) (second t))))
   (gen:map (gen:one-of priorities) (lambda (p) (cons 'priority p)))
   (gen:map (gen:tuple (gen:integer-in 0 23) (gen:integer-in 0 59)) (lambda (t) (cons 'at (format "~a:~a" (pad (first t)) (pad (second t))))))
   (gen:map (gen:tuple (gen:integer-in 1 12) (gen:one-of '(day week month quarter year)) gen:boolean)
            (lambda (t) (cons 'every (repeat (first t) (second t) (third t) #f))))
   (gen:map (gen:one-of '("Jane" "J.Roe" "Ann-Marie" "Jane Smith")) (lambda (p) (cons 'person p)))
   (gen:map (gen:one-of '("client" "a/b" "x_1")) (lambda (t) (cons 'tag t)))))

(test-case "property: fields written after a title read back as written"
  (check-property
   (make-config #:tests 500)
   (property ([fs (gen:list gen:field #:max-length 6)] [title (gen:one-of '("Call Bob" "x" "Pay the deposit due" "Draft #1"))])
     ;; keep the first of each single field, as the grammar does
     (define kept (let loop ([fs fs] [seen '()])
                    (cond [(null? fs) '()]
                          [(and (memq (caar fs) '(due start on done created priority at every)) (memq (caar fs) seen))
                           (loop (cdr fs) seen)]
                          [else (cons (car fs) (loop (cdr fs) (cons (caar fs) seen)))])))
     (define line (for/fold ([l (parse-item-line (string-append "- [ ] " title))]) ([f (in-list kept)])
                    (add-item-field l (car f) (cdr f))))
     (define back (parse-item-line (item-line->string line)))
     ;; a title that ends in a field word's prefix may join the run (`... due` + a date); compare fields
     (define (norm f) (cons (field-name f) (field->text (field-name f) (field-value f))))
     (check-equal? (take-right (map norm (item-line-fields back)) (length kept))
                   (for/list ([f (in-list kept)]) (cons (car f) (field->text (car f) (cdr f))))))))

(test-case "property: setting a field leaves every other byte of the line"
  (check-property
   (make-config #:tests 1000)
   (property ([s gen:line] [d gen:date])
     (define l (parse-item-line s))
     (when (item-line-field l 'due)
       (define l2 (set-item-field l 'due d))
       (define out (item-line->string l2))
       ;; the same line with only the due field's text replaced, piece by piece
       (check-equal? out
                     (string-append (item-line-prefix l) (or (item-line-keyword l) "") (item-line-keyword-gap l) (item-line-title l)
                                    (apply string-append
                                           (for/list ([f (in-list (item-line-fields l))])
                                             (string-append (field-lead f) (if (eq? (field-name f) 'due) (field->text 'due d) (field-raw f)))))
                                    (let ([b (item-line-braces l)]) (if b (string-append (braces-lead b) (braces-raw b)) ""))
                                    (item-line-trailing l)))
       (check-equal? (item-line-field-value (parse-item-line out) 'due) d)))))

(test-case "property: the parse reads no setting (the keyword parameters change nothing)"
  (define note "---\nworkflow: TODO WAITING | DOING | DONE | CANCELLED\n---\n## WAITING a due 2027-01-08\n- [ ] NEXT b by 2027-01-08\n## NEXT c\n")
  (define base (outline-items note))
  (check-property
   (make-config #:tests 50)
   (property ([kws (gen:list (gen:one-of '("TODO" "NEXT" "WAITING" "DONE" "LATER")) #:max-length 4)]
              [dks (gen:list (gen:one-of '("due" "by" "on")) #:max-length 2)])
     (check-equal? (parameterize ([heading-keywords kws] [date-keywords dks]) (outline-items note)) base))))

(test-case "property: date arithmetic agrees with itself"
  (check-property
   (make-config #:tests 500)
   (property ([d gen:date] [n (gen:integer-in -2000 2000)])
     (check-equal? (date-diff d (date-add-days d n)) n)
     (check-equal? (date-weekday (date-add-days d 7)) (date-weekday d)))))

(test-case "property: a repeat's next date is after today and, from its date, on the cadence"
  (check-property
   (make-config #:tests 500)
   (property ([base gen:date] [late (gen:integer-in -30 400)] [unit (gen:one-of '(day week weekday monday))] [n (gen:integer-in 1 4)])
     (define r (repeat (if (memq unit '(day week)) n 1) unit #f #f))
     (define today (date-add-days base late))
     (define next (next-repeat-date r base today))
     (check-true (string>? next today))
     (case unit
       [(week) (check-equal? (modulo (date-diff base next) (* 7 n)) 0)]
       [(day) (check-equal? (modulo (date-diff base next) n) 0)]
       [(weekday) (check-true (<= 1 (date-weekday next) 5))]
       [(monday) (check-equal? (date-weekday next) 1)]))))

;; ---- state changes ---------------------------------------------------------------------------------------

(define (moved s kind [today "2027-01-10"] #:workflow [wf builtin-workflow])
  (define-values (l r?) (transition-item-line (parse-item-line s #:workflow wf) wf kind today))
  (list (item-line->string l) r?))

(test-case "completing, cancelling, starting and reopening change one line"
  (check-equal? (moved "- [ ] Call Bob due 2027-01-08" 'done) '("- [x] Call Bob due 2027-01-08 done 2027-01-10" #f))
  (check-equal? (moved "- [ ] Call Bob {billable=2h}" 'cancelled) '("- [-] Call Bob done 2027-01-10 {billable=2h}" #f))
  (check-equal? (moved "- [x] Call Bob done 2027-01-09" 'open) '("- [ ] Call Bob" #f))
  (check-equal? (moved "- [ ] Call Bob" 'in-progress) '("- [/] Call Bob" #f))
  (check-equal? (moved "## TODO Draft due 2027-01-08" 'done) '("## DONE Draft due 2027-01-08 done 2027-01-10" #f))
  (check-equal? (moved "## TODO Draft" 'in-progress) '("## DOING Draft" #f))
  (define wf (parse-workflow "TODO WAITING | | DONE FILED | DROPPED"))
  (check-equal? (moved "- [ ] WAITING Call Bob" 'done #:workflow wf) '("- [x] DONE Call Bob done 2027-01-10" #f)
                "the first keyword of the new kind")
  (check-equal? (moved "- [ ] WAITING Call Bob" 'in-progress #:workflow wf) '("- [/] Call Bob" #f)
                "a kind with no keyword in this workflow: the keyword goes, the box says it")
  (check-equal? (moved "- [ ] TODO Call Bob" 'open #:workflow wf) '("- [ ] TODO Call Bob" #f)))

(test-case "completing a repeating task advances its dates on the same line (decision 4)"
  (check-equal? (moved "- [ ] Rent every month due 2027-01-01" 'done) '("- [ ] Rent every month due 2027-02-01" #t)
                "late: the next date on the cadence after today")
  (check-equal? (moved "- [ ] Plants every 2 weeks from done due 2027-01-01" 'done)
                '("- [ ] Plants every 2 weeks from done due 2027-01-24" #t))
  (check-equal? (moved "- [/] Report every week start 2027-01-04 due 2027-01-08" 'done)
                '("- [ ] Report every week start 2027-01-11 due 2027-01-15" #t) "start and due keep their gap")
  (check-equal? (moved "## DOING Review every week due 2027-01-08" 'done) '("## TODO Review every week due 2027-01-15" #t))
  (check-equal? (moved "- [ ] Stretch every day" 'done) '("- [ ] Stretch every day due 2027-01-11" #t)
                "no date: due becomes the next one")
  (check-equal? (moved "- [ ] Last every year until 2027-06-01 due 2027-01-08" 'done)
                '("- [x] Last every year until 2027-06-01 due 2027-01-08 done 2027-01-10" #f) "past until: done for good")
  (check-equal? (moved "- [ ] Rent every month due 2027-01-01" 'cancelled)
                '("- [-] Rent every month due 2027-01-01 done 2027-01-10" #f) "cancelling ends a repeat"))

(test-case "change-task-state reads the workflow that applies on that line"
  (define note "---\nworkflow: TODO WAITING | DOING | DONE | CANCELLED\n---\n## WAITING Reply ^r1\n- plain\n")
  (define c (change-task-state note 4 'done "2027-01-10"))
  (check-equal? (list (task-change-old c) (task-change-new c) (task-change-keyword c) (task-change-title c) (task-change-id c))
                '("## WAITING Reply ^r1" "## DONE Reply ^r1 done 2027-01-10" "DONE" "Reply" "r1"))
  (check-false (change-task-state note 5 'done "2027-01-10") "not a task")
  (check-false (change-task-state note 2 'done "2027-01-10") "inside front matter"))
