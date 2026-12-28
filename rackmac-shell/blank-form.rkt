#lang racket/base
;; Questions in a form: one field for each, by what kind of answer it takes. The blanks of a text that is used again are asked for so (rackmac #1018), with what the text says then
;; under them, where {{date}} and {{day}} fill themselves; and what a new note of a type begins with, and the properties of a note (rackmac #692).
;; Fill In Blanks does the same with the document that is open, such as a contract that was made from one with blanks in it.
(require racket/contract/base racket/list racket/string
         (only-in "../rally/rally/main.rkt" button call-soon choice column computed row scroll-area signal signal-peek signal-ref signal-set! text text-field)
         (only-in "../rally/rally/editor.rkt" rope->string sel-range-from sel-range-to selection-main)
         "../rackmac-kernel/main.rkt" (only-in "../rackmac-kernel/part/text.rkt" document-text [document? text?])
         "../rackmac-notes/blanks.rkt" (only-in "commands.rkt" read-only-document?) "count-days.rkt" "date-words.rkt" (only-in "day-note.rkt" usual-blanks) (only-in "days.rkt" no-day? not-a-day)
         "menus.rkt" "picker.rkt" "workspace.rkt")
(provide
 fill-in-blanks
 (contract-out
  ;; kind: what answers it. 'day is typed in words, and its answer is as 2027-01-08; a list is of the choices. initial: the answer that is there at first, "" for none.
  [struct asked ([name string?] [kind (or/c 'text 'day 'number 'yes-or-no (non-empty-listof string?))] [initial string?])]
  ;; action: what the button says. finish: is given the answers, by blank-key of the names, "" for what was left empty, or #f when nothing is to be done.
  ;; hint: a line above the button. shown: gives more text for under the fields, from the answers so far. problem: why these answers will not do, in words, or #f.
  [ask-questions! (->* (string? (listof asked?) string? (-> (or/c #f (hash/c string? string?)) any))
                       (#:hint (or/c #f string?) #:shown (or/c #f (-> (hash/c string? string?) string?)) #:problem (-> (hash/c string? string?) (or/c #f string?))) void?)]
  ;; words: the text with the blanks. finish: is given what fill-blanks takes for a value, or #f when nothing is to be done. Nothing is asked when all of them fill themselves.
  [ask-blanks! (-> string? string? string? (-> (or/c #f (-> string? (or/c #f string?))) any) any)]))

(struct asked (name kind initial) #:transparent)

(define longest-shown 1200)        ; characters of what the text says
(define (ask-blanks! title words action finish)
  (define usual (usual-blanks (today)))
  (define names (filter (lambda (name) (not (usual (blank-key name)))) (blank-names words)))
  ;; one that is empty is left, so that it can be seen and filled in later
  (define ((filling answers) key) (or (usual key) (let ([v (hash-ref answers key "")]) (and (not (string=? (string-trim v) "")) v))))
  (define (shown answers)
    (define its (fill-blanks words (filling answers)))
    (if (> (string-length its) longest-shown) (string-append (substring its 0 longest-shown) "\u2026") its))
  (if (null? names)
      (finish usual)
      (ask-questions! title (for/list ([name (in-list names)]) (asked name 'text "")) action (lambda (answers) (finish (and answers (filling answers))))
                      #:hint "A blank that is left empty stays in the text." #:shown shown)))

(define (ask-questions! title questions action finish #:hint [hint #f] #:shown [shown #f] #:problem [problem (lambda (_) #f)])
  (define give! (show-over! title (lambda () (form questions action hint shown problem (lambda (answer) (give! answer)))) finish))
  (void))

(define (form questions action hint shown problem give!)
  (define typed (signal (for/hash ([q (in-list questions)]) (values (blank-key (asked-name q)) (asked-initial q)))))
  (define wrong (signal #f))
  (define (type! q s) (signal-set! typed (hash-set (signal-peek typed) (blank-key (asked-name q)) s)) (signal-set! wrong #f))
  (define (accept! . _)
    (define its (signal-peek typed))
    (define-values (answers bad)
      (for/fold ([answers its] [bad #f]) ([q (in-list questions)])
        (define said (hash-ref its (blank-key (asked-name q))))
        ;; what was there before and was left alone is no mistake of now
        (define-values (answer why) (if (string=? said (asked-initial q)) (values said #f) (read-answer (asked-kind q) said)))
        (values (hash-set answers (blank-key (asked-name q)) answer) (or bad (and why (format "~a: ~a" (asked-name q) why))))))
    (define why (or bad (problem answers)))
    (if why (signal-set! wrong why) (give! answers)))
  (define (field q)
    (define-values (name kind initial) (values (asked-name q) (asked-kind q) (asked-initial q)))
    (define (typing) (text-field initial #:name name #:on-edit (lambda (s) (type! q s)) #:on-enter accept!))
    (case kind
      [(text number) (typing)]
      [(day) (column #:gap 2 #:align 'stretch (typing)
                     (text (computed (lambda () (day-said (hash-ref (signal-ref typed) (blank-key name))))) #:font 'caption #:foreground 'text-2 #:wrap? #t))]
      [else
       (define its (if (eq? kind 'yes-or-no) '("yes" "no") kind))
       ;; what the note has stays one that can be kept, also when it is none of them
       (define all (if (member initial its) its (cons initial its)))
       (choice (map (lambda (s) (if (string=? s "") "None" s)) all) #:name name #:selection (index-of all initial) #:on-change (lambda (i) (type! q (list-ref all i))))]))
  (column #:grow 1 #:gap 8 #:align 'stretch
          (scroll-area #:grow 1
                       (apply column #:gap 6 #:align 'stretch
                              (append
                               (append* (for/list ([q (in-list questions)]) (list (text (asked-name q)) (field q))))
                               (if shown (list (text (computed (lambda () (shown (signal-ref typed)))) #:wrap? #t #:foreground 'text-2)) '()))))
          (text (computed (lambda () (or (signal-ref wrong) ""))) #:wrap? #t #:live 'polite #:visible? (computed (lambda () (and (signal-ref wrong) #t))))
          (and hint (text hint #:font 'caption #:foreground 'text-2 #:wrap? #t))
          (row #:gap 8 (column #:grow 1) (button "Cancel" #:action (lambda () (give! #f))) (button action #:style-class 'accent #:action accept!))))

;; The answer that the words mean, and why they are none, or #f.
(define (read-answer kind words)
  (define said (string-trim words))
  (case kind
    [(day) (cond [(no-day? said) (values "" #f)] [(day-from-words said (today)) => (lambda (d) (values d #f))] [else (values "" (not-a-day said))])]
    [(number) (if (or (string=? said "") (regexp-match? #px"^[-+]?[0-9]+(?:[.][0-9]+)?$" said)) (values said #f) (values "" (format "\u201C~a\u201D is not a number. Write one such as 1200 or 12.5." said)))]
    [else (values said #f)]))
(define (day-said words)
  (cond [(no-day? words) "Such as today, Friday, in 2 weeks, Dec 21 or 2027-01-08."] [(day-from-words words (today)) => whole-day] [else (not-a-day words)]))

(define-command (fill-in-blanks)
  #:title "Fill In &Blanks\u2026" #:repeatable? #f
  #:help "Asks what goes in the blanks of this document, such as {{client}}, and fills each in everywhere. {{date}} becomes today. With words selected, only the blanks in them."
  #:applies (lambda (ctx) (and (context-view ctx) (text? (context-value ctx)) (not (read-only-document? (context-record ctx)))))
  (let* ([view (context-view ctx)] [version (document-record-version (context-record ctx))]
         [selection (view-state-selection (view-of (context-workspace ctx) view))] [main (and selection (selection-main selection))]
         [all (rope->string (document-text (context-value ctx)))]
         [chosen? (and main (< (sel-range-from main) (sel-range-to main)))])
    (define-values (from to) (if chosen? (values (sel-range-from main) (sel-range-to main)) (values 0 (string-length all))))
    ;; of the whole, so that code is known as such
    (define places (filter (lambda (p) (<= from (first p) (second p) to)) (blank-places all)))
    (when (null? places) (raise-user-error (format "There is no blank ~a. One is written as {{client}}." (if chosen? "in what is selected" "in this document"))))
    ;; each blank with its line, which says what it is for
    (define shown (string-join (remove-duplicates (for/list ([p (in-list places)]) (line-round all (first p) (second p)))) "\n"))
    (call-soon
     (lambda ()
       (ask-blanks! "Fill In Blanks" shown "Fill In"
                    (lambda (value-of)
                      (define edits (if value-of (for*/list ([p (in-list places)] [value (in-value (value-of (third p)))] #:when value) (list (first p) (second p) value)) '()))
                      (when (and (pair? edits) (view-record (signal-peek workspace-signal) view)) (void (run-from-window! view 'replace-text edits version)))))))))

(define (line-round all from to)
  (define start (let next ([i from]) (if (or (zero? i) (char=? (string-ref all (sub1 i)) #\newline)) i (next (sub1 i)))))
  (define end (let next ([i to]) (if (or (= i (string-length all)) (char=? (string-ref all i) #\newline)) i (next (add1 i)))))
  (string-trim (substring all start end)))

(void (register! 'menu-item 'fill-in-blanks (menu-item 'fill-in-blanks 'edit 33 20)))
