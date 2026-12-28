#lang racket/base
;; Asking for the blanks of a text that is used again (rackmac #1018): one field for each, with what the text says then under them. {{date}} and {{day}} fill themselves.
;; Fill In Blanks does the same with the document that is open, such as a contract that was made from one with blanks in it.
(require racket/contract/base racket/list racket/string
         (only-in "../rally/rally/main.rkt" button call-soon column computed row scroll-area signal signal-peek signal-ref signal-set! text text-field)
         (only-in "../rally/rally/editor.rkt" rope->string sel-range-from sel-range-to selection-main)
         "../rackmac-kernel/main.rkt" (only-in "../rackmac-kernel/part/text.rkt" document-text [document? text?])
         "../rackmac-notes/blanks.rkt" (only-in "commands.rkt" read-only-document?) "date-words.rkt" (only-in "day-note.rkt" usual-blanks) "menus.rkt" "picker.rkt" "workspace.rkt")
(provide
 fill-in-blanks
 (contract-out
  ;; action: what the button says. finish: is given what fill-blanks takes for a value, or #f when nothing is to be done. Nothing is asked when all of them fill themselves.
  [ask-blanks! (-> string? string? string? (-> (or/c #f (-> string? (or/c #f string?))) any) any)]))

(define (ask-blanks! title words action finish)
  (define usual (usual-blanks (today)))
  (define names (filter (lambda (name) (not (usual (blank-key name)))) (blank-names words)))
  (cond [(null? names) (finish usual)]
        [else
         (define give! (show-over! title (lambda () (form words names usual action (lambda (answer) (give! answer)))) finish))
         (void)]))

(define longest-shown 1200)        ; characters of what the text says

(define (form words names usual action give!)
  (define typed (signal (hash)))   ; key -> what was typed
  ;; one that is empty is left, so that it can be seen and filled in later
  (define ((filling values) key) (or (usual key) (let ([v (hash-ref values key "")]) (and (not (string=? (string-trim v) "")) v))))
  (define (accept! . _) (give! (filling (signal-peek typed))))
  (define result
    (computed (lambda ()
                (define its (fill-blanks words (filling (signal-ref typed))))
                (if (> (string-length its) longest-shown) (string-append (substring its 0 longest-shown) "\u2026") its))))
  (column #:grow 1 #:gap 8 #:align 'stretch
          (scroll-area #:grow 1
                       (apply column #:gap 6 #:align 'stretch
                              (append
                               (append* (for/list ([name (in-list names)])
                                          (list (text name)
                                                (text-field "" #:name name #:on-edit (lambda (s) (signal-set! typed (hash-set (signal-peek typed) (blank-key name) s))) #:on-enter accept!))))
                               (list (text result #:wrap? #t #:foreground 'text-2)))))
          (text "A blank that is left empty stays in the text." #:font 'caption #:foreground 'text-2)
          (row #:gap 8 (column #:grow 1) (button "Cancel" #:action (lambda () (give! #f))) (button action #:style-class 'accent #:action accept!))))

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
