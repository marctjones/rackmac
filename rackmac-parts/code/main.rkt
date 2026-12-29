#lang rackmac/part
;; Programs and data files (rackmac #904, #1056): text in a font whose characters are all as wide, with line numbers, whose long lines
;; are not wrapped, and with colours by the language that the file's name, or a first line such as #!/bin/sh, says. A copy of this part
;; carries the kind. rackmac/code only reads a string.
(require racket/list rackmac/code rackmac/editor rackmac/shell rackmac/text)
(provide start)

(define here (in-kind 'code))

(define (start _grants)
  ;; A web page has the ending of one of the languages, and shows as a page: its text is of this kind when that is asked for.
  (define files (append-map language-files (remq 'html code-languages)))
  (register! 'kind-words 'code (kind-words "code" "Code" #f 30))
  (register! 'document-kind 'code
             (make-text-kind 'code #:parent 'text #:files files
                             #:examples '("" "def f(x):  # note\n    return 'é'\n")
                             #:doc "A program, or data that programs read: text with line numbers, and with colours by its language."))
  ;; A script often has no ending, and says in its first line what runs it.
  (register! 'kind-by-words 'code (list "*" #rx#"^#![^\r\n]*(?:python|racket|node|sh)[0-9.]*(?:[ \t][^\r\n]*)?[\r\n]"))
  (for ([setting (in-list '((editor.fixed-width . #t) (editor.wrap . #f) (editor.line-numbers . #t)))])
    (register! 'setting-value (car setting) (cdr setting) #:scope here))
  (register! 'derived 'code-colours (derived colours 60 #:of 'record) #:scope here #:doc "The colours of a program's text.")
  (register! 'text-decorations 'code
             (lambda (record) (let ([made (colours-of record)]) (if made (list made) '())))
             #:scope here)
  (register! 'selection-decorations 'code-line current-line #:scope here)
  (register! 'selection-decorations 'code brackets #:scope here)
  (for ([key (in-list (list (cons 'enter new-line) (cons 'tab tab-in) (cons '(shift tab) tab-out)))])
    (register! 'typing-key (car key) (cdr key) #:scope here)))

(define (language-by-first-line rope)
  (define line (rope-ref-string rope 0 (min 200 (rope-length rope))))
  (define said (regexp-match #px"^#![^\r\n]*?(python|racket|node|sh)[0-9.]*(?:[ \t][^\r\n]*)?(?:[\r\n]|$)" line))
  (and said (case (cadr said) [("python") 'python] [("racket") 'racket] [("node") 'javascript] [else 'shell])))

(define (language-of record)
  (or (let ([name (document-name record)]) (and name (language-of-name name)))
      (language-by-first-line (document-text (document-record-value record)))))

;; The theme's colours, so that each is seen on a light and on a dark ground. None makes a letter wider or higher: then a text need not be measured again
;; when it gets them.
(define grey (text-style #:color 'text-2))
(define styles (hasheq 'comment grey 'string 'string 'constant 'string 'keyword 'keyword 'name 'keyword))

(define (colours-in language text)
  (if language
      (for/list ([s (in-list (code-spans language text))]) (style-range (car s) (cadr s) (hash-ref styles (caddr s))))
      '()))
(define (colours record)
  (define now (colours-in (language-of record) (rope->string (document-text (document-record-value record)))))
  (define before (colours-of record))
  (if before (changed-to before now) (decoration-set now)))
;; The set before, which has moved with the text, with only what is another now taken out and put in: a text's layout passes over what two sets have in common,
;; and reads all of one that was made anew (rally-text's rangeset-differences).
(define (changed-to before now)
  (define-values (gone come)
    (let*-values ([(gone come) (without-same-start (decoration-set->list before) now)]
                  [(gone come) (without-same-start (reverse gone) (reverse come))])
      (values gone (reverse come))))
  (define left
    (if (null? gone) before (decoration-set-remove-starting before (decoration-from (car (reverse gone))) (add1 (decoration-from (car gone))))))
  (if (null? come) left (apply decoration-set-add left come)))
(define (without-same-start a b)
  (if (and (pair? a) (pair? b) (equal? (car a) (car b))) (without-same-start (cdr a) (cdr b)) (values a b)))
(define (colours-of record) (let ([made (hash-ref (document-record-derived record) 'code-colours #f)]) (and (decoration-set? made) made)))

;; ---- the line of the caret --------------------------------------------------------------------------

;; As a style, which fills the row and moves nothing; a line's own #:background is a paragraph's box, with room around its letters.
(define (line-from rope at) (rope-line->offset rope (rope-offset->line rope at)))
(define here-style (text-style #:background 'line-highlight))
(define (current-line record selection)
  (define range (and selection (selection-main selection)))
  (define rope (document-text (document-record-value record)))
  (if (and range (sel-range-empty? range))
      (list (decoration-set (list (line-decoration (line-from rope (min (sel-range-head range) (rope-length rope))) #:style here-style))))
      '()))

;; ---- Return and Tab ---------------------------------------------------------------------------------

(define (step-in rope language)
  (indent-step (for/list ([line (in-range 1 (add1 (min 400 (rope-line-count rope))))]) (rope-line-string rope line)) language))
;; words: given what its line has before a place, gives what goes there, in place of what is selected, at every caret.
(define (put-in c words)
  (define d (view-context-document c))
  (define rope (editor-state-text d))
  (define ranges (selection-ranges (text-view-state-selection (view-context-state c))))
  (define edits (for/list ([r (in-list ranges)]) (list (sel-range-from r) (sel-range-to r) (words (rope-ref-string rope (line-from rope (sel-range-from r)) (sel-range-from r))))))
  (define changes (transaction-changes (make-transaction d #:changes edits)))
  (make-transaction d #:changes changes
                    #:selection (make-selection (for/list ([r (in-list ranges)]) (let ([at (changes-map-pos changes (sel-range-to r) #:side 'after)]) (sel-range at at))))))
(define (rope-of c) (editor-state-text (view-context-document c)))
(define (new-line record c)
  (define language (language-of record))
  (define step (step-in (rope-of c) language))
  (put-in c (lambda (before) (string-append "\n" (indent-after before language step)))))
;; Over several lines Tab moves them in; else it goes to the next stop.
(define (tab-in record c)
  (define rope (rope-of c))
  (define step (step-in rope (language-of record)))
  (if (for/or ([r (in-list (selection-ranges (text-view-state-selection (view-context-state c))))]) (< (rope-offset->line rope (sel-range-from r)) (rope-offset->line rope (sel-range-to r))))
      (each-line c (lambda (from line) (and (not (string=? line "")) (list from from step))))
      (put-in c (lambda (before) (to-next-stop before step)))))
(define (tab-out record c)
  (define step (step-in (rope-of c) (language-of record)))
  (each-line c (lambda (from line) (let ([n (one-less line step)]) (and (positive? n) (list from (+ from n) ""))))))
;; edit: given where a line starts and what it says, gives its edit or #f. Of a selection that ends at the start of a line, that line is not one.
(define (each-line c edit)
  (define d (view-context-document c))
  (define rope (editor-state-text d))
  (define selection (text-view-state-selection (view-context-state c)))
  (define lines
    (remove-duplicates
     (append* (for/list ([r (in-list (selection-ranges selection))])
                (define-values (a b) (values (rope-offset->line rope (sel-range-from r)) (rope-offset->line rope (sel-range-to r))))
                (define last-one (if (and (< a b) (= (rope-line->offset rope b) (sel-range-to r))) (sub1 b) b))
                (for/list ([line (in-range a (add1 last-one))]) line)))))
  (define edits (filter values (for/list ([line (in-list lines)]) (let ([from (rope-line->offset rope line)]) (edit from (rope-line-string rope line))))))
  (define changes (transaction-changes (make-transaction d #:changes edits)))
  (make-transaction d #:changes changes #:selection (selection-map selection changes)))

;; ---- the bracket at the caret -----------------------------------------------------------------------

;; With its partner, both are marked; one whose partner is of another sort is red with a wave under it, as a wave alone is hard to see under so narrow a letter. It is looked for in the text around the caret only, since it is
;; asked at every move.
(define far 20000)
(define (brackets record selection)
  (define range (and selection (selection-main selection)))
  (define rope (document-text (document-record-value record)))
  (cond
    [(and range (sel-range-empty? range))
     (define caret (min (sel-range-head range) (rope-length rope)))
     (define from (max 0 (- caret far)))
     (define s (rope-ref-string rope from (min (rope-length rope) (+ caret far))))
     (define (bracket-at i) (and (<= 0 i (sub1 (string-length s))) (bracket? (string-ref s i)) i))
     ;; the one before the caret, which was just typed, or else the one after it
     (define at (or (bracket-at (- caret from 1)) (bracket-at (- caret from))))
     (define made (colours-of record))
     (define (outside? i)
       (define place (+ from i))
       (not (and made (for/or ([d (in-list (decorations-in made place (add1 place)))]) (memq (styled-style (decoration-spec d)) (list grey 'string))))))
     (define partner (and at (outside? at) (partner-of s at outside?)))
     (define (marked i style) (style-range (+ from i) (+ from i 1) style #:priority 1))
     (cond [(not partner) '()]
           [(eq? partner 'wrong) (list (decoration-set (list (marked at (text-style #:color 'error #:underline 'wavy #:underline-color 'error)))))]
           [else (list (decoration-set (list (marked at 'match) (marked partner 'match))))])]
    [else '()]))
