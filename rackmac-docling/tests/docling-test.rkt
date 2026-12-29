#lang racket/base
;; Docling documents: read, changed and written. The samples are Docling's own, under its MIT license (tests/data/docling). More of them are used when
;; DOCLING_SAMPLES names a folder.
(require rackunit racket/file racket/list racket/runtime-path racket/string "../json.rkt" "../main.rkt" "../properties.rkt" "editor.rkt" "sound.rkt")
(define-runtime-path samples "../../tests/data/docling")
(define files
  (for*/list ([folder (in-list (cons samples (let ([more (getenv "DOCLING_SAMPLES")]) (if more (list more) '()))))]
              [p (in-directory folder)] #:when (regexp-match? #rx"[.]json$" (path->string p)) [b (in-value (file->bytes p))] #:when (regexp-match? docling-mark b))
    (cons (path->string p) b)))
(define-syntax-rule (test name body ...) (test-case name body ... (void)))
(define (sample name) (file->bytes (build-path samples name)))

(define (saved bytes text) (let-values ([(s settings) (as-text text)]) (docling-with-text bytes s settings)))
;; Saves, and holds the result against what the editor shows.
(define (check-saved bytes text [what ""])
  (define new (saved bytes text))
  (check-equal? (car (docling->text new)) (list->string (map car text)) what)
  (check-looks text (open-text new) (regexp-match? #px#"\"version\"\\s*:\\s*\"1[.]([0-9]|10)[.]" bytes) what)
  (define before (faults bytes))
  (check-equal? (remove* before (faults new)) (if (null? before) '() (remove* before (faults new))) what)
  new)
;; What is said of the letters and the paragraphs is as it was, too. In an older file a look that does not begin or end at a space is moved to one.
(define (check-looks a b older? what)
  (define (look p)
    (define said (cdr p))
    (define (its keys) (for/list ([k (in-list keys)]) (hash-ref said k #f)))
    (cond
      [(hash-ref said 'word-break #f) #f]        ; the last break of a paragraph speaks for it
      [(char=? (car p) #\newline)
        (list (let ([item (hash-ref said 'docling-item #f)]) (if (equal? item '("inline" #f)) '("text" #f) item)) (let ([l (hash-ref said 'docling-list #f)]) (and l (first (second l)))) (hash-ref said 'ends #f))]
      [else (its (if older? '(word-object) '(bold italic underline strike word-position link word-font word-object)))]))
  (define (line-of text at) (cons (list->string (map car (take (drop text (line-start text at)) (- at (line-start text at))))) (cdr (list-ref text at))))
  (define different (for/first ([x (in-list a)] [y (in-list b)] [i (in-naturals)] #:unless (equal? (look x) (look y))) (list i (look x) (look y) (line-of a i) (line-of b i))))
  (check-false different what))
(define (root-of bytes) (jdoc-value (bytes->jdoc bytes)))
(define (lines bytes) (string-split (car (docling->text bytes)) "\n" #:trim? #f))

;; ---- a document made here

(define (doc #:version [version "1.13.0"] #:body body #:groups [groups '()] #:texts [texts '()] #:tables [tables '()] #:pictures [pictures '()])
  (define (js v) (cond [(hash? v) (jobj (for/list ([k (in-list (sort (hash-keys v) string<?))]) (cons k (js (hash-ref v k)))))] [(list? v) (map js v)] [else v]))
  (define (refs l) (for/list ([r (in-list l)]) (hash "$ref" r)))
  (define all (hash "groups" groups "texts" texts "tables" tables "pictures" pictures))
  (define own (for*/hash ([(key l) (in-hash all)] [(o i) (in-indexed l)] [c (in-list (hash-ref o "children" '()))]) (values c (format "#/~a/~a" key i))))
  (define (item key o i)
    (define r (format "#/~a/~a" key i))
    (hash-set* o "self_ref" r "parent" (hash "$ref" (hash-ref own r "#/body")) "children" (refs (hash-ref o "children" '())) "content_layer" (hash-ref o "content_layer" "body")))
  (jdoc->bytes (jdoc (js (for/fold ([h (hash "schema_name" "DoclingDocument" "version" version "name" "x" "body" (hash "self_ref" "#/body" "children" (refs body) "content_layer" "body" "name" "_root_" "label" "unspecified") "pages" (hash))])
                                   ([(key l) (in-hash all)]) (hash-set h key (for/list ([(o i) (in-indexed l)]) (item key o i)))))
                     2 #"," #": " #t #"")))
(define (text words #:label [label "text"] . more) (apply hash-set* (hash "label" label "text" words "orig" words "prov" (list (hash "page_no" 1 "charspan" (list 0 (string-length words))))) more))
(define (T i) (format "#/texts/~a" i))
(define (G i) (format "#/groups/~a" i))
(define (field bytes . path) (for/fold ([v (root-of bytes)]) ([k (in-list path)]) (if (string? k) (jref v k) (list-ref v k))))
(define flat (doc #:body (list (T 0) (T 1) (T 2)) #:texts (list (text "Title here" #:label "section_header" "level" 1) (text "First words.") (text "Last words."))))

;; ---- JSON

(test "what is read is written back as it was"
  (for ([f (in-list files)] #:unless (regexp-match? #rx"polymers" (car f)))          ; that one was indented by hand
    (check-true (equal? (jdoc->bytes (bytes->jdoc (cdr f))) (cdr f)) (car f)))
  (for ([s (in-list (list #"{}" #"[]" #"[1, 2.50, -0.0, 1e-05, NaN]" #"{\"a\":[1,2],\"b\":null}\n" #"{\n  \"\\u00e9\": \"\\/ \\ud83d\\ude00 \\ud83d\"\n}" #"[\n    true,\n    false\n]"))])
    (check-equal? (jdoc->bytes (bytes->jdoc s)) s))
  (check-equal? (jstring (jref (root-of #"{\"a\": \"\\ud83d\\ude00\\n\\/\\\\n\"}") "a")) "\U1F600\n/\\n"))
(test "what is not JSON is refused, and says where"
  (for ([s (in-list (list #"" #"{" #"[1,]" #"{\"a\" 1}" #"[01]" #"[1] 2" #"\"abc" #"\"abc\\" #"tru" (make-bytes 100000 91) #"[\"\377\"]"))])
    (check-exn exn:fail:user? (lambda () (bytes->jdoc s)) (format "~s" (subbytes s 0 (min 20 (bytes-length s)))))))

;; ---- reading

(test "headings, lists, formatting and tables"
  (check-equal? (lines flat) '("Title here" "First words." "Last words." ""))
  (define t (open-text flat))
  (check-equal? (hash-ref (cdr (list-ref t 0)) 'heading) 2)
  (define formatted (open-text (sample "unit_test_formatting.docx.json")))
  (check-true (hash-ref (cdr (list-ref formatted (place formatted "bold"))) 'bold))
  (define cells (open-text (sample "2305.03393v1-pg9.json")))
  (check-equal? (hash-ref (cdr (list-ref cells (line-end cells (place cells "mAP (0.75)")))) 'ends) 'cell))
(test "a file that names items there are not, or itself, is read"
  (check-equal? (lines (doc #:body (list (T 0) (T 9) (G 0) "#/body") #:texts (list (text "One")) #:groups (list (hash "label" "list" "name" "list" "children" (list (G 0) (T 0)))))) '("One" "")))
(test "a document of a later version is shown and not changed"
  (define b (doc #:version "1.14.0" #:body (list (T 0)) #:texts (list (text "One"))))
  (check-false (docling-changeable? b))
  (check-equal? (lines b) '("One" ""))
  (check-false (for/or ([p (in-list (open-text b))]) (hash-ref (cdr p) 'word-paragraph #f)))
  (check-exn exn:fail:user? (lambda () (saved b (type (open-text b) 1 "x")))))

;; ---- writing

(test "a document that is not changed keeps its bytes"
  (for ([f (in-list files)]) (check-true (equal? (saved (cdr f) (open-text (cdr f))) (cdr f)) (car f))))
(test "typing changes the words of one item and nothing else"
  (define t (open-text flat))
  (define new (check-saved flat (type t (place t "words.") "good ")))
  (check-equal? (field new "texts" 1 "text") "First good words.")
  ;; "orig" is the text as Docling found it, and "charspan" counts its letters
  (check-equal? (field new "texts" 1 "orig") (field flat "texts" 1 "orig"))
  (check-equal? (field new "texts" 1 "prov") (field flat "texts" 1 "prov"))
  (check-equal? (length (filter values (for/list ([a (in-list (regexp-split #rx#"\n" flat))] [b (in-list (regexp-split #rx#"\n" new))]) (not (equal? a b))))) 1))
(test "a heading that has paragraphs in it can be emptied, and typed in again"
  (define b (doc #:body (list (T 0)) #:texts (list (text "Head" #:label "section_header" "level" 1 "children" (list (T 1))) (text "Below."))))
  (define t (open-text b))
  (define empty (check-saved b (erase t 0 4)))
  (check-equal? (car (docling->text empty)) "\nBelow.\n")
  (define again (check-saved empty (type (open-text empty) 0 "New")))
  (check-equal? (car (docling->text again)) "New\nBelow.\n"))
(test "Enter at the end, in the middle and at the start"
  (define t (open-text flat))
  (define at-end (check-saved flat (type t (line-end t 0) "\nNew")))
  (check-equal? (field at-end "texts" 0 "text") "Title here")
  (check-equal? (lines at-end) '("Title here" "New" "First words." "Last words." ""))
  (define middle (check-saved flat (type t (place t " words.") "\n")))
  (check-equal? (map (lambda (i) (field middle "texts" i "text")) '(1 2 3)) '("First" "Last words." " words."))
  (check-equal? (field middle "texts" 3 "prov" 0 "page_no") (field middle "texts" 1 "prov" 0 "page_no"))
  (check-saved flat (type t 0 "Before\n")))
(test "a paragraph that is gone takes its item with it, and what is behind has another name"
  (define t (open-text flat))
  (define new (check-saved flat (erase t (place t "First") (place t "Last"))))
  (check-equal? (length (field new "texts")) 2)
  (check-equal? (field new "texts" 1 "self_ref") "#/texts/1")
  (check-equal? (field new "texts" 1 "text") "Last words.")
  (check-saved flat (erase t (sub1 (place t "Last")) (place t "Last"))))
(test "a bold word makes a group of runs, and a whole bold paragraph does not"
  (define t (open-text flat))
  (define new (check-saved flat (mark-up t (place t "words.") (+ 5 (place t "words.")) 'bold #t)))
  (check-equal? (field new "groups" 0 "label") "inline")
  (check-equal? (field new "texts" 1 "text") "")
  (check-equal? (for/list ([x (in-list (drop (field new "texts") 3))]) (jref x "text")) '("First " "words" "."))
  (define all (check-saved flat (mark-up t (place t "First") (line-end t (place t "First")) 'italic #t)))
  (check-equal? (field all "groups") '())
  (check-true (field all "texts" 1 "formatting" "italic"))
  ;; and back
  (define back (let ([t (open-text new)]) (check-saved new (mark-up t 0 (length t) 'bold #f))))
  (check-false (regexp-match? #rx#"\"bold\": true" back)))
(test "in an older file the spaces between runs are not in the file"
  (define old (doc #:version "1.8.0" #:body (list (G 0)) #:groups (list (hash "label" "inline" "name" "group" "children" (list (T 0) (T 1))))
                   #:texts (list (text "One two") (text "three" "formatting" (hash "bold" #t "italic" #f "underline" #f "strikethrough" #f "script" "baseline")))))
  (check-equal? (lines old) '("One two three" ""))
  (define t (open-text old))
  (define new (check-saved old (mark-up t 4 7 'italic #t)))
  (check-equal? (for/list ([x (in-list (field new "texts"))]) (jref x "text")) '("One" "three" "two"))
  (check-equal? (field new "version") "1.8.0")
  (check-saved old (type t 13 ", four"))
  (check-saved old (mark-up t 5 6 'italic #t)))
(define listed
  (doc #:body (list (T 0) (G 0) (T 5)) #:groups (list (hash "label" "list" "name" "list" "children" (list (T 1) (T 2) (T 3))) (hash "label" "list" "name" "list" "children" (list (T 4))))
       #:texts (list (text "Before") (text "one" #:label "list_item" "enumerated" #t "marker" "1.") (text "two" #:label "list_item" "enumerated" #t "marker" "2." "children" (list (G 1)))
                     (text "three" #:label "list_item" "enumerated" #t "marker" "3.") (text "inner" #:label "list_item" "enumerated" #f "marker" "-") (text "After"))))
(define (markers b) (for/list ([x (in-list (field b "texts"))] #:when (equal? (jref x "label") "list_item")) (cons (jref x "text") (jref x "marker"))))
(test "lists: a new item, one that is gone, and one that becomes a paragraph"
  (check-equal? (lines listed) '("Before" "one" "two" "inner" "three" "After" ""))
  (define t (open-text listed))
  (define more (check-saved listed (type t (line-end t (place t "two")) "\nnew")))
  (check-equal? (sort (markers more) string<? #:key car) '(("inner" . "-") ("new" . "3.") ("one" . "1.") ("three" . "4.") ("two" . "2.")))
  (define less (check-saved listed (erase t (place t "two") (place t "inner"))))
  (check-equal? (sort (markers less) string<? #:key car) '(("inner" . "-") ("one" . "1.") ("three" . "2.")))
  (define plain '((docling-item . ("text" #f)) (docling-list . #f) (list-level . #f)))
  (define split (check-saved listed (say t (place t "two") plain)))
  (check-equal? (length (field split "groups")) 3)
  (check-saved listed (say t (place t "one") plain))
  (check-saved listed (say t (place t "inner") plain))
  (check-saved listed (say t (place t "three") plain))
  (check-saved listed (erase t (place t "one") (place t "After"))))
(test "a paragraph becomes a heading, and items of a new list"
  (define t (open-text flat))
  (define heading (check-saved flat (say t (place t "First") '((docling-item . ("section_header" 2))))))
  (check-equal? (map (lambda (k) (let ([v (field heading "texts" 1 k)]) (or (jinteger v) v))) '("label" "level" "text")) '("section_header" 2 "First words."))
  (define (item text at) (say text at '((docling-item . ("list_item" #f)) (docling-list . ("list-1" (bullet "-" "" "" #t))) (list-level . 1))))
  (define new (check-saved flat (item (item t (place t "First")) (place t "Last"))))
  (check-equal? (length (field new "groups")) 1)
  (check-equal? (length (field new "groups" 0 "children")) 2)
  (check-equal? (field new "texts" 1 "marker") "-")
  ;; a paragraph that is a group of runs needs an item round it for that
  (define b (sample "unit_test_formatting.docx.json"))
  (define f (open-text b))
  (check-saved b (say f (place f "on the same line") '((docling-item . ("section_header" 1)))))
  (check-saved b (item f (place f "on the same line"))))
(test "cells"
  (define b (sample "tablecell.docx.json"))
  (define t (open-text b))
  (define new (check-saved b (type t (add1 (place t "Tab2")) "XY\nZ")))
  (check-regexp-match #rx#"TXY.nZab2" new)
  (check-equal? (jref (second (first (field new "tables" 0 "data" "grid"))) "text") "TXY\nZab2"))
(test "a file with nothing in it takes words"
  (define e (empty-docling))
  (check-equal? (lines e) '("" ""))
  (define new (check-saved e (type (open-text e) 0 "Hello\nthere")))
  (check-equal? (for/list ([x (in-list (field new "texts"))]) (jref x "text")) '("Hello" "there"))
  (check-equal? (docling-with-text e (car (docling->text e)) (cdr (docling->text e))) e))

(define (row-of text at) ; from the first cell of the row that a place is in to after its break
  (define ends (for/list ([(p i) (in-indexed text)] #:when (memq (hash-ref (cdr p) 'ends #f) '(row table))) i))
  (define after (findf (lambda (i) (>= i at)) ends))
  (define before (for/last ([i (in-list ends)] #:when (< i at)) i))
  (define table-start (let loop ([i at]) (if (and (> i 0) (or (not (char=? #\newline (car (list-ref text (sub1 i))))) (hash-ref (cdr (list-ref text (sub1 i))) 'ends #f))) (loop (sub1 i)) i)))
  (values (max table-start (if before (add1 before) 0)) (add1 after)))
(test "rows and columns of a table"
  (define b (sample "2305.03393v1-pg9.json"))
  (define t (open-text b))
  (define-values (from to) (row-of t (place t "0.965")))
  (define gone (check-saved b (erase t from to)))
  (define (size x) (map (lambda (k) (jinteger (field x "tables" 0 "data" k))) '("num_rows" "num_cols")))
  (check-equal? (size gone) (list (sub1 (first (size b))) (second (size b))))
  (define new-row
    (for/list ([p (in-list (take (drop t from) (- to from)))] [i (in-naturals)] #:when (char=? (car p) #\newline))
      (define said (cdr p))
      (cons #\newline (cond [(hash-ref said 'word-row #f) => (lambda (r) (hash-set said 'word-row (append r '(new))))]
                            [(hash-ref said 'word-paragraph #f) (hash-set said 'word-paragraph (format "cell-~a" i))]
                            [else said]))))
  (define more (append (take t to) new-row (drop t to)))
  (define with-row (check-saved b more))
  (check-equal? (size with-row) (list (add1 (first (size b))) (second (size b))))
  (check-equal? (length (field with-row "tables" 0 "data" "grid")) (add1 (first (size b))))
  (check-saved b (type more to "typed"))
  ;; the whole table; its caption stays
  (define table-end (index-where t (lambda (p) (eq? (hash-ref (cdr p) 'ends #f) 'table))))
  (define table-from (add1 (line-end t (place t "Table 1."))))
  (define none (check-saved b (erase t table-from (add1 table-end))))
  (check-equal? (field none "tables") '())
  (void))

;; ---- many changes at random

(define (changeable text) (for/list ([(p i) (in-indexed text)] #:when (and (char=? (car p) #\newline) (hash-ref (cdr p) 'word-paragraph #f))) i))
(define (random-change text)
  (define ends (changeable text))
  (cond
    [(null? ends) text]
    [else
     (define end (list-ref ends (random (length ends))))
     (define start (line-start text end))
     (define said (cdr (list-ref text end)))
     (define fixed? (for/or ([p (in-list (take (drop text start) (- end start)))]) (hash-ref (cdr p) 'word-field #f)))
     (define at (+ start (random (add1 (- end start)))))
     (define plain? (hash-ref said 'word-plain #f))
     (case (random 6)
       [(0 1) (if fixed? text (type text at (list-ref '("x" " new words " "\n" "a\nb" "\u00e9\U1F600") (random 5))))]
       [(2) (if fixed? text (erase text (min at end) (min end (+ at (random 1 9)))))]
       [(3) ; a whole paragraph with its break, when no table, and not the last
        (if (or (hash-ref said 'ends #f) (null? (rest ends))) text (erase text start (add1 end)))]
       [(4) (if (or plain? (= start end) fixed?) text (mark-up text at (min end (+ at (random 1 12))) (list-ref '(bold italic) (random 2)) (= 0 (random 2))))]
       [else (if (or (hash-ref said 'word-one-piece #f) (hash-ref said 'docling-list #f)) text
                 (say text start (list-ref '(((docling-item . ("section_header" 1))) ((docling-item . ("text" #f))) ((docling-item . ("list_item" #f)) (docling-list . ("new" (number 1 "" "." #t))) (list-level . 1))) (random 3))))])]))
(test "random changes keep the words and leave the references sound"
  (random-seed (string->number (or (getenv "DOCLING_SEED") "7")))
  (for* ([f (in-list files)] #:when (< (bytes-length (cdr f)) 400000) [round (in-range 6)])
    (define new (for/fold ([t (open-text (cdr f))]) ([_ (in-range (random 1 6))]) (random-change t)))
    (with-check-info (['file (car f)] ['round round])
      (let ([once (check-saved (cdr f) new (car f))]) (check-saved once (random-change (open-text once)) (car f))))))
