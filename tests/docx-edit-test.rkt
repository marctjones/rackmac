#lang racket/base
;; Typing in a Word document, without the native view (docs/RICH-DOCUMENTS-DESIGN.md §4.2, rd-view-edit,
;; #448): docx-document% turns the text system's edit (a range of the document's text becoming a string)
;; into core operations, projects again only the paragraphs that changed, and puts the caret where it belongs. The law that holds it together: after any sequence of edits,
;; undos and redos, the incrementally derived lines, text, positions equal those of a
;; document projected from scratch from the same model.
(require "no-front.rkt")
(require "isolated-home.rkt")
(require rackunit racket/class racket/list racket/string
         "../rackmac/ext/word/docx-document.rkt"
         (only-in "../rackmac/ext/word/docx-lib.rkt" open-docx projection-suggestions suggestion-start suggestion-end [accept core-accept])
         "../rackmac-docx/tests/build.rkt")

;; A stand-in for the tab: its text stays empty, as the real buffer%'s does (G5: no mirror). The
;; document owns the modified flag and tells the tab when it changes (wave 3, K: modified-changed!).
(define tab%
  (class object%
    (super-new)
    (define s "")
    (define modified? #f)
    (define/public (read-only-reason) #f)
    (define/public (call-with-write-access thunk) (thunk))
    (define/public (erase) (set! s ""))
    (define/public (insert str pos) (set! s (string-append (substring s 0 pos) str (substring s pos))))
    (define/public (delete start end) (set! s (string-append (substring s 0 start) (substring s end))))
    (define/public (modified-changed!) (set! modified? #t))
    (define/public (get-text) s)
    (define/public (told-modified?) modified?)))

(define (p id text) (format "<w:p w14:paraId=\"~a\"><w:r><w:t xml:space=\"preserve\">~a</w:t></w:r></w:p>" id text))
(define (pb id text) (format "<w:p w14:paraId=\"~a\"><w:r><w:rPr><w:b/></w:rPr><w:t xml:space=\"preserve\">~a</w:t></w:r></w:p>" id text))
(define (numbered id text) (format "<w:p w14:paraId=\"~a\"><w:pPr><w:numPr><w:ilvl w:val=\"0\"/><w:numId w:val=\"1\"/></w:numPr></w:pPr><w:r><w:t>~a</w:t></w:r></w:p>" id text))
(define numbering
  (string-append "<w:numbering xmlns:w=\"http://schemas.openxmlformats.org/wordprocessingml/2006/main\">"
                 "<w:abstractNum w:abstractNumId=\"0\"><w:lvl w:ilvl=\"0\"><w:start w:val=\"1\"/><w:numFmt w:val=\"decimal\"/><w:lvlText w:val=\"%1.\"/></w:lvl></w:abstractNum>"
                 "<w:num w:numId=\"1\"><w:abstractNumId w:val=\"0\"/></w:num></w:numbering>"))

(define (make body #:parts [parts '()])
  (define t (new tab%))
  (define d (new docx-document% [tab t] [model (open-docx (docx-bytes body #:parts parts))]))
  (values d t))

(define (typing-doc)
  (make (string-append (p "1A" "Intro paragraph") (numbered "2B" "First clause") (numbered "3C" "Second clause")
                       (pb "4D" "Closing words") (p "5E" "The end"))
        #:parts (list (cons "word/numbering.xml" numbering))))

;; the same model, projected from scratch
(define (fresh d)
  (new docx-document% [tab (new tab%)] [model (send d get-model)]))

(define (agrees? d t)
  (define f (fresh d))
  (and (equal? (send d document-text) (send f document-text))
       (equal? (send d get-lines) (send f get-lines))
       (equal? (send t get-text) "")   ; the tab holds no copy
       (for/and ([pos (in-range 0 (add1 (send d last-position)))])
         (equal? (send d position->locator pos) (send f position->locator pos)))))

(test-case "typing a letter inserts it, moves the caret and marks the document modified"
  (define-values (d t) (typing-doc))
  (send d set-position 5)
  (check-true (send d replace-text! 5 0 "X"))
  (check-equal? (substring (send d document-text) 0 16) "IntroX paragraph")
  (check-equal? (send d get-start-position) 6)
  (check-equal? (send d get-end-position) 6)
  (check-true (send d is-modified?))
  (check-true (send t told-modified?) "the document told the tab, which turns Save on")
  (check-true (agrees? d t)))

(test-case "Return splits the paragraph, Backspace over the break joins it"
  (define-values (d t) (typing-doc))
  (check-true (send d replace-text! 5 0 "\n"))
  (check-equal? (map line-text (send d get-lines)) '("Intro" " paragraph" "First clause" "Second clause" "Closing words" "The end"))
  (check-equal? (send d get-start-position) 6 "the caret starts the new paragraph")
  (check-true (agrees? d t))
  (check-true (send d replace-text! 5 1 ""))
  (check-equal? (map line-text (send d get-lines)) '("Intro paragraph" "First clause" "Second clause" "Closing words" "The end"))
  (check-equal? (send d get-start-position) 5)
  (check-true (agrees? d t)))

(test-case "a replacement over a selection, a paste of several paragraphs and a deletion across paragraphs"
  (define-values (d t) (typing-doc))
  (check-true (send d replace-text! 0 5 "Opening"))
  (check-equal? (car (map line-text (send d get-lines))) "Opening paragraph")
  (check-equal? (send d get-start-position) 7)
  (check-true (send d replace-text! 8 0 "one\ntwo\nthree "))
  (check-equal? (map line-text (take (send d get-lines) 4)) '("Opening one" "two" "three paragraph" "First clause"))
  (check-equal? (send d get-start-position) (string-length "Opening one\ntwo\nthree "))
  (check-true (agrees? d t))
  (define from (send d find-string "two" 'forward 0))
  (define to (+ (send d find-string "First" 'forward 0) 5))
  (check-true (send d replace-text! from (- to from) ""))
  (check-equal? (map line-text (take (send d get-lines) 2)) '("Opening one" " clause"))
  (check-true (agrees? d t)))

(test-case "typing a run is one undo step; a deletion, Return and a paste are steps of their own"
  (define-values (d t) (typing-doc))
  (define before (send d document-text))
  (for ([c (in-string "word")] [i (in-naturals)])
    (check-true (send d replace-text! (+ 5 i) 0 (string c) (cons (+ 5 i) (+ 5 i)))))
  (check-equal? (substring (send d document-text) 0 19) "Introword paragraph")
  (send d replace-text! 9 0 "\n")
  (check-true (send d replace-text! 0 1 ""))
  (send d undo)
  (check-equal? (map line-text (take (send d get-lines) 2)) '("Introword" " paragraph") "the deletion alone is undone")
  (send d undo)
  (check-equal? (map line-text (take (send d get-lines) 1)) '("Introword paragraph") "then the Return")
  (send d undo)
  (check-equal? (send d document-text) before "then the whole typed word")
  (check-false (send d can-undo?))
  (check-true (agrees? d t))
  (send d redo)
  (check-equal? (substring (send d document-text) 0 19) "Introword paragraph")
  (check-true (agrees? d t)))

(test-case "a move of the caret ends the typing run"
  (define-values (d t) (typing-doc))
  (send d replace-text! 0 0 "a" (cons 0 0))
  (send d replace-text! 1 0 "b" (cons 1 1))
  (send d note-selection! 10 10)
  (send d replace-text! 10 0 "c" (cons 10 10))
  (send d undo)
  (check-equal? (substring (send d document-text) 0 4) "abIn" "only the c was undone")
  (send d undo)
  (check-equal? (substring (send d document-text) 0 5) "Intro" "ab together"))

(test-case "a refusal is said and changes nothing: typing off, a place that is not text"
  (define-values (d t) (typing-doc))
  (send d set-typing-refusal! "Typing is off.")
  (check-false (send d replace-text! 0 0 "x"))
  (check-false (send d is-modified?))
  (send d set-typing-refusal! #f)
  (check-false (send d replace-text! 0 0 "") "nothing to do")
  (check-false (send d replace-text! 9999 0 "x") "beyond the text"))

(test-case "track mode: a deletion leaves the text struck through and the caret goes past it"
  (define-values (d t) (typing-doc))
  (send d set-track-changes! #t)
  (define len (string-length (send d document-text)))
  ;; Backspace over "o" of Intro: the caret was after it
  (check-true (send d replace-text! 4 1 "" (cons 5 5)))
  (check-equal? (string-length (send d document-text)) len "the text is still there")
  (check-equal? (send d get-start-position) 4 "Backspace moves the caret before what it struck")
  (check-true (send d replace-text! 0 1 "" (cons 0 0)))
  (check-equal? (send d get-start-position) 1 "Delete steps over it")
  (check-true (agrees? d t))
  (define changes (send d get-projection))
  (check-true (pair? (projection-suggestions changes)) "revisions exist")
  ;; typing in track mode is an insertion by the author
  (check-true (send d replace-text! 8 0 "Z" (cons 8 8)))
  (check-true (agrees? d t))
  (send d undo) (send d undo) (send d undo)
  (check-false (send d can-undo?))
  (check-true (agrees? d t)))

(test-case "after any edit the projection derived per paragraph equals one made from scratch (random edits)"
  (for ([round (in-range 8)])
    (define-values (d t) (typing-doc))
    (random-seed (+ 41 round))
    (when (odd? round) (send d set-track-changes! #t))
    (for ([step (in-range 40)])
      (define len (send d last-position))
      (define a (random (add1 len)))
      (define b (min len (+ a (random 6))))
      (case (random 8)
        [(0 1 2) (send d replace-text! a 0 (string (string-ref "abcdef ." (random 8))) (cons a a))]
        [(3) (send d replace-text! a (- b a) "")]
        [(4) (send d replace-text! a 0 "\n")]
        [(5) (send d replace-text! a (- b a) "xy\nz")]
        [(6) (send d undo)]
        [else (send d redo)])
      (unless (agrees? d t)
        (fail (format "round ~a step ~a: ~s vs ~s" round step (send d document-text) (send t get-text)))))
    (check-true #t)))

;; ---- one edit in a long document ---------------------------------------------------------------

(test-case "one keystroke in 4,000 paragraphs re-derives few lines, and stays quick"
  (define para-xml
    (for/list ([i (in-range 4000)])
      (p (format "P~a" i) (format "Paragraph ~a of the long agreement, with a few words in it for good measure." i))))
  (define-values (d t) (make (apply string-append para-xml)))
  (define lines-before (send d get-line-vector))
  ;; an edit in the middle: every line other than that one is the very same object afterwards
  (define at (+ (send d locator->position '("P2000" . 5)) 0))
  (send d set-position at)
  (check-true (send d replace-text! at 0 "x" (cons at at)))
  (define lines-after (send d get-line-vector))
  (check-equal? (vector-length lines-after) 4000)
  (check-true (for/and ([i (in-range 0 2000)]) (eq? (line-pv (vector-ref lines-before i)) (line-pv (vector-ref lines-after i))))
              "the paragraphs before the edit are the very same views")
  (check-false (eq? (line-pv (vector-ref lines-before 2000)) (line-pv (vector-ref lines-after 2000))) "the edited paragraph is new")
  (check-true (for/and ([i (in-range 2001 4000)]) (eq? (line-pv (vector-ref lines-before i)) (line-pv (vector-ref lines-after i))))
              "the paragraphs after it are the very same views, only moved")
  ;; timing: median of 15 keystrokes against the same document projected from scratch (load-tolerant:
  ;; a ratio, not a number of milliseconds)
  (define (ms thunk) (let ([t0 (current-inexact-milliseconds)]) (thunk) (- (current-inexact-milliseconds) t0)))
  (define scratch (ms (lambda () (fresh d))))
  (define keys
    (for/list ([i (in-range 15)])
      (define pos (+ at 1 i))
      (ms (lambda () (send d replace-text! pos 0 "y" (cons pos pos))))))
  (define median (list-ref (sort keys <) 7))
  (printf "docx edit: 4,000 paragraphs, a keystroke ~a ms (median of 15), a projection from scratch ~a ms\n"
          (round median) (round scratch))
  (check-true (< median (* 0.6 scratch)) "an edit costs less than projecting the document again")
  (check-true (agrees? d t)))

(test-case "one Accept on 4,000 paragraphs re-derives the paragraph it resolves, not the document"
  (define (para-xml i)
    (if (= i 2000)
        "<w:p w14:paraId=\"P2000\"><w:r><w:t xml:space=\"preserve\">Before </w:t></w:r><w:ins w:id=\"7\" w:author=\"Pat\" w:date=\"2026-01-01T00:00:00Z\"><w:r><w:t>added words</w:t></w:r></w:ins><w:r><w:t xml:space=\"preserve\"> after.</w:t></w:r></w:p>"
        (p (format "P~a" i) (format "Paragraph ~a of the long agreement, with a few words in it for good measure." i))))
  (define-values (d t) (make (apply string-append (for/list ([i (in-range 4000)]) (para-xml i)))))
  (define before (send d get-line-vector))
  (define sug (car (projection-suggestions (send d get-projection))))
  (define (ms thunk) (let ([t0 (current-inexact-milliseconds)]) (thunk) (- (current-inexact-milliseconds) t0)))
  (define scratch (ms (lambda () (fresh d))))
  (define took (ms (lambda () (send d apply-op! (lambda (st) (core-accept st (cons (suggestion-start sug) (suggestion-end sug))))))))
  (printf "docx edit: Accept on 4,000 paragraphs ~a ms, a projection from scratch ~a ms\n" (round took) (round scratch))
  (check-true (null? (projection-suggestions (send d get-projection))) "the change is resolved")
  (check-true (for/and ([i (in-range 2001 4000)]) (eq? (line-pv (vector-ref before i)) (line-pv (vector-ref (send d get-line-vector) i)))))
  (check-true (< took (* 0.8 scratch)) "cheaper than projecting the document again")
  (check-true (agrees? d t)))
