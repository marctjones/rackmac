#lang racket/base
;; The words of a shape, changed in the elements of an OpenDocument file.
(require rackunit racket/list racket/string "../slide-text.rkt" "../../rackmac-docx/xml.rkt")
(define (tree s) (xdoc-root (bytes->xdoc (string->bytes/utf-8 (string-append "<draw:text-box>" s "</draw:text-box>")))))
(define (inner e) (let ([s (x->string e)]) (cond [(regexp-match #rx"^<draw:text-box>(.*)</draw:text-box>$" s) => cadr] [else ""])))
(define (put s words #:above [above #f]) (inner (holder-with-words (tree s) words #:above above)))

(test-case "words, with every space, tab and line break that shows"
  (check-equal? (holder-words (tree "<text:p> a  b <text:s text:c=\"2\"/><text:span>c</text:span><text:tab/>d<text:line-break/>e</text:p><text:list><text:list-item><text:p>f</text:p></text:list-item></text:list>")) "a b   c\td\ne\nf")
  (check-equal? (holder-words (tree "")) ""))
(test-case "the same words leave the same elements"
  (define s "<text:p>a <text:span text:style-name=\"T1\"> b</text:span></text:p><text:p/>")
  (check-equal? (put s (holder-words (tree s))) s))
(test-case "typed letters are in the span beside them, and not in a link"
  (check-equal? (put "<text:p><text:span text:style-name=\"T1\">ab</text:span></text:p>" "abc") "<text:p><text:span text:style-name=\"T1\">abc</text:span></text:p>")
  (check-equal? (put "<text:p>x<text:a xlink:href=\"y\">ab</text:a></text:p>" "xabc") "<text:p>x<text:a xlink:href=\"y\">ab</text:a>c</text:p>")
  (check-equal? (put "<text:p><text:span text:style-name=\"T1\">a</text:span><text:span text:style-name=\"T2\">b</text:span></text:p>" "aXb")
                "<text:p><text:span text:style-name=\"T1\">aX</text:span><text:span text:style-name=\"T2\">b</text:span></text:p>"))
(test-case "spaces that would not count have an element"
  (check-equal? (put "<text:p>a</text:p>" "a  b ") "<text:p>a<text:s text:c=\"2\"/>b<text:s/></text:p>")
  (for ([words '(" a" "a\tb" "  " "a b  c" "a\n b")]) (check-equal? (holder-words (holder-with-words (tree "<text:p/>") words)) words)))
(define two "<text:list text:style-name=\"L1\"><text:list-item text:start-value=\"3\"><text:p text:style-name=\"P1\">one</text:p><text:list><text:list-item><text:p>in</text:p></text:list-item></text:list></text:list-item></text:list>")
(test-case "Return in a list makes an item, which takes what was below"
  (check-equal? (put two "one\nnew\nin")
                "<text:list text:style-name=\"L1\"><text:list-item text:start-value=\"3\"><text:p text:style-name=\"P1\">one</text:p></text:list-item><text:list-item><text:p text:style-name=\"P1\">new</text:p><text:list><text:list-item><text:p>in</text:p></text:list-item></text:list></text:list-item></text:list>"))
(test-case "a line that goes takes its item along"
  (check-equal? (put two "one") "<text:list text:style-name=\"L1\"><text:list-item text:start-value=\"3\"><text:p text:style-name=\"P1\">one</text:p></text:list-item></text:list>")
  (check-equal? (holder-words (holder-with-words (tree two) "in")) "in")
  (check-equal? (holder-words (holder-with-words (tree two) "")) ""))
(test-case "a line that is emptied keeps the style for the words that come"
  (define e (holder-with-words (tree "<text:p><text:span text:style-name=\"T1\">ab</text:span></text:p>") ""))
  (check-equal? (inner e) "<text:p><text:span text:style-name=\"T1\"/></text:p>")
  (check-equal? (inner (holder-with-words e "new")) "<text:p><text:span text:style-name=\"T1\">new</text:span></text:p>"))
(test-case "a field can be taken out, and not be cut"
  (define s "<text:p>page <text:page-number>12</text:page-number></text:p>")
  (check-equal? (holder-words (tree s)) "page 12")
  (check-equal? (holder-words (holder-with-words (tree s) "page ")) "page ")
  (check-exn exn:fail:user? (lambda () (put s "page 1"))))
(test-case "a shape's words come before its outline"
  (define e (xdoc-root (bytes->xdoc #"<draw:custom-shape><svg:title>t</svg:title><draw:enhanced-geometry/></draw:custom-shape>")))
  (check-equal? (map x-name (x-elements (holder-with-words e "a"))) '(svg:title text:p draw:enhanced-geometry)))
(test-case "a style for some of the letters, and for paragraphs"
  (define e (tree "<text:p>ab<text:span text:style-name=\"T1\">cd</text:span></text:p><text:p>ef</text:p>"))
  (define places '())
  (check-equal? (inner (holder-with-styles e 1 3 #:letters (lambda (name at) (set! places (cons at places)) (if name (string-append name "b") "new"))))
                "<text:p>a<text:span text:style-name=\"new\">b</text:span><text:span text:style-name=\"T1b\">c</text:span><text:span text:style-name=\"T1\">d</text:span></text:p><text:p>ef</text:p>")
  (check-equal? (sort places <) '(1 2))
  (check-equal? (inner (holder-with-styles e 5 5 #:paragraph (lambda (name n) (format "P~a" n)))) "<text:p>ab<text:span text:style-name=\"T1\">cd</text:span></text:p><text:p text:style-name=\"P1\">ef</text:p>"))
(test-case "any words, one after the other"
  (random-seed 7)
  (define (some) (string-join (for/list ([_ (random 1 5)]) (list->string (for/list ([_ (random 6)]) (string-ref "ab  \té" (random 6))))) "\n"))
  (for ([_ 300])
    (define start (list-ref (list two "" "<text:p>a<text:span text:style-name=\"T1\"> b <text:span text:style-name=\"T2\">c</text:span></text:span></text:p><text:p>d</text:p>") (random 3)))
    (for/fold ([e (tree start)]) ([_ 6])
      (define words (some))
      (define new (holder-with-words e words))
      (check-equal? (holder-words new) words)
      ;; and it is the same when the file is read again
      (check-equal? (holder-words (xdoc-root (bytes->xdoc (string->bytes/utf-8 (x->string new))))) words)
      new)))
