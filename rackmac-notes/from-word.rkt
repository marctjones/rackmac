#lang racket/base
;; A Word document as a note (rackmac #613): the way back from word.rkt, for documents of any program. It has the words and what Markdown says of them: headings, lists, quotes, code,
;; tables, links, pictures, bold, italic and struck letters. Tracked changes are accepted. What Markdown has no place for is named, so that nothing goes without a word.
;;
;; A number that Markdown cannot write, such as "(a)" or "2.1", is there as words: what refers to it still finds it.
(require racket/contract/base racket/dict racket/list racket/string
         "paragraphs.rkt" (only-in "../rackmac-markdown/headings.rkt" slug)
         (only-in "../rackmac-docx/main.rkt" all-paragraphs docx-body docx-comments docx-formatting docx-list-kind docx->text docx? formatting-styles para-id para-kids para-ppr rev-kids rev? with-all-answered
                  word-text-settings word-text-string wrap-kids wrap? x-name x? docx-report content-item-what)
         (only-in "../rackmac-docx/styles.rkt" style-display-name) (only-in "../rackmac-docx/xml.rkt" x-attr x-kid))
(provide
 (contract-out
  ;; The note, and what is not in it, in words such as "2 comments". picture: what stands for one of the document's pictures, charts and drawings, given as the value of its word-object
  ;; (rackmac-docx/text.rkt): the target of a picture and what it shows, words to be put there, or #f when it cannot be shown.
  [docx->note (->* (docx?) (#:picture (-> list? (or/c #f string? (cons/c string? string?)))) (values string? (listof string?)))]))

(define monospaced #px"^(?i:consolas|courier|menlo|monaco|andale mono|lucida console|cascadia|jetbrains mono|fira code|fira mono|source code|sf mono|dejavu sans mono|liberation mono|ubuntu mono|roboto mono)")
(define keys-read '(bold italic strike link word-hidden deleted word-object word-break word-font word-position list-level word-number word-style word-outline align ends column-span row-span
                    indent-start space-after word-borders word-paragraph))
(define raised (for/hasheqv ([c "0123456789+-=()n"] [r "\u2070\u00B9\u00B2\u00B3\u2074\u2075\u2076\u2077\u2078\u2079\u207A\u207B\u207C\u207D\u207E\u207F"]) (values c r)))
(define lowered (for/hasheqv ([c "0123456789+-=()"] [r "\u2080\u2081\u2082\u2083\u2084\u2085\u2086\u2087\u2088\u2089\u208A\u208B\u208C\u208D\u208E"]) (values c r)))

(define (docx->note d0 #:picture [picture (lambda (_) #f)])
  (define d (with-all-answered d0 'accept))
  (define t (docx->text d))
  (define text (word-text-string t))
  (define end (string-length text))
  (define said (make-vector end (hasheq)))
  (for* ([s (in-list (word-text-settings t))] #:when (memq (third s) keys-read) [i (in-range (first s) (second s))])
    (vector-set! said i (hash-set (vector-ref said i) (third s) (fourth s))))
  (define styles (formatting-styles (docx-formatting d)))
  (define (style-of h) (let ([id (hash-ref h 'word-style #f)]) (string-downcase (or (and id (or (style-display-name styles id) id)) ""))))

  ;; what is not in the note -> how often
  (define lost (make-hash))
  (define (lose! what) (hash-update! lost what add1 0))
  (define notes '())                ; (cons label words), newest first

  ;; A document that is all in such a font has no code because of it.
  (define (mono? h) (regexp-match? monospaced (hash-ref h 'word-font "")))
  (define font-tells? (< (* 2 (for/sum ([h (in-vector said)]) (if (mono? h) 1 0))) end))

  (define (bullet? number) (eq? (docx-list-kind d (first number) (min 8 (second number))) 'bullet))
  (define (label-in-words number) (and number (not (string=? (third number) "")) (not (bullet? number)) (third number)))

  ;; ---- where links inside the document lead: the bookmark's heading, by its words
  (define (bookmarks-in kids)
    (append* (for/list ([k (in-list kids)])
               (cond [(and (x? k) (eq? (x-name k) 'w:bookmarkStart)) (list (x-attr k 'w:name))] [(wrap? k) (bookmarks-in (wrap-kids k))] [(rev? k) (bookmarks-in (rev-kids k))] [else '()]))))
  (define headings                  ; the id of a paragraph -> its words, for headings
    (let next ([from 0] [i 0] [found (hash)])
      (cond
        [(= i end) found]
        [(not (char=? (string-ref text i) #\newline)) (next from (add1 i) found)]
        [else
         (define h (vector-ref said i))
         (define id (and (hash-ref h 'word-outline #f) (hash-ref h 'word-paragraph #f)))
         (define label (label-in-words (hash-ref h 'word-number #f)))
         (next (add1 i) (add1 i) (if id (hash-set found id (string-append (if label (string-append label " ") "") (substring text from i))) found))])))
  (define places (for*/hash ([p (in-list (all-paragraphs (docx-body d)))] [words (in-value (hash-ref headings (para-id p) #f))] #:when words [name (in-list (bookmarks-in (para-kids p)))])
                   (values name (slug words))))
  (define moved-in (for/hash ([p (in-list (all-paragraphs (docx-body d)))] #:when (and (para-ppr p) (x-kid (para-ppr p) 'w:ind))) (values (para-id p) #t)))       ; by itself, and not by its style
  (define (address a) (if (regexp-match? #rx"^#" a) (let ([its (hash-ref places (substring a 1) #f)]) (and its (string-append "#" its))) a))

  ;; ---- what stands in the text for a thing that is not letters
  (define (object->letters value link)
    (define-values (what label detail) (apply values value))
    (define (words s) (map (lambda (l) (struct-copy letter l [link link])) (plain-words s)))
    (case what
      [(footnote endnote) (define number (if (pair? detail) (first detail) "?"))
                          (set! notes (cons (list what number (if (pair? detail) (second detail) "")) notes))
                          (words (list->string (for/list ([c (in-string number)]) (hash-ref raised c c))))]
      [(form-checkbox) (words (if (eq? detail 'checked) "\u2611" "\u2610"))]
      [(image chart shape group canvas drawing vml-shape text-box smartart embedded)
       (define its (picture value))
       (cond [(pair? its) (list (letter (picture-mark (cdr its) (car its)) #f #f #f link))]
             [its (words its)]
             [else (lose! (string-downcase label))
                   (words (format "[~a]" (let ([about (cond [(string? detail) detail] [(pair? detail) (fourth detail)] [else #f])]) (if (and (string? about) (not (string=? about ""))) (format "~a: ~a" label about) label))))])]
      [else (cond [(and (string? detail) (not (string=? detail ""))) (words detail)] [else (lose! (string-downcase label)) '()])]))

  ;; ---- paragraphs
  (define (read-paragraph from at)          ; at: of its break
    (define h (vector-ref said at))
    (define kept (for/list ([i (in-range from at)] #:unless (let ([h (vector-ref said i)]) (or (hash-ref h 'word-hidden #f) (hash-ref h 'deleted #f) (eq? (hash-ref h 'word-break #f) 'page)))) i))
    (define (shown? i) (not (or (char-whitespace? (string-ref text i)) (hash-ref (vector-ref said i) 'word-object #f))))
    (define style (style-of h))
    (define words (filter shown? kept))
    (define object? (ormap (lambda (i) (hash-ref (vector-ref said i) 'word-object #f)) kept))
    (define code?
      (and (pair? words) (not object?) (not (hash-ref h 'word-number #f)) (not (hash-ref h 'word-outline #f))
           (or (regexp-match? #px"\\b(?:code|preformatted|verbatim)\\b" style) (and font-tells? (andmap (lambda (i) (mono? (vector-ref said i))) words)))))
    (define (coded? i) (and font-tells? (shown? i) (mono? (vector-ref said i))))
    (define letters
      (let next ([l kept])
        (cond
          [(null? l) '()]
          [else
           (define i (first l))
           (define its-look (vector-ref said i))
           (define link (let ([a (hash-ref its-look 'link #f)]) (and a (address a))))
           (define (has key) (and (hash-ref its-look key #f) #t))
           (define (made what) (letter what (has 'bold) (has 'italic) (has 'strike) link))
           (define value (hash-ref its-look 'word-object #f))
           (cond
             [value (append (object->letters value link) (next (rest l)))]
             [(coded? i)
              ;; code goes on over the spaces in it
              (define-values (its-code others)
                (splitf-at l (lambda (k) (and (mono? (vector-ref said k)) (not (char=? (string-ref text k) #\newline)) (equal? (hash-ref (vector-ref said k) 'link #f) (hash-ref its-look 'link #f))))))
              (define code (dropf-right its-code (lambda (k) (char-whitespace? (string-ref text k)))))
              (append (list (made (code-span (list->string (map (lambda (k) (string-ref text k)) code)))))
                      (map (lambda (_) (letter #\space #f #f #f link)) (drop its-code (length code))) (next others))]
             [else
              (define c (string-ref text i))
              (define placed (hash-ref (case (hash-ref its-look 'word-position #f) [(super) raised] [(sub) lowered] [else (hasheqv)]) c c))
              (cons (made (if (memv placed '(#\tab #\page)) #\space placed)) (next (rest l)))])])))
    (par letters (and code? (list->string (map (lambda (i) (string-ref text i)) kept))) (look-of h style)))
  ;; What is said of a paragraph's break, as paragraphs.rkt has it.
  (define (look-of h style)
    (define number (let ([n (hash-ref h 'word-number #f)]) (and n (not (string=? (third n) "")) n)))
    (define heading (or (hash-ref h 'word-outline #f) (and (string=? style "title") 1)))
    (define quoted? (regexp-match? #px"^(?:intense |block )?(?:quote|text)$" style))
    (define borders (hash-ref h 'word-borders #f))
    (for/hasheq ([(key value)
                  (in-dict
                   (list (cons 'heading heading)
                         (cons 'item (and number (not heading) (list (hash-ref h 'list-level (add1 (second number))) (bullet? number) (third number))))
                         (cons 'label (and heading (label-in-words number)))
                         ;; a quote is further in by its style, which says nothing of a list
                         (cons 'left (and (or (not quoted?) (hash-ref moved-in (hash-ref h 'word-paragraph #f) #f)) (hash-ref h 'indent-start #f)))
                         (cons 'room-after? (positive? (hash-ref h 'space-after 0)))
                         (cons 'quote (and quoted? style))
                         (cons 'line-below? (and borders (hash-ref borders 'bottom #f) #t))
                         (cons 'align (hash-ref h 'align #f)) (cons 'ends (hash-ref h 'ends #f))
                         (cons 'column-span (hash-ref h 'column-span #f)) (cons 'row-span (hash-ref h 'row-span #f))))]
                 #:when value)
      (values key value)))
  (define pars
    (let next ([from 0] [i 0])
      (cond [(= i end) '()]
            [(and (char=? (string-ref text i) #\newline) (not (eq? (hash-ref (vector-ref said i) 'word-break #f) 'line)) (not (hash-ref (vector-ref said i) 'deleted #f)))
             (define contents? (regexp-match? #px"^(?:toc|table of contents) ?(?:[0-9]|heading)$" (style-of (vector-ref said i))))
             (cond [contents? (hash-set! lost "table of contents" 1) (next (add1 i) (add1 i))]
                   [else (define p (read-paragraph from i)) (cons p (next (add1 i) (add1 i)))])]
            [else (next from (add1 i))])))

  (define its-notes
    (for/list ([n (in-list (reverse notes))])
      (par (append (plain-words (string-append (list->string (for/list ([c (in-string (second n))]) (hash-ref raised c c))) " ")) (plain-words (third n))) #f (hasheq))))
  (define text-of-it (paragraphs->note (append pars (if (null? its-notes) '() (cons (par '() #f (hasheq 'line-below? #t)) its-notes))) lose!))
  (define others
    (append (let ([n (length (docx-comments d0))]) (if (zero? n) '() (list (counted n "comment"))))
            (for/list ([(what n) (in-hash lost)]) (if (string=? what "table of contents") "the table of contents" (counted n what)))
            (if (ormap (lambda (i) (eq? (content-item-what i) 'header-footer)) (docx-report d)) '("headers and footers") '())))
  (values text-of-it (sort others string<?)))

(define (counted n what) (if (= n 1) (format "~a ~a" (if (regexp-match? #rx"^[aeiou]" what) "an" "a") what) (format "~a ~a~a" n what (if (regexp-match? #rx"x$" what) "es" "s"))))
