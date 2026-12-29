#lang rackmac/part
;; Where a link leads. Rackmac opens it, and decides there what may be opened (rackmac-shell/links.rkt); here a link only becomes an
;; address of the web, a file or a place in this file. Links that would run something, such as shell: and elisp:, stay what they are,
;; and Rackmac says that it does not open them.
(require racket/list racket/string "parser.rkt" "edits.rkt")
(provide link-at-place title-of commented? unescaped whole-address place-of)

(define (inside-text s n) (substring s (node-inside n) (node-inside-end n)))
(define (stop n) (- (node-end n) (node-blank n)))
(define (title-of s h)
  (define line (substring s (node-begin h) (line-end s (node-begin h) (string-length s))))
  (define state (cadr (node-facts h)))
  (define words (string-trim (regexp-replace #px"[ \t]+:[^ \t]+:[ \t]*\r?$" (regexp-replace #px"^\\*+[ \t]*" line "") "")))
  (string-trim (regexp-replace #px"^\\[#[A-Za-z0-9]+\\]" (string-trim (if state (substring words (string-length state)) words)) "")))

;; The agenda of Emacs takes a heading for commented out by its line, also where the parser does not because a priority comes after the word.
(define (commented? s h)
  (define state (cadr (node-facts h)))
  (regexp-match? (pregexp (string-append "^\\*+[ \t]+" (if state (string-append (regexp-quote state) "[ \t]+") "") "COMMENT(?:[ \t\r\n]|$)")) s (node-begin h)))

;; -> (list from to where words) or #f. where: a target for document-link, or a place in this text.
(define (link-at-place d place)
  (define s (org-text-text d))
  (define tree (org-text-tree d))
  (define l (for/last ([l (in-list (nodes-of tree 'link))] #:when (and (<= (node-begin l) place) (< place (stop l)))) l))
  (cond
    [l
     (define raw (substring s (node-begin l) (stop l)))
     (define bracket (regexp-match #px"^\\[\\[(.*?)\\](?:\\[|\\]$)" raw))
     (define address (unescaped (cond [bracket (cadr bracket)] [(regexp-match #px"^<(.*)>$" raw) => cadr] [else raw])))
     (define words (if (node-inside l) (inside-text s l) address))
     (define where (if (memq 'radio (node-facts l)) (radio-place s tree raw) (place-of d s tree (whole-address address (settings-abbreviations (org-text-settings d))))))
     (and where (list (node-begin l) (stop l) where words))]
    [else
     (define f (for/first ([f (in-list (nodes-of tree 'footnote-reference))] #:when (and (<= (node-begin f) place) (< place (stop f)) (car (node-facts f)))) f))
     (define its (and f (for/first ([x (in-list (nodes-of tree 'footnote-definition))] #:when (equal? (car (node-facts x)) (car (node-facts f)))) x)))
     (and its (list (node-begin f) (stop f) (node-begin its) (car (node-facts f))))]))

;; In brackets a backslash stands before a bracket and before the backslashes in front of one.
(define (unescaped address) (regexp-replace* #px"(\\\\+)(?=[][]|$)" address (lambda (all _) (make-string (quotient (string-length all) 2) #\\))))

;; An abbreviation of this file's (#+LINK), written out. One that calls Lisp stays as it is.
(define (whole-address address abbreviations)
  (define m (regexp-match #px"^([^:]+):{1,2}(.*)$" address))
  (define its (and m (hash-ref abbreviations (cadr m) #f)))
  (cond [(or (not its) (regexp-match? #px"%\\(" its)) address]
        [(regexp-match? #rx"%s" its) (string-replace its "%s" (caddr m))]
        [(regexp-match? #rx"%h" its) (string-replace its "%h" (encoded (caddr m) #px"[A-Za-z0-9._~-]"))]
        [else (string-append its (caddr m))]))
(define (encoded text plain)
  (string-append* (for/list ([c (in-string text)])
                    (if (regexp-match? plain (string c))
                        (string c)
                        (string-append* (for/list ([b (in-bytes (string->bytes/utf-8 (string c)))]) (string-append "%" (if (< b 16) "0" "") (string-upcase (number->string b 16)))))))))

(define (place-of d s tree address)
  (define file (or (regexp-match #px"^(?i:file(?:[+](?:sys|emacs))?):(.*)$" address) (regexp-match #px"^((?:[.]{0,2}|~)/.*)$" address)))
  (cond
    [file
     (define m (regexp-match #px"^(.*?)(?:::(.*))?$" (cadr file)))
     (define heading (and (caddr m) (regexp-match #px"^\\*+[ \t]*(.+)$" (caddr m))))
     (cond [(string=? (cadr m) "") (and (caddr m) (here d s tree (caddr m)))]
           [else (string-append (encoded (cadr m) #px"[^%#]") (if heading (string-append "#" (encoded (cadr heading) #px"[^%#]")) ""))])]
    [(regexp-match #px"^id:(.*)$" address) => (lambda (m) (or (with-property s tree "ID" (cadr m)) address))]
    [(regexp-match? #px"^[A-Za-z][A-Za-z0-9+.-]+:\\S" address) address]
    [else (here d s tree address)]))

;; A place in this text: #custom-id, *Heading, or the words of a target, a name or a heading.
(define (here _d s tree address)
  (define headings (nodes-of tree 'headline))
  (define (heading words) (for/first ([h (in-list headings)] #:when (string=? (plain (title-of s h)) (plain words))) (node-begin h)))
  (cond
    [(regexp-match #px"^#(.+)$" address) => (lambda (m) (with-property s tree "CUSTOM_ID" (cadr m)))]
    [(regexp-match #px"^\\*+(.+)$" address) => (lambda (m) (heading (cadr m)))]
    [(regexp-match #px"^\\((.+)\\)$" address) #f]          ; a line of code
    [else (or (for/first ([t (in-list (nodes-of tree 'target))] #:when (string=? (plain (substring s (+ (node-begin t) 2) (- (stop t) 2))) (plain address))) (node-begin t))
              (for/first ([m (in-list (regexp-match-positions* #px"(?mi:^[ \t]*#\\+name:[ \t]*(.*?)[ \t]*\r?$)" s #:match-select values))]
                          #:when (string=? (plain (substring s (car (second m)) (cdr (second m)))) (plain address)))
                (caar m))
              (heading address))]))
(define (plain words) (string-foldcase (string-join (string-split (regexp-replace* #px"\\[[0-9]*(?:%|/[0-9]*)\\]" words "")) " ")))
(define (with-property s tree key value)
  (for/first ([h (in-list (cons tree (nodes-of tree 'headline)))]
              #:when (for*/or ([c (in-list (own-parts h))] [p (in-list (nodes-of c 'node-property))])
                       (and (string-ci=? (car (node-facts p)) key) (equal? (cadr (node-facts p)) value))))
    (node-begin h)))
(define (own-parts h) (filter (lambda (c) (not (eq? (node-type c) 'headline))) (node-children h)))
(define (radio-place s tree words)
  (for/first ([t (in-list (nodes-of tree 'radio-target))] #:when (string=? (plain (inside-text s t)) (plain words))) (node-begin t)))
