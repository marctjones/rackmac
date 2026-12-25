#lang racket/base
;; The links in the text of a Markdown note that lead to other notes, and the edits that make them lead to a note's new name (rackmac #767).
;; From the text and the note's path alone: nothing on the disk is looked at.
(require racket/contract/base racket/list racket/path racket/string
         (prefix-in md: "../rackmac-markdown/main.rkt") (only-in "../rackmac-markdown/index.rkt" document-links) "links.rkt")
(provide (contract-out
          ;; from, to: the link in the text. path: the file that it leads to.
          [struct note-link ([from exact-nonnegative-integer?] [to exact-nonnegative-integer?] [path path?] [node any/c])]
          [links-in (-> string? path? (listof note-link?))]
          ;; -> (list from to words), for a link to have this file name in place of the one it has, in the same folder
          [renamed-link (-> string? note-link? string? (list/c exact-nonnegative-integer? exact-nonnegative-integer? string?))]
          [same-file? (-> path? path? boolean?)]               ; by their names, as the system's disks usually compare them
          [wiki-target (-> md:wiki-link? string?)]))           ; as the target of an ordinary link

(struct note-link (from to path node) #:transparent)

(define (same-file? a b) (string=? (file-key a) (file-key b)))
(define (file-key p)
  (define s (string-normalize-nfc (path->string p)))
  (if (memq (system-type) '(macosx windows)) (string-foldcase s) s))

(define (links-in text path)
  (cond
    [(not (regexp-match? #rx"\\]\\(|\\[\\[|\\]:" text)) '()]        ; most notes have none, and need no parse
    [else
     (define doc (md:parse-document text #:extensions md:all-extensions))
     (define (found node from to target)
       (define place (link-place target path))
       (and (eq? (first place) 'path) (note-link from to (second place) node)))
     (filter values
             (append
              (for/list ([l (in-list (document-links doc))])
                (cond [(md:wiki-link? l) (found l (md:inline-start l) (md:inline-end l) (wiki-target l))]
                      [(token-of (md:inline-tokens l) 'link-dest) (found l (md:inline-start l) (md:inline-end l) (md:link-dest l))]
                      [else #f]))            ; an address by itself, or one whose target is in a definition
              (for/list ([d (in-list (definitions-in (md:document-children doc)))]) (found d (md:block-start d) (md:block-end d) (md:link-ref-def-dest d)))))]))
(define (token-of tokens role) (findf (lambda (t) (eq? (md:token-role t) role)) tokens))
(define (definitions-in blocks)
  (append* (for/list ([b (in-list blocks)])
             (cond [(md:link-ref-def? b) (list b)]
                   [(md:block-quote? b) (definitions-in (md:block-quote-children b))]
                   [(md:list-block? b) (definitions-in (md:list-block-children b))]
                   [(md:list-item? b) (definitions-in (md:list-item-children b))]
                   [else '()]))))

(define (wiki-target l)
  (define (escaped s) (string-replace (string-replace s "%" "%25") "#" "%23"))
  (define-values (name heading) (values (string-trim (md:wiki-link-target l)) (md:wiki-link-heading l)))
  (string-append (cond [(string=? name "") ""]
                       [(has-ending? name) (string-append "./" (escaped name))]
                       [else (string-append "./" (escaped name) ".md")])
                 (if heading (string-append "#" (escaped heading)) "")))
(define (has-ending? name) (regexp-match? #rx"(?i:[.](?:md|markdown))$" name))

(define (renamed-link text l name)
  (define node (note-link-node l))
  (cond
    [(md:wiki-link? node) (renamed-wiki text l node name)]
    [else
     (define dest (if (md:inline? node) (token-of (md:inline-tokens node) 'link-dest) (token-of (md:block-tokens node) 'refdef-dest)))
     (define-values (from to) (values (md:token-start dest) (md:token-end dest)))
     (define-values (open written close)      ; <a target in these> keeps them
       (let ([m (regexp-match #rx"^(<?)(.*?)(>?)$" (substring text from to))]) (values (second m) (third m) (fourth m))))
     (define parts (regexp-match #rx"^((?:[^#]*[/\\\\])?)[^#/\\\\]*(#.*)?$" written))
     (list from to (string-append open (second parts) (in-a-target name) (or (third parts) "") close))]))
;; A target in brackets has no place for these.
(define (renamed-wiki text l node name)
  (define target (string-trim (md:wiki-link-target node)))
  (define folder (first (regexp-match #rx"^(?:.*[/\\])?" target)))
  (define stem (if (has-ending? target) name (regexp-replace #rx"(?i:[.]md)$" name "")))
  (define heading (md:wiki-link-heading node))
  (define alias (md:wiki-link-alias node))
  (list (note-link-from l) (note-link-to l)
        (cond
          [(or (regexp-match? #rx"[][#|^]" stem) (not (or (has-ending? stem) (has-ending? name))))        ; [[ ]] adds .md to a name with no ending of a note's
           (format "[~a](~a~a)" (or alias (regexp-replace* #px"[][\\\\`*_<]" stem "\\\\&")) (string-append (in-a-target folder) (in-a-target name)) (if heading (string-append "#" (slug heading)) ""))]
          [else (string-append "[[" folder stem (if heading (string-append "#" heading) "") (if alias (string-append "|" alias) "") "]]")])))
(define (in-a-target name)
  (regexp-replace* #px"[ %#?()<>\"\\\\]" name (lambda (c) (string-append "%" (string-upcase (number->string (char->integer (string-ref c 0)) 16))))))
