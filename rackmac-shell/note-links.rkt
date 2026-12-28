#lang racket/base
;; The links in the text of a Markdown note that lead to other notes, and the edits that make them lead to a note's new name (rackmac #767).
;; From the text and the note's path alone: nothing on the disk is looked at.
(require racket/contract/base racket/list racket/path racket/string
         (prefix-in md: "../rackmac-markdown/main.rkt") (only-in "../rackmac-markdown/index.rkt" document-images document-links) "links.rkt")
(provide (contract-out
          ;; from, to: the link in the text. path: the file that it leads to, or #f for a heading of the note itself, by its name alone.
          [struct note-link ([from exact-nonnegative-integer?] [to exact-nonnegative-integer?] [path (or/c #f path?)] [heading (or/c #f string?)] [node any/c])]
          [links-in (-> string? (or/c #f path?) (listof note-link?))]            ; the note's file, if it has one
          ;; Which note a link means (docs/OUTLINE-FORMAT.md, 7): the file it names; or the note beside that had the name before; and for [[Name]] with no folder
          ;; the note of that name in any folder, with the shortest path, or else one that had the name.
          [make-note-index (-> (listof (cons/c path? (listof string?))) note-index?)]        ; each note's file, and its old names
          [note-index? (-> any/c boolean?)]
          [note-at (-> note-index? path? boolean? (or/c #f path?))]         ; anywhere?: whether any folder will do
          [link-note (-> note-index? note-link? (or/c #f path?))]
          ;; The edits in a note's text that keep its links right when files get other names or places. own: the note's file before. moved: a file before -> after.
          [link-edits (-> note-index? note-index? string? path? (listof note-link?) (-> path? path?) (listof (list/c exact-nonnegative-integer? exact-nonnegative-integer? string?)))]
          [aliases-in (-> string? (listof string?))]           ; the names that a note had before
          [alias-edit (-> string? string? string? (or/c #f (list/c exact-nonnegative-integer? exact-nonnegative-integer? string?)))]     ; the text, the old name, the new
          ;; -> (list from to words), for a link to lead to a heading with these words in place of the one it has
          [link-to-heading (-> string? note-link? string? (list/c exact-nonnegative-integer? exact-nonnegative-integer? string?))]
          ;; -> (list from to words), for a link to have this file name in place of the one it has, in the same folder
          [renamed-link (-> string? note-link? string? (list/c exact-nonnegative-integer? exact-nonnegative-integer? string?))]
          ;; -> (list from to words), for a link to lead to this note from the note `own`, with the heading and the words that it has
          [link-to-note (-> note-index? string? note-link? path? path? (list/c exact-nonnegative-integer? exact-nonnegative-integer? string?))]
          [file-key (-> path? string?)]                        ; the same for the same file
          [same-file? (-> path? path? boolean?)]               ; by their names, as the system's disks usually compare them
          [wiki-target (-> md:wiki-link? string?)]))           ; as the target of an ordinary link

(struct note-link (from to path heading node) #:transparent)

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
       (case (first place)
         [(path) (note-link from to (second place) (third place) node)]
         [(heading) (note-link from to #f (second place) node)]
         [else #f]))
     (filter values
             (append
              (for/list ([l (in-list (document-links doc))])
                (cond [(md:wiki-link? l) (found l (md:inline-start l) (md:inline-end l) (wiki-target l))]
                      [(token-of (md:inline-tokens l) 'link-dest) (found l (md:inline-start l) (md:inline-end l) (md:link-dest l))]
                      [else #f]))            ; an address by itself, or one whose target is in a definition
              (for/list ([i (in-list (document-images doc))] #:when (token-of (md:inline-tokens i) 'link-dest)) (found i (md:inline-start i) (md:inline-end i) (md:image-dest i)))
              (for/list ([d (in-list (definitions-in (md:document-children doc)))]) (found d (md:block-start d) (md:block-end d) (md:link-ref-def-dest d)))))]))
;; ---- which note is meant --------------------------------------------------------------------------------

;; by-file: key of a path -> path. names, had: key of a name -> paths, the best first.
(struct note-index (by-file names had))
(define (make-note-index notes)
  (define in-order (sort (map car notes) (lambda (a b) (let ([x (length (explode-path a))] [y (length (explode-path b))]) (or (< x y) (and (= x y) (path<? a b)))))))
  (define aliases (for/hash ([n (in-list notes)]) (values (car n) (cdr n))))
  (define (gathered names-of)
    (for*/fold ([h (hash)] #:result (for/hash ([(k v) (in-hash h)]) (values k (reverse v)))) ([p (in-list in-order)] [name (in-list (names-of p))])
      (hash-update h (name-key name) (lambda (l) (cons p l)) '())))
  (note-index (for/hash ([p (in-list in-order)]) (values (file-key p) p))
              (gathered (lambda (p) (if (has-ending? (path->string p)) (list (stem-of p)) '())))
              (gathered (lambda (p) (hash-ref aliases p)))))
(define (stem-of p) (path->string (path-replace-extension (file-name-from-path p) #"")))
(define (name-key s) (string-foldcase (string-normalize-nfc s)))
(define (note-at index path anywhere?)
  (define name (and (file-name-from-path path) (name-key (stem-of path))))
  (define (from table) (hash-ref table name '()))
  (define (beside? p) (same-file? (path-only p) (path-only path)))
  (or (hash-ref (note-index-by-file index) (file-key path) #f)
      (and name (has-ending? (path->string path))
           (or (findf beside? (from (note-index-had index)))
               (and anywhere? (let ([all (append (from (note-index-names index)) (from (note-index-had index)))]) (and (pair? all) (first all))))))))
(define (link-note index l) (and (note-link-path l) (note-at index (note-link-path l) (bare? (note-link-node l)))))
(define (bare? node) (and (md:wiki-link? node) (not (regexp-match? #rx"[/\\]" (md:wiki-link-target node)))))

(define (link-edits before after text own links moved)
  (define its (moved own))
  (define (leads-to index l) (or (link-note index l) (note-link-path l)))
  (define (after-move l) (let ([place (link-place (target-of (note-link-node l)) its)]) (and (eq? (first place) 'path) (struct-copy note-link l [path (second place)]))))
  (define (right? l goal) (and l (same-file? (leads-to after l) goal)))
  (define (lost-name? l) (and (md:wiki-link? (note-link-node l)) (not (link-note before l))))      ; a name that no note has says no more than itself
  (for*/list ([l (in-list links)] #:when (and (note-link-path l) (not (lost-name? l)))
              [goal (in-value (moved (leads-to before l)))]
              #:unless (right? (after-move l) goal))
    (define node (note-link-node l))
    (define (tried e)
      (define again (links-in (if (md:wiki-link? node) (third e) (string-append "[x](" (third e) ")")) its))
      (and (pair? again) (right? (first again) goal) e))
    (or (tried (renamed-link text l (path->string (file-name-from-path goal))))
        (relocated-link text l (relative goal its)))))
(define (link-to-note index text l goal own)
  (define node (note-link-node l))
  (define (by-name) (wiki-to l node "" (path->string (file-name-from-path goal))))
  (define (right? e) (let ([again (links-in (third e) own)]) (and (pair? again) (let ([to (link-note index (first again))]) (and to (same-file? to goal))))))
  (define named (and (md:wiki-link? node) (by-name)))
  (if (and named (right? named)) named (relocated-link text l (relative goal own))))
(define (relative goal from)
  (define way (path->string (find-relative-path (path-only from) goal)))
  (if (eq? (system-type) 'windows) (string-replace way "\\" "/") way))
(define (target-of node)
  (cond [(md:wiki-link? node) (wiki-target node)] [(md:link? node) (md:link-dest node)] [(md:image? node) (md:image-dest node)] [else (md:link-ref-def-dest node)]))
;; way: from the note's folder, with /.
(define (relocated-link text l way)
  (define node (note-link-node l))
  (define parts (regexp-match #rx"^(.*/)?([^/]*)$" way))
  (cond
    [(md:wiki-link? node) (wiki-to l node (or (second parts) "") (third parts))]
    [else
     (define-values (from to) (dest-of node))
     (define written (substring text from to))
     (list from to (string-append (in-a-target way) (let ([m (regexp-match #rx"#[^>]*" written)]) (if m (first m) ""))))]))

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
    [(md:wiki-link? node) (wiki-to l node (first (regexp-match #rx"^(?:.*[/\\])?" (string-trim (md:wiki-link-target node)))) name)]
    [else
     (define-values (from to) (dest-of node))
     (define-values (open written close)      ; <a target in these> keeps them
       (let ([m (regexp-match #rx"^(<?)(.*?)(>?)$" (substring text from to))]) (values (second m) (third m) (fourth m))))
     (define parts (regexp-match #rx"^((?:[^#]*[/\\\\])?)[^#/\\\\]*(#.*)?$" written))
     (list from to (string-append open (second parts) (in-a-target name) (or (third parts) "") close))]))
(define (dest-of node)
  (define dest (if (md:inline? node) (token-of (md:inline-tokens node) 'link-dest) (token-of (md:block-tokens node) 'refdef-dest)))
  (values (md:token-start dest) (md:token-end dest)))
(define (link-to-heading text l words)
  (define node (note-link-node l))
  (cond
    [(md:wiki-link? node)
     (define alias (md:wiki-link-alias node))
     (list (note-link-from l) (note-link-to l)
           (string-append "[[" (md:wiki-link-target node) "#" (if (regexp-match? #rx"[][|#]" words) (slug words) words) (if alias (string-append "|" alias) "") "]]"))]
    [else
     (define-values (from to) (dest-of node))
     (list from to (regexp-replace #rx"#[^>]*" (substring text from to) (string-append "#" (slug words))))]))

;; ---- the names a note had -------------------------------------------------------------------------------

(define (front text) (if (regexp-match? #px"^---[ \t\r]*\n(?:[^\0]*\n)?aliases[ \t]*:" text) (findf md:front-matter? (md:document-children (md:parse-document text #:extensions md:all-extensions))) #f))
(define (named f) (let ([v (cdr (or (assoc "aliases" (md:front-matter-fields f)) '(#f)))]) (if (string? v) (if (string=? v "") '() (list v)) v)))
(define (aliases-in text) (let ([f (front text)]) (if f (named f) '())))
;; #f when nothing has to change, or when what is there cannot be read, and would be lost.
(define (alias-edit text old new)
  (define f (front text))
  (define has (if f (named f) '()))
  (define wanted (append (remove* (list new) has string-ci=?) (if (member old has string-ci=?) '() (list old))))
  (and (not (equal? has wanted))
       (not (and f (member "aliases" (md:front-matter-skipped f))))
       (let ([e (md:front-matter-list-edit text "aliases" wanted)]) (list (md:edit-start e) (md:edit-end e) (md:edit-text e)))))

;; To the file of this name in this folder, which ends in / or is "". A target in brackets has no place for some characters.
(define (wiki-to l node folder name)
  (define target (string-trim (md:wiki-link-target node)))
  (define stem (if (has-ending? target) name (regexp-replace #rx"(?i:[.]md)$" name "")))
  (define heading (md:wiki-link-heading node))
  (define alias (md:wiki-link-alias node))
  (list (note-link-from l) (note-link-to l)
        (cond
          [(or (regexp-match? #rx"[][#|^]" (string-append folder stem)) (not (or (has-ending? stem) (has-ending? name))))        ; [[ ]] adds .md to a name with no ending of a note's
           (format "[~a](~a~a)" (or alias (regexp-replace* #px"[][\\\\`*_<]" stem "\\\\&")) (string-append (in-a-target folder) (in-a-target name)) (if heading (string-append "#" (slug heading)) ""))]
          [else (string-append "[[" folder stem (if heading (string-append "#" heading) "") (if alias (string-append "|" alias) "") "]]")])))
(define (in-a-target name)
  (regexp-replace* #px"[ %#?()<>\"\\\\]" name (lambda (c) (string-append "%" (string-upcase (number->string (char->integer (string-ref c 0)) 16))))))
