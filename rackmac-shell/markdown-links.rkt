#lang racket/base
;; Links in a note as a person makes them: Insert Link, Remove Link, and the names of notes and headings that are offered after [[.
(provide add-markdown-links!)
(require racket/file racket/list racket/path racket/string
         (only-in "../rally/rally/main.rkt" document-path document-set-ref signal-peek)
         (only-in "../rally/rally/editor.rkt" rope-length rope-ref-string sel-range-from sel-range-to selection-cursor selection-main)
         (except-in "../rackmac-kernel/main.rkt" register! define-command) "markdown-as-shell.rkt" (only-in "../rackmac-kernel/part/text.rkt" document-text)
         (prefix-in md: "../rackmac-markdown/main.rkt") (only-in "../rackmac-markdown/links.rkt" link-at)
         (only-in "../rackmac-markdown/headings.rkt" doc-heading-text document-headings inlines->text)
         (only-in "commands.rkt" edit-document! read-only-document?) (only-in "completing.rkt") "files.rkt" (only-in "folders.rkt" listed-notes) "links.rkt" "menus.rkt" "typed-address.rkt" "workspace.rkt"
         (only-in "markdown-arrivals.rkt" in-parentheses path->target) (only-in "markdown-look-at.rkt" link-in-brackets-at?) "markdown-parse.rkt")

(define here (in-kind 'markdown))
(define (path-of view) (let ([p (signal-peek (document-path (document-set-ref files view)))]) (and p (if (path? p) p (string->path p)))))

;; ---- the notes beside this one, and their headings ----------------------------------------------------

(define note-name #px"^([^.].*)[.](?i:md)$")
;; The names of the notes in the folder of this one, without their ending: those that [[ ]] can name.
(define (notes-beside path)
  (with-handlers ([exn:fail:filesystem? (lambda (_) '())])
    (for*/list ([p (in-list (directory-list (path-only path)))]
                [m (in-value (regexp-match note-name (path->string p)))]
                #:when (and m (not (equal? p (file-name-from-path path))) (nameable? (second m))))
      (second m))))
(define (nameable? s) (not (regexp-match? #rx"[][|#\n]" s)))
(define (headings-of doc) (filter (lambda (s) (and (nameable? s) (not (string=? s "")))) (map doc-heading-text (document-headings doc))))
(define longest-read 2000000)
(define (headings-in-file path)
  (with-handlers ([exn:fail? (lambda (_) '())])
    (if (<= (file-size path) longest-read)
        (headings-of (md:parse-document (string-replace (bytes->string/utf-8 (file->bytes path) #\?) "\r\n" "\n") #:extensions md:all-extensions))
        '())))

;; name -> file, for [[ ]]: the notes beside this one, and those in the added folders, which it finds by their name alone (docs/OUTLINE-FORMAT.md, 7).
(define (notes-to-name path)
  (define others
    (for*/list ([p (in-hash-keys (listed-notes))] [m (in-value (regexp-match note-name (path->string (file-name-from-path p))))]
                #:when (and m (nameable? (second m)) (not (equal? (string->path p) path))))
      (cons (second m) (string->path p))))
  (define beside (for/list ([n (in-list (notes-beside path))]) (cons n (build-path (path-only path) (string-append n ".md")))))
  (remove-duplicates (append beside (sort others < #:key (lambda (o) (length (explode-path (cdr o)))))) string-ci=? #:key car))

;; Those with what was typed, first those that start with it.
(define (matching typed all)
  (define wanted (string-foldcase (string-trim typed #:right? #f)))
  (define-values (first-ones others)
    (partition (lambda (s) (string-prefix? (string-foldcase s) wanted)) (filter (lambda (s) (string-contains? (string-foldcase s) wanted)) all)))
  (define found (append (sort first-ones string-ci<?) (sort others string-ci<?)))
  (take found (min 50 (length found))))

;; [[No offers the notes, [[Prices#Te the headings of that note, and [[#Te those of this one.
(define (names-after view before _text _position)
  (define m (regexp-match-positions #px"\\[\\[([^][|#\n]*)(?:(#)([^][|#\n]*))?$" before))
  (define (part n) (let ([p (list-ref m n)]) (and p (substring before (car p) (cdr p)))))
  (and m
       (let ([path (path-of view)] [name (string-trim (part 1))])
         (define (offered start all) (cons (car (list-ref m start)) (for/list ([s (in-list (matching (part start) all))]) (cons s (string-append s "]]")))))
         (cond
           [(not (part 2)) (and path (offered 1 (map car (notes-to-name path))))]
           [(string=? name "") (let ([record (view-record (signal-peek workspace-signal) view)]) (and record (offered 3 (headings-of (parsed (document-record-value record))))))]
           [else (define note (and path (findf (lambda (n) (string-ci=? (car n) name)) (notes-to-name path))))
                 (and note (offered 3 (headings-in-file (cdr note))))]))))
(define (add-markdown-links!)
(void (register! 'text-completions 'markdown names-after #:scope here))

;; ---- the link at the caret ----------------------------------------------------------------------------

(define (selected ctx)
  (define range (selection-main (or (view-state-selection (view-of (context-workspace ctx) (context-view ctx))) (selection-cursor 0))))
  (values (sel-range-from range) (sel-range-to range)))
(define (in-note? ctx)
  (define record (context-record ctx))
  (and (context-view ctx) record (eq? (document-record-kind record) 'markdown) (not (read-only-document? record))))
(define (link-here ctx)
  (define-values (from to) (selected ctx))
  (define doc (parsed (context-value ctx)))
  (define l (or (link-at doc from) (and (= from to) (> from 0) (link-at doc (sub1 from)))))
  (and l (<= to (md:inline-end l)) l))
(define (token-of l role) (findf (lambda (t) (eq? (md:token-role t) role)) (md:inline-tokens l)))
(define (its-text ctx from to) (rope-ref-string (document-text (context-value ctx)) from to))
;; The words that show for it, with their marks. #f: they are the address itself.
(define (words-of ctx l)
  (define-values (open close) (values (token-of l 'link-open) (token-of l 'link-close)))
  (cond [(and (md:link? l) open close) (its-text ctx (md:token-end open) (md:token-start close))]
        [(md:link? l) #f]
        [else (md:wiki-link-alias l)]))

(define (target-here ctx)
  (define l (link-here ctx))
  (cond [(not l) #f]
        [(md:link? l) (md:link-dest l)]
        [else (string-append (md:wiki-link-target l) (if (md:wiki-link-heading l) (string-append "#" (md:wiki-link-heading l)) ""))]))

;; What was typed, as (list kind target words): a heading of this note, a note beside it, a file there, or an address. words: what shows when none are chosen.
(define (meant typed doc path)
  (define s (string-trim typed))
  (define (same? a) (string-ci=? a s))
  (define folder (and path (path-only path)))
  (define note+heading (regexp-match #px"^([^#]+)#(.+)$" s))
  (define notes (if path (notes-beside path) '()))
  (define (note-of name) (findf (lambda (n) (or (string-ci=? n name) (string-ci=? (string-append n ".md") name))) notes))
  (cond
    [(string=? s "") (raise-user-error "A link needs an address.")]
    [(findf (lambda (h) (or (same? h) (string-ci=? (string-append "#" h) s) (string=? (string-append "#" (slug h)) s))) (headings-of doc)) => (lambda (h) (list 'heading (string-append "#" (slug h)) h))]
    [(note-of s) => (lambda (n) (list 'note n n))]
    [(and note+heading (note-of (second note+heading))) => (lambda (n) (list 'note (string-append n "#" (third note+heading)) n))]
    [(and folder (nameable? s) (not (regexp-match? #rx"[/\\\\:]" s)) (file-exists? (build-path folder s))) (list 'file (path->target (build-path folder s) folder) s)]
    [(regexp-match? #px"\\s" s) (raise-user-error (format "There is no note or heading named \u201C~a\u201D here." s))]
    [else
     (define address (typed-address s))
     (define place (link-place address path))
     (when (eq? (first place) 'refused) (raise-user-error (second place)))
     (list 'web (in-parentheses address) s)]))

(define (plain words) (regexp-replace* #px"[][\\\\`*_<]" words "\\\\&"))
(define (link-text kind target words shown)
  (cond [(and (eq? kind 'note) (not words)) (format "[[~a]]" target)]
        [(eq? kind 'note)
         (define at (regexp-match #rx"^([^#]*)(?:#(.*))?$" target))
         (format "[~a](~a.md~a)" words (path->target (string->path (string-append "/" (second at))) (string->path "/")) (if (third at) (string-append "#" (slug (third at))) ""))]
        [else (format "[~a](~a)" (or words (plain shown)) target)]))

;; On the chosen words, or the word that the caret is in, or on the words of the link that is there.
(define (put-link! ctx typed)
  (define l (link-here ctx))
  (define-values (from to)
    (let-values ([(from to) (selected ctx)])
      (cond [l (values (md:inline-start l) (md:inline-end l))]
            [(< from to) (without-blanks ctx from to)]
            [else (word-around ctx from)])))
  (define words (if l (words-of ctx l) (and (< from to) (its-text ctx from to))))
  (when (and words (regexp-match? #rx"\n[ \t\r]*\n" words)) (raise-user-error "A link cannot go over more than one paragraph."))
  (define path (path-of (context-view ctx)))
  (define-values (kind target shown) (apply values (meant typed (parsed (context-value ctx)) path)))
  (define its-target (and l (md:link? l) (token-of l 'link-dest)))
  (cond
    [(and its-target (not (eq? kind 'note)))         ; its title stays
     (edit-document! ctx (list (list (md:token-start its-target) (md:token-end its-target) target)) #:label "Link")]
    [else
     (define new (link-text kind target words shown))
     (edit-document! ctx (list (list from to new)) #:label "Link")
     (select! ctx (+ from (string-length new)))]))
(define (select! ctx at)
  (define view (context-view ctx))
  (arrange! (view-change view (with-view (view-of (context-workspace ctx) view) #:selection (selection-cursor at)))))

(define (without-blanks ctx from to)
  (define words (its-text ctx from to))
  (define start (+ from (- (string-length words) (string-length (string-trim words #:right? #f)))))
  (values start (max start (- to (- (string-length words) (string-length (string-trim words #:left? #f)))))))
(define (word-around ctx at)
  (define text (document-text (context-value ctx)))
  (define before (rope-ref-string text (max 0 (- at 200)) at))
  (define after (rope-ref-string text at (min (rope-length text) (+ at 200))))
  (define left (string-length (first (regexp-match #px"(?:\\p{L}|\\p{N})*$" before))))
  (define right (string-length (first (regexp-match #px"^(?:\\p{L}|\\p{N})*" after))))
  (if (and (positive? left) (positive? right)) (values (- at left) (+ at right)) (values at at)))

(define (remove-link! ctx)
  (define l (link-here ctx))
  (unless (and l (or (not (md:link? l)) (token-of l 'link-close))) (raise-user-error "There is no link here."))
  (define-values (from to) (values (md:inline-start l) (md:inline-end l)))
  (define words (or (words-of ctx l) (inlines->text (list l))))
  (edit-document! ctx (list (list from to words)) #:label "Remove Link")
  (select! ctx (+ from (string-length words))))

;; ---- the commands -------------------------------------------------------------------------------------

(define-command (insert-link [target string-type #:prompt "Web address, or the name of a note or heading" #:default target-here])
  #:title "Lin&k\u2026" #:help "Makes the selected words a link to a web page, a note beside this one or a heading, or changes the link here."
  #:applies in-note? #:scope here
  (put-link! ctx target))
;; An address that stands alone is a link because it is one, so there is nothing to take off.
(define-command (remove-link)
  #:title "Remo&ve Link" #:help "Makes the link here ordinary words again."
  ;; the menu bar asks at every key, so nothing is parsed for it
  #:applies (lambda (ctx) (and (in-note? ctx) (let-values ([(from _to) (selected ctx)]) (link-in-brackets-at? (context-record ctx) from)))) #:scope here
  (remove-link! ctx))
(void (register! 'menu-item 'insert-link (menu-item 'insert-link 'format 50 10) #:scope here)
      (register! 'menu-item 'remove-link (menu-item 'remove-link 'format 50 15) #:scope here)
      (register! 'key-binding (key-chord "Mod+K") (invocation-template 'insert-link '()) #:scope here)))
