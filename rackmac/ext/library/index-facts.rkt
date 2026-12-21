#lang racket/base
;; What the Library index (#302 lib-index, rackmac/library/index.rkt) stores about one note,
;; extracted from its text in one pass: title, headings, tags, links, tasks, dates and front-matter fields. Pure (no
;; GUI, no database, no file access), so it is tested on strings and the index's worker thread
;; can call it freely.
;;
;; It walks the AST rackmac-markdown already builds (the extension nodes `tag`, `wiki-link`,
;; `date-ref`, `state-keyword`, a list item's `task`, front matter's fields), the way
;; rackmac/document-headings.rkt walks it for headings -- whose `document-headings` and `inlines->text`
;; it reuses. rackmac-markdown's design (§6.2) plans `document-links/tags/tasks/dates` for this;
;; they are not built yet, and the library is another lane, so the walk lives here.
;;
;; Positions: `pos` is a 0-based offset into the note's text as rackmac/fileio.rkt's
;; decode-file returns it (line endings normalized to "\n"), i.e. the text% position of the open
;; note; `line` is 1-based. `context` is that whole source line, for a result list.
(require racket/list racket/string racket/path
         "../../../rackmac-markdown/main.rkt" "../../../rackmac-markdown/headings.rkt"
         (prefix-in o: "../../../rackmac-markdown/outline.rkt"))
(provide (struct-out note-facts)
         (struct-out heading-fact) (struct-out tag-fact) (struct-out link-fact)
         (struct-out task-fact) (struct-out date-fact)
         markdown-path? extract-note-facts extract-note-facts/job plain-note-facts)

;; title: the front matter's `title:`, else the first heading's text, else `fallback-title`.
;; fields: the front matter's fields as rackmac-markdown's reader leaves them, in order: a list of
;; (cons key value), value a string or a list of strings; '() with no front matter, or with YAML
;; beyond that reader (nested maps, multi-line strings).
(struct note-facts (title headings tags links tasks dates fields) #:prefab)
(struct heading-fact (level text pos line) #:prefab)
;; name: without the "#", as written. pos/line #f for a front-matter tag.
(struct tag-fact (name pos line) #:prefab)
;; kind: 'wiki ([[target#heading|alias]]), 'file (a Markdown link to a relative path), or 'url
;; (anything with a scheme, `mailto:`, `#fragment`-only links). target: the wiki target or the
;; link destination as written (decoded). heading: the wiki `#heading` or the link's fragment.
;; resolved: for 'file, the complete path the destination names (relative to the note's folder,
;; fragment dropped, percent-decoded); #f otherwise -- wiki targets resolve at query time, since
;; titles change as other notes change.
(struct link-fact (kind target heading resolved pos line context) #:prefab)
;; A task as the outline grammar reads it (docs/OUTLINE-FORMAT.md; rackmac-markdown/outline.rkt).
;; kind: 'checkbox or 'heading. state: 'open 'in-progress 'done or 'cancelled (the box, or the keyword's
;; group in the workflow that applies). keyword: the workflow keyword on the line, or #f. text: the title
;; as plain text, without its fields. Dates are "YYYY-MM-DD" or #f: due, start, on, done, created. at:
;; "HH:MM" or "HH:MM-HH:MM". priority 1-5 or #f. id: the `^id` without the caret. every: the repeat as
;; written after `every`. warn: days. estimate: minutes. after: the `after` references as written
;; ("^id" or "[[Note#Heading]]"). people, tags: the line's own. inherited-tags, inherited-people: from the
;; front matter and the headings above (decision 12). workflow: the workflow's text. section: the titles
;; of the headings above, joined by " > ". fields: the braces' (key . value) pairs. mismatch?: the box and
;; the keyword disagree. pos: the line's start offset; line: 1-based.
(struct task-fact (kind state keyword text due pos line
                   start on at done created priority id every warn estimate after
                   people tags inherited-tags inherited-people workflow section fields mismatch?)
  #:prefab)
;; date: "YYYY-MM-DD"; keyword: e.g. "due", or #f.
(struct date-fact (date keyword pos line context) #:prefab)

(define (markdown-path? p)
  (and (member (path-get-extension p) '(#".md" #".markdown")) #t))

;; A note that is not Markdown (.txt, .rkt, .py) is indexed by name and full text only.
;; The facts are prefab, so they can come back from the shared worker place (rackmac/worker.rkt, #616): index.rkt
;; runs extract-note-facts/job there, its arguments by position.
(define (extract-note-facts/job text note-path fallback-title)
  (extract-note-facts text note-path fallback-title))

(define (plain-note-facts fallback-title) (note-facts fallback-title '() '() '() '() '() '()))

;; text: the note's text. note-path: its complete path (for resolving relative links). What is a task
;; comes from the note alone (the outline grammar); no setting is read.
(define (extract-note-facts text note-path fallback-title)
  (define doc (parse-document text #:extensions all-extensions))
  (define dir (let-values ([(base name dir?) (split-path note-path)]) (if (path? base) base (current-directory))))
  (define (line-of pos) (let-values ([(l c) (offset->line+col doc (min pos (string-length text)))]) (add1 l)))
  (define (context-of pos)
    (define p (min pos (string-length text)))
    (define s (let loop ([i p]) (if (and (> i 0) (not (char=? (string-ref text (sub1 i)) #\newline))) (loop (sub1 i)) i)))
    (define e (let loop ([i p]) (if (and (< i (string-length text)) (not (char=? (string-ref text i) #\newline))) (loop (add1 i)) i)))
    (string-trim (substring text s e)))

  (define tags '()) (define links '()) (define dates '()) (define tasks '())
  (define (add-tag! t) (set! tags (cons t tags)))

  ;; Inline walk: every tag, link and date under these inlines, however nested.
  (define (walk-inlines xs)
    (for ([x (in-list xs)])
      (define pos (inline-start x))
      (cond
        [(tag? x) (add-tag! (tag-fact (tag-name x) pos (line-of pos)))]
        [(wiki-link? x)
         (set! links (cons (link-fact 'wiki (string-trim (wiki-link-target x)) (wiki-link-heading x) #f
                                      pos (line-of pos) (context-of pos))
                           links))]
        [(link? x)
         (set! links (cons (markdown-link-fact (link-dest x) dir pos (line-of pos) (context-of pos)) links))
         (walk-inlines (link-children x))]
        [(date-ref? x)
         (set! dates (cons (date-fact (date-ref-date x) (date-ref-keyword x) pos (line-of pos) (context-of pos)) dates))]
        [(emph? x) (walk-inlines (emph-children x))]
        [(strong? x) (walk-inlines (strong-children x))]
        [(strike? x) (walk-inlines (strike-children x))]
        [(image? x) (walk-inlines (image-children x))]   ; an image is not a link, but its alt text may tag
        [else (void)])))

    (define (walk-blocks bs)
    (for ([b (in-list bs)])
      (cond
        [(heading? b)
         (define xs (block-inlines b))
         (walk-inlines xs)]
        [(paragraph? b) (walk-inlines (block-inlines b))]
        [(table? b) (for ([c (in-list (append (table-head b) (append* (table-rows b))))])
                      (walk-inlines (block-inlines c)))]
        [(block-quote? b) (walk-blocks (block-quote-children b))]
        [(list-block? b) (walk-blocks (list-block-children b))]
        [(list-item? b) (walk-blocks (list-item-children b))]
        [else (void)])))

  (define blocks (document-blocks doc))
  (walk-blocks blocks)
  (set! tasks (reverse (map outline-task-fact (o:outline-tasks text))))

  (define fields (for/or ([b (in-list blocks)]) (and (front-matter? b) (or (front-matter-fields b) '()))))
  (define (field k) (and fields (for/or ([kv (in-list fields)]) (and (string-ci=? (car kv) k) (cdr kv)))))
  (define fm-tags
    (let ([v (field "tags")])
      (for/list ([t (in-list (cond [(string? v) (string-split v #px"[,\\s]+")] [(list? v) v] [else '()]))]
                 #:unless (string=? (string-trim t) ""))
        (tag-fact (regexp-replace #rx"^#" (string-trim t) "") #f #f))))
  (define headings
    (for/list ([h (in-list (document-headings doc))])
      (heading-fact (doc-heading-level h) (doc-heading-text h) (doc-heading-start h) (line-of (doc-heading-start h)))))
  (define title
    (or (let ([t (field "title")]) (and (string? t) (not (string=? (string-trim t) "")) (string-trim t)))
        (for/or ([h (in-list headings)]) (and (not (string=? (heading-fact-text h) "")) (heading-fact-text h)))
        fallback-title))
  (note-facts title headings
              (append fm-tags (reverse tags))
              (sort (reverse links) < #:key link-fact-pos)
              (sort (reverse tasks) < #:key task-fact-pos)   ; already in order; sort keeps it so
              (sort (reverse dates) < #:key date-fact-pos)
              (for/list ([kv (in-list (or fields '()))]
                         #:when (and (string? (car kv)) (or (string? (cdr kv)) (and (list? (cdr kv)) (andmap string? (cdr kv))))))
                kv)))

;; One task of the outline grammar as the index stores it.
(define (outline-task-fact i)
  (define l (o:outline-item-item i))
  (define wf (o:outline-item-workflow i))
  (define (v name) (o:item-line-field-value l name))
  (define (all name) (map o:field-value (o:item-line-fields-named l name)))
  (define (text-after name) (let ([x (v name)]) (and x (substring (o:field->text name x) (add1 (string-length (symbol->string name)))))))
  (task-fact (o:item-line-form l) (o:item-line-kind l wf) (o:item-line-keyword l)
             (title->text (o:item-line-title-text l)) (v 'due) (o:outline-item-pos i) (o:outline-item-line i)
             (v 'start) (v 'on) (v 'at) (v 'done) (v 'created) (v 'priority) (v 'id)
             (text-after 'every) (let ([w (v 'warn)]) (and w (o:duration-days w)))
             (let ([e (v 'estimate)]) (and e (o:duration-minutes e)))
             (for/list ([r (in-list (all 'after))]) (substring (o:field->text 'after r) 6))
             (all 'person) (all 'tag) (o:outline-item-tags i) (o:outline-item-people i)
             (o:workflow->string wf) (string-join (o:outline-item-sections i) " > ")
             (let ([b (o:item-line-braces l)]) (if b (o:braces-pairs b) '()))
             (o:item-line-mismatch? l wf)))

;; A title's Markdown as plain text (`call **Ann**` reads "call Ann").
(define (title->text s)
  (define kids (document-children (parse-document s #:extensions all-extensions)))
  (if (and (pair? kids) (paragraph? (car kids)))
      (string-normalize-spaces (inlines->text (block-inlines (car kids))))
      s))

;; A Markdown link: a URL (has a scheme, or is only a #fragment) or a file relative to the note.
(define (markdown-link-fact dest dir pos line context)
  (define d (string-trim dest))
  (cond
    [(or (regexp-match? #px"^[A-Za-z][A-Za-z0-9+.-]*:" d) (regexp-match? #rx"^#" d) (string=? d ""))
     (link-fact 'url d #f #f pos line context)]
    [else
     (define m (regexp-match #rx"^([^#]*)(?:#(.*))?$" d))
     (define file-part (percent-decode (cadr m)))
     (define frag (caddr m))
     (define resolved
       (with-handlers ([exn:fail? (lambda (e) #f)])
         (path->string (simplify-path (path->complete-path (string->path file-part) dir) #f))))
     (link-fact 'file d frag resolved pos line context)]))

(define (percent-decode s)
  (with-handlers ([exn:fail? (lambda (e) s)])
    (define bs
      (let loop ([i 0] [acc '()])
        (cond
          [(>= i (string-length s)) (apply bytes-append (reverse acc))]
          [(and (char=? (string-ref s i) #\%) (<= (+ i 3) (string-length s))
                (string->number (substring s (add1 i) (+ i 3)) 16))
           => (lambda (n) (loop (+ i 3) (cons (bytes n) acc)))]
          [else (loop (add1 i) (cons (string->bytes/utf-8 (string (string-ref s i))) acc))])))
    (bytes->string/utf-8 bs)))
