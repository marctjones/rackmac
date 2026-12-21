#lang racket/base
;; Wiki links, the pure half (#304 wiki-links; docs/PROFESSIONAL-TOOLS-DESIGN.md "Linked notes"):
;; what a `[[Title]]` names, which notes it can reach, which notes `[[` should offer as you type,
;; and how a note's wiki links read once it leaves Rackmac (Word export). No GUI: the picker and
;; the opening are in wiki-open.rkt and wiki-complete.rkt, and the assistant's `[[…]]`
;; (docs/ASSISTANT-DESIGN.md) can call these functions directly.
;;
;; Matching is the Library index's (index.rkt `library-index-resolve-wiki`): a link's target equals
;; a note's title, file name or file name without extension, in any case. Titles change as notes
;; change, so nothing is stored resolved.
(require racket/list racket/string racket/path net/uri-codec
         "index.rkt" "index-facts.rkt" "../../settings.rkt")
(provide wiki-target-name wiki-matches wiki-completions wiki-insert-text rewrite-wiki-links wiki-export-text)

(define-setting wiki-link-export
  #:contract (lambda (v) (and (memq v '(text links)) #t)) #:default 'text
  #:choices '((text . "The words, as plain text") (links . "A relative link to the note's file"))
  #:doc "How [[wiki links]] read in a Word export: as plain words, or as links to the notes' files beside the document."
  #:category "Library")

;; "[[Note#Heading|shown text]]" (or the bare "Note#Heading|shown text") -> "Note".
(define (wiki-target-name target)
  (define inner (let ([m (regexp-match #px"^\\[\\[(.*)\\]\\]$" target)]) (if m (cadr m) target)))
  (string-trim (car (regexp-match #px"^[^#|]*" inner))))

;; The notes `target` names: a list of index-notes (empty: none, more than one: ambiguous).
(define (wiki-matches target #:index [idx (current-library-index)])
  (define name (wiki-target-name target))
  (if (string=? name "") '() (library-index-resolve-wiki name #:index idx)))

(define (note-markdown? n) (markdown-path? (string->path (index-note-path n))))

;; The notes `[[` offers for what has been typed after it: Markdown notes whose title or file name
;; has `typed` in it (any case), those that start with it first, then by title. All of them when
;; nothing is typed yet.
(define (wiki-completions typed #:index [idx (current-library-index)] #:limit [limit 100000])
  (define q (string-foldcase (string-trim typed)))
  (define (rank n)
    (define t (string-foldcase (index-note-title n)))
    (define f (string-foldcase (index-note-name n)))
    (cond [(string=? q "") 2]
          [(or (string-prefix? t q) (string-prefix? f q)) 0]
          [(or (string-contains? t q) (string-contains? f q)) 1]
          [else #f]))
  (define ranked
    (for*/list ([n (in-list (library-index-notes #:index idx))]
                #:when (note-markdown? n)
                [r (in-value (rank n))] #:when r)
      (cons r n)))
  (define sorted (sort ranked < #:key car))
  (map cdr (if (> (length sorted) limit) (take sorted limit) sorted)))

;; What goes between the brackets for note `n`: its title when only that note has it (so the link
;; resolves, with nothing to ask), else its file name without extension, which is unique within a
;; folder. (Two notes with one name in different folders stay ambiguous; following asks.)
(define (wiki-insert-text n #:index [idx (current-library-index)])
  (define title (index-note-title n))
  (if (<= (length (library-index-resolve-wiki title #:index idx)) 1)
      title
      (path->string (path-replace-extension (file-name-from-path (index-note-path n)) #""))))

;; ---- export -------------------------------------------------------------------------------------
;; A Word document has no notes to open, so a wiki link is written as the words a reader sees:
;; `[[Title|shown text]]` -> shown text, `[[Title#Heading]]` and `[[Title]]` -> Title. With the
;; `wiki-link-export` setting on "links" (the old re-plan `wiki-links`: "plain text or relative
;; links (setting)") a link whose note is found becomes `[words](relative/path.md)`; one that is not
;; stays plain words. Code (fenced blocks and `code spans`) is left as written.
(define wiki-rx #px"\\[\\[([^\\[\\]\n|#]+)(?:#([^\\[\\]\n|]*))?(?:\\|([^\\[\\]\n]*))?\\]\\]")

;; The text with every code span and fenced block blanked to same-length filler, so a match in
;; the filler is never a link and positions line up with `text`.
(define (mask-code text)
  (define fenced
    (let loop ([lines (regexp-match* #px"[^\n]*\n|[^\n]+$" text)] [in? #f] [acc '()])
      (cond
        [(null? lines) (apply string-append (reverse acc))]
        [else
         (define l (car lines))
         (define fence? (regexp-match? #px"^ {0,3}(```|~~~)" l))
         (define keep? (or in? fence?))
         (loop (cdr lines) (if fence? (not in?) in?)
               (cons (if keep? (regexp-replace* #px"[^\n]" l "x") l) acc))])))
  (regexp-replace* #px"(`+)[^`\n][^\n]*?\\1(?!`)" fenced (lambda (m . _) (regexp-replace* #px"[^\n]" m "x"))))

(define (rewrite-wiki-links text #:link [link (lambda (name) #f)])
  (define masked (mask-code text))
  (define ms (regexp-match-positions* wiki-rx masked #:match-select values))
  (define out (open-output-string))
  (define end
    (for/fold ([at 0]) ([m (in-list ms)])
      (define all (car m))
      (write-string (substring text at (car all)) out)
      (define (grp i) (and (list-ref m i) (substring text (car (list-ref m i)) (cdr (list-ref m i)))))
      (define alias (grp 3))
      (define shown (if (and alias (not (string=? (string-trim alias) ""))) (string-trim alias) (string-trim (grp 1))))
      (define dest (and (not (string=? shown "")) (link (string-trim (grp 1)))))
      (write-string (cond [(string=? shown "") (substring text (car all) (cdr all))]   ; [[ ]] stays
                          [dest (string-append "[" shown "](" dest ")")]
                          [else shown])
                    out)
      (cdr all)))
  (write-string (substring text end) out)
  (get-output-string out))

;; The text of the note at `note-path` as an export should carry it, per the setting. In "links"
;; mode a target that names one note becomes a path relative to the note's folder.
(define (wiki-export-text text note-path #:index [idx (current-library-index)])
  (cond
    [(and (eq? (setting-ref 'wiki-link-export) 'links) note-path)
     (define-values (dir name d?) (split-path (path->complete-path note-path)))
     (rewrite-wiki-links
      text
      #:link (lambda (name)
               (define ms (wiki-matches name #:index idx))
               (and (= (length ms) 1)
                    (string-join (map uri-encode (map path->string (explode-path (find-relative-path (simplify-path dir) (simplify-path (index-note-path (car ms)))))))
                                 "/"))))]
    [else (rewrite-wiki-links text)]))
