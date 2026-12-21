#lang racket/base
;; Search Library, the part with no window (#306 lib-search; the old UI design §2.1 and §7.3 (git history)): one
;; query over every note in the Library -- words and "phrases" through the index's full-text
;; search, narrowed by `tag:`/`#tag`, `folder:`, `due:` and `TODO`/`DONE`, the same language as
;; Saved Searches (rackmac/saved-searches.rkt `parse-query`) -- answered as the notes that match,
;; best first, each with the lines that matched. The assistant's `search_library` tool
;; (docs/ASSISTANT-DESIGN.md) calls `search-library` directly.
;;
;; Two steps, so the first is fast on thousands of notes: `search-library` asks the index only
;; (paths and titles, ranked), and `result-matches` reads the lines of one note when a window is
;; about to show it. Words that match are found in the note's own text, so a line is whatever
;; the person would see, and `pos` is where Enter puts the caret.
(require racket/list racket/string racket/file
         "index.rkt" "saved-searches.rkt" "../../fileio.rkt"
         (only-in "../../../rackmac-markdown/outline.rkt" parse-item-line item-line-prefix))
(provide (struct-out search-result) (struct-out search-match)
         search-library result-matches query-words search-query-problem)

;; A matching note. path: a complete path string.
(struct search-result (path title) #:transparent)
;; One line that matched: line is 1-based, pos the 0-based offset of the first match on it,
;; len that match's length, text the line trimmed. Tasks that matched `due:` come the same way.
(struct search-match (line pos len text) #:transparent)

;; The words and phrases of a query, as plain strings.
(define (query-words q)
  (for/list ([t (in-list (parse-query q))] #:when (eq? (query-term-kind t) 'text))
    (query-term-value t)))

(define (search-query-problem q) (query-problem q))

;; The notes matching every term of `q`: with words, best match first (full-text rank); without,
;; by title (ranked by the first word or phrase). A query Rackmac does not understand, or an empty one, matches nothing.
(define (search-library q #:index [idx (current-library-index)] #:limit [limit 200])
  (cond
    [(or (string=? (string-trim q) "") (query-problem q)) '()]
    [else
     (define ranked (run-query q #:index idx #:ranked? #t))
     (for/list ([p (in-list (if (> (length ranked) limit) (take ranked limit) ranked))])
       (define n (library-index-note p #:index idx))
       (search-result p (if n (index-note-title n) p)))]))

;; The lines of `r`'s note that match, at most `limit`: a line with any of the query's words
;; (any case), else -- for a query of tags and dates -- the task lines that matched `due:`.
(define (result-matches r q #:index [idx (current-library-index)] #:limit [limit 5])
  (define words (query-words q))
  (define text (with-handlers ([exn:fail? (lambda (e) "")])
                 ;; as the index and an open note read it, so `pos` is a buffer position (CRLF files too)
                 (let-values ([(t enc eol note) (decode-file (file->bytes (search-result-path r)))]) t)))
  (cond
    [(pair? words)
     (define rx (regexp (string-append "(?i:" (string-join (map regexp-quote (map (lambda (w) (string-trim w "\"")) words)) "|") ")")))
     (let loop ([start 0] [line 1] [acc '()])
       (cond
         [(or (>= start (string-length text)) (= (length acc) limit)) (reverse acc)]
         [else
          (define nl (or (for/first ([i (in-range start (string-length text))] #:when (char=? (string-ref text i) #\newline)) i)
                         (string-length text)))
          (define m (regexp-match-positions rx text start nl))
          (loop (add1 nl) (add1 line)
                (if m
                    (cons (search-match line (caar m) (- (cdar m) (caar m)) (string-trim (substring text start nl))) acc)
                    acc))]))]
    [else
     ;; each task's line as written, less its marker and box (`- [ ] `, `## `): the title with its fields,
     ;; so the due date that matched shows (the index's task text is the title alone)
     (for/list ([t (in-list (library-index-tasks #:path (search-result-path r) #:state 'open #:due? #t #:index idx))]
                [_ (in-range limit)])
       (define pos (index-task-pos t))
       (define line (if (<= pos (string-length text))
                        (car (regexp-match #rx"^[^\r\n]*" text pos))
                        (index-task-text t)))
       (define shown (string-trim (substring line (string-length (item-line-prefix (parse-item-line line))))))
       (search-match (index-task-line t) pos 0 shown))]))
