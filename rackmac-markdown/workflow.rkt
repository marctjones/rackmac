#lang racket/base
;; A note's workflow (docs/OUTLINE-FORMAT.md, decision 3): four groups of upper-case keywords in fixed
;; order, `open | in progress | done | cancelled`, written in front matter as
;; `workflow: TODO WAITING | DOING REVIEW | DONE FILED | CANCELLED`. A note without one (or with one
;; that does not read) has `builtin-workflow`. The block parser takes a note's heading keywords from
;; here, so which words are states is part of the note, never a setting (#762); outline.rkt
;; re-exports all of this. Pure and GUI-free: Racket's base libraries only.
(require racket/contract/base racket/list racket/string)

;; `open` and `done` hold at least one keyword; no keyword is in two groups.
(struct workflow (open in-progress done cancelled) #:transparent)
;; kind: 'open 'in-progress 'done 'cancelled
(define kind/c (or/c 'open 'in-progress 'done 'cancelled))

(provide
 (struct-out workflow) kind/c
 (contract-out
  [builtin-workflow workflow?]
  [parse-workflow (-> string? (or/c workflow? #f))]
  [workflow->string (-> workflow? string?)]
  [workflow-keywords (-> workflow? (listof string?))]
  [workflow-group (-> workflow? kind/c (listof string?))]
  [workflow-kind (-> workflow? string? (or/c kind/c #f))]
  [workflow-first (-> workflow? kind/c (or/c string? #f))]
  [note-workflow (-> (listof (cons/c string? any/c)) workflow?)]))

(define builtin-workflow (workflow '("TODO") '("DOING") '("DONE") '("CANCELLED")))

(define keyword-rx #px"^[A-Z][A-Z0-9_-]*$")

;; "TODO WAITING | DOING | DONE | CANCELLED": four groups separated by `|`, each a run of upper-case
;; keywords; open and done hold one at least, no keyword twice. Anything else: #f.
(define (parse-workflow s)
  (define groups (map (lambda (g) (string-split (string-trim g))) (string-split s "|" #:trim? #f)))
  (define all (append* groups))
  (and (= (length groups) 4)
       (andmap (lambda (k) (regexp-match? keyword-rx k)) all)
       (not (check-duplicates all))
       (pair? (first groups)) (pair? (third groups))
       (apply workflow groups)))

(define (workflow->string w)
  (string-join (map (lambda (g) (string-join g " "))
                    (list (workflow-open w) (workflow-in-progress w) (workflow-done w) (workflow-cancelled w)))
               " | "))

(define (workflow-keywords w)
  (append (workflow-open w) (workflow-in-progress w) (workflow-done w) (workflow-cancelled w)))

(define (workflow-group w kind)
  (case kind
    [(open) (workflow-open w)] [(in-progress) (workflow-in-progress w)]
    [(done) (workflow-done w)] [(cancelled) (workflow-cancelled w)]))

(define (workflow-kind w k)
  (for/first ([kind (in-list '(open in-progress done cancelled))] #:when (member k (workflow-group w kind)))
    kind))

;; The first keyword of a kind: the one a state change writes.
(define (workflow-first w kind)
  (define g (workflow-group w kind))
  (and (pair? g) (car g)))

;; The note's workflow from its front matter fields: `workflow:` when it reads, else the built-in one.
(define (note-workflow fields)
  (define v (let ([p (assoc "workflow" fields)]) (and p (cdr p))))
  (or (and (string? v) (parse-workflow v)) builtin-workflow))

(module+ test
  (require rackunit)
  (check-equal? (parse-workflow "TODO WAITING | DOING | DONE | CANCELLED")
                (workflow '("TODO" "WAITING") '("DOING") '("DONE") '("CANCELLED")))
  (check-false (parse-workflow "TODO | DONE") "four groups")
  (check-false (parse-workflow "TODO | | | X") "done holds one")
  (check-false (parse-workflow "TODO | todo | DONE |") "upper case only")
  (check-equal? (workflow-keywords builtin-workflow) '("TODO" "DOING" "DONE" "CANCELLED"))
  (check-equal? (workflow-kind builtin-workflow "DOING") 'in-progress)
  (check-equal? (note-workflow '(("workflow" . "A | | B |"))) (workflow '("A") '() '("B") '()))
  (check-equal? (note-workflow '(("workflow" . "nonsense"))) builtin-workflow)
  (check-equal? (workflow->string builtin-workflow) "TODO | DOING | DONE | CANCELLED"))
