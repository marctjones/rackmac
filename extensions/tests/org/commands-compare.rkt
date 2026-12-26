#lang racket/base
;; Our commands beside what Emacs made of the same (commands.el): racket commands-compare.rkt [-v N] OUT
;; Differences that are meant are told apart: a newline at the end of a file, which Emacs adds; and counts in square brackets.
(require racket/list racket/match racket/port racket/string "parser.rkt" "edits.rkt" "lists.rkt" "tables.rkt" "dates.rkt")
(define ours
  (hasheq 'next-state (lambda (d p) (change-state d p (next-state d p) "2026-12-25" "10:30"))
          'priority-a (lambda (d p) (set-priority d p "A")) 'priority-none (lambda (d p) (set-priority d p #f))
          'tags (lambda (d p) (set-tags d p '("one" "two"))) 'no-tags (lambda (d p) (set-tags d p '()))
          'move-down move-heading-down 'move-up move-heading-up 'demote demote-heading 'promote promote-heading 'tick toggle-checkbox 'indent indent-item 'outdent outdent-item
          'scheduled (lambda (d p) (set-planning d p "SCHEDULED" "2026-04-05")) 'not-scheduled (lambda (d p) (set-planning d p "SCHEDULED" #f))
          'deadline (lambda (d p) (set-planning d p "DEADLINE" "2026-04-05"))
          'done (lambda (d p) (change-state d p (let ([its (settings-states (org-text-settings d))] [old (cadr (node-facts (heading-at d p)))])
                                                 (car (cadr (or (findf (lambda (q) (member old (append* q))) its) (car its))))) "2026-12-25" "10:30"))
          'align align-table 'row-above (insert-row #t) 'row-gone delete-row 'column-left (insert-column #t) 'column-gone delete-column))
;; The items of all lists: which is in which, their numbers and first words.
(define (structure s)
  (define (of n)
    (append* (for/list ([c (in-list (node-children n))])
               (if (eq? (node-type c) 'item)
                   (list (cons (string-normalize-spaces (car (regexp-match #rx"^[^\n]*" s (node-begin c)))) (of c)))
                   (of c)))))
  (of (org-text-tree (read-document s))))
(define (lines s) (regexp-split #rx"\n" s))
(define (no-counts s) (regexp-replace* #px"\\[[0-9]*(?:%|/[0-9]*)\\]" s "[#]"))
(define (no-end s) (string-trim s "\n" #:left? #f #:repeat? #t))
(define-values (shown out)
  (match (vector->list (current-command-line-arguments)) [(list "-v" n out) (values (string->number n) out)] [(list out) (values 0 out)]))
(define tally (make-hash))
(define left (make-hasheq))
(for ([x (in-list (call-with-input-file out read))])
  (match-define (list file command line theirs) x)
  (define s (string-replace (call-with-input-file file port->string) "\r\n" "\n"))
  (define d (read-document s))
  (define place (for/sum ([l (in-list (take (lines s) line))]) (add1 (string-length l))))
  (define found ((hash-ref ours command) d place))
  (define changes (cond [(moved? found) (moved-changes found)] [(string? found) #f] [else found]))
  (define mine (if changes (apply-changes s changes) 'refused))
  (define (no-spaces s) (regexp-replace* #px"[ \t]+" (regexp-replace* #px"(?m:[ \t]+$)" s "") " "))
  (define kind
    (cond [(equal? mine theirs) "same"] [(and (equal? mine s) (eq? theirs 'refused)) "same"] [(eq? mine 'refused) "only Emacs acts"] [(eq? theirs 'refused) "only ours acts"]
          [(equal? (no-end mine) (no-end theirs)) "newline at the end"]
          [(equal? (no-end (no-counts mine)) (no-end (no-counts theirs))) "counts"]
          [(equal? (no-end (no-spaces mine)) (no-end (no-spaces theirs))) "spaces"]
          [(and (memq command '(indent outdent)) (equal? (structure (no-counts mine)) (structure (no-counts theirs)))) "same structure"]
          [else "other"]))
  (hash-update! tally (cons command kind) add1 0)
  (when (and (member kind '("other" "only Emacs acts" "only ours acts")) (< (hash-ref left command 0) shown))
    (hash-update! left command add1 0)
    (define-values (_b name _d) (split-path file))
    (printf "~a ~a:~a ~a\n" kind name (add1 line) command)
    (define (some s) (if (string? s) (lines s) '()))
    (define before (list-ref (lines s) line))
    (printf "    was ~s\n" before)
    (for/first ([a (in-sequences (some mine) (in-cycle '(#f)))] [b (in-sequences (some theirs) (in-cycle '(#f)))] [_ (in-range (max (length (some mine)) (length (some theirs))))] #:unless (equal? a b))
      (printf "    ours ~s\n    Emacs ~s\n" a b))))
(for ([k (in-list (sort (hash-keys tally) string<? #:key (lambda (k) (format "~a" k))))]) (printf "~a ~a: ~a\n" (car k) (cdr k) (hash-ref tally k)))
