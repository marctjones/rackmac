#lang racket/base
;; What kind each difference from Emacs is, and whether our command changed a line that Emacs left alone: racket commands-kinds.rkt OUT
(require racket/list racket/match racket/port racket/string "../parser.rkt" "../edits.rkt")
(define tally (make-hash))
(define (lines s) (regexp-split #rx"\n" s))
(define (no-counts s) (regexp-replace* #px"\\[[0-9]*(?:%|/[0-9]*)\\]" s "[#]"))
(define (no-indent s) (string-join (map (lambda (l) (regexp-replace #px"^[ \t]+" l "")) (lines s)) "\n"))
(define (end s) (string-trim s "\n" #:left? #f #:repeat? #t))
(define shown 0)
(for ([x (in-list (call-with-input-file (vector-ref (current-command-line-arguments) 0) read))])
  (match-define (list file command line theirs) x)
  (define s (string-replace (call-with-input-file file port->string) "\r\n" "\n"))
  (define d (read-document s))
  (define place (for/sum ([l (in-list (take (lines s) line))]) (add1 (string-length l))))
  (define changes ((if (eq? command 'org-toggle-checkbox) toggle-checkbox move-heading-down) d place))
  (define ours (if changes (apply-changes s changes) 'refused))
  (define kind
    (cond [(equal? ours theirs) 'same] [(eq? ours 'refused) 'only-emacs-acts] [(eq? theirs 'refused) 'only-ours-acts]
          [(equal? (end ours) (end theirs)) 'newline-at-the-end]
          [(equal? (no-counts ours) (no-counts theirs)) 'only-counts]
          [(equal? (end (no-indent (no-counts ours))) (end (no-indent (no-counts theirs)))) 'emacs-also-indents-anew]
          [else 'other]))
  (hash-update! tally (list command kind) add1 0)
  ;; lines that we changed and Emacs did not
  (when (and (eq? command 'org-toggle-checkbox) (string? ours) (string? theirs) (= (length (lines s)) (length (lines ours)) (length (lines theirs))))
    (define more (for/list ([a (lines s)] [b (lines ours)] [c (lines theirs)] #:when (and (not (string=? a b)) (string=? a c))) (list a b)))
    (hash-update! tally (if (null? more) 'every-line-we-changed-emacs-changed 'we-changed-more) add1 0)
    (when (and (pair? more) (< shown 6)) (set! shown (add1 shown)) (printf "more: ~a ~a ~s\n" file line more)))
  (when (and (memq kind '(other only-emacs-acts only-ours-acts)) (< shown 16)) (set! shown (add1 shown))
    (printf "~a ~a:~a\n  ~s\n  ~s\n  ~s\n" kind file line s ours theirs)))
(for ([(k v) tally]) (printf "~a ~a\n" v k))
