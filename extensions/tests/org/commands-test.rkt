#lang racket/base
;; Commands, at every place of every file where they apply: nothing changes but the lines they are about, the text
;; reads as it should afterwards, and undoing gives the file back.
(require racket/file racket/list racket/port racket/runtime-path racket/string rackunit "parser.rkt" "edits.rkt" "lists.rkt" "tables.rkt" "dates.rkt")
(define-runtime-path files "files")
(define (lines s) (regexp-split #rx"(?<=\n)" s))
;; The numbers of the lines [a, b) of s that hold the places from i to j.
(define (line-of s i) (for/sum ([c (in-string s 0 (min i (string-length s)))]) (if (char=? c #\newline) 1 0)))
(define (undo s changes)               ; the changes that lead back
  (for/fold ([l '()] [by 0] #:result (reverse l)) ([c (in-list changes)])
    (values (cons (list (+ by (car c)) (+ by (car c) (string-length (caddr c))) (substring s (car c) (cadr c))) l) (+ by (- (string-length (caddr c)) (- (cadr c) (car c)))))))
(define (check-same-outside what s after wanted)          ; wanted: numbers of lines that may differ; the count stays
  (define a (lines s)) (define b (lines after))
  (check-equal? (length a) (length b) what)
  (for ([x (in-list a)] [y (in-list b)] [k (in-naturals)] #:unless (memv k wanted)) (check-equal? y x (format "~a, line ~a" what k))))
;; What a command answers, as changes, or #f where it does not apply or says why not.
(define (changes-in answer) (cond [(moved? answer) (moved-changes answer)] [(string? answer) #f] [else answer]))
;; A text without what ticking may change: the boxes and the counts of them.
(define (without-boxes s) (regexp-replace* #px"\\[(?:[ Xx-]|\\d*/\\d*|\\d*%)\\]" s "[]"))
(define (box-in line) (cond [(regexp-match #px"\\[([ Xx-])\\]" line) => cadr] [else #f]))
;; Does the entry that starts at i, up to the next heading, have a date that repeats?
(define (repeats? s i)
  (define end (cond [(regexp-match-positions #px"\n[*]+ " s i) => caar] [else (string-length s)]))
  (regexp-match? #px"<\\d{4}-\\d\\d-\\d\\d[^>\n]*[+][1-9]\\d*[hdwmy]" s i end))
(define-values (states moves boxes cells) (values 0 0 0 0))

(for ([f (in-list (append (directory-list files #:build? #t)
                          (let ([more (getenv "MORE")]) (if more (find-files (lambda (p) (regexp-match? #rx"[.]org$" (path->string p))) more) '()))))])
  (define-values (_b name _d) (split-path f))
  (test-case (path->string name)
    (define s (call-with-input-file f port->string))
    (define d (read-document s))
    (define (changed changes) (define after (apply-changes s changes)) (check-equal? (apply-changes after (undo s changes)) s "undone") after)
    (define headings (headings-of d))
    (for ([h (in-list (take headings (min 60 (length headings))))])
      (define c (change-state d (node-begin h) (next-state d (node-begin h)) "2026-12-25" "10:30"))
      (define after (changed c))
      (set! states (add1 states))
      (define words (let ([all (map append* (settings-states (org-text-settings d)))] [old (cadr (node-facts h))]) (or (and old (findf (lambda (l) (member old l)) all)) (car all))))
      (define h2 (findf (lambda (x) (= (node-begin x) (node-begin h))) (headings-of (read-document after))))
      (define old (cadr (node-facts h)))
      (define wanted (if old (let ([r (cdr (member old words))]) (and (pair? r) (car r))) (car words)))
      (define again? (and wanted (member wanted (settings-done (org-text-settings d))) (repeats? s (node-begin h))))
      (cond
        [again?
         (check-false (member (cadr (node-facts h2)) (settings-done (org-text-settings d))) "a task that repeats is open again")
         (check-true (string-contains? after ":LAST_REPEAT: [2026-12-25 Fri 10:30]"))]
        [else (check-same-outside "state" s after (list (line-of s (node-begin h))))])
      ;; Without its state, what followed it can be read as one ("TODO DONE x").
      (unless (or again? (and (not wanted) (cadr (node-facts h2)))) (check-equal? (cadr (node-facts h2)) wanted))
      (define m (changes-in (move-heading-down d (node-begin h))))
      (when m
        (set! moves (add1 moves))
        (define after (changed m))
        (define (all t) (sort (filter (lambda (l) (not (string=? l ""))) (map (lambda (l) (string-trim l #px"\r?\n" #:left? #f)) (lines t))) string<?))
        (check-equal? (all after) (all s) "the same lines")
        (check-equal? (substring after 0 (node-begin h)) (substring s 0 (node-begin h)))
        (check-equal? (length (headings-of (read-document after))) (length headings))))
    (define tree (org-text-tree d))
    (for ([i (in-list (nodes-of tree 'item))])
      (define c (changes-in (toggle-checkbox d (node-begin i))))
      (when c
        (set! boxes (add1 boxes))
        (define after (changed c))
        (check-equal? (without-boxes after) (without-boxes s) "only boxes and their counts change")
        (define line (line-of s (node-begin i)))
        (check-equal? (box-in (list-ref (lines after) line)) (if (member (box-in (list-ref (lines s) line)) '("X")) " " "X"))   ; [x] becomes [X], as in Emacs
        (define place (for/sum ([l (in-list (take (lines after) (line-of s (node-begin i))))]) (string-length l)))
        (define c2 (toggle-checkbox (read-document after) place))
        (check-true (and c2 #t))))
    (define all-cells (nodes-of tree 'table-cell))
    (for ([c (in-list (take all-cells (min 40 (length all-cells))))] [new (in-list '("y" "" "a much longer text than it was" "a|b"))])
      (define changes (changes-in (set-cell d (node-begin c) new)))
      (when changes
        (set! cells (add1 cells))
        (define after (changed changes))
        (define t (findf (lambda (t) (<= (node-begin t) (node-begin c) (sub1 (node-end t)))) (nodes-of tree 'table)))
        (check-same-outside "cell" s after (range (line-of s (node-inside t)) (add1 (line-of s (sub1 (node-inside-end t))))))
        (define t2 (findf (lambda (x) (= (node-inside x) (node-inside t))) (nodes-of (org-text-tree (read-document after)) 'table)))
        (check-equal? (length (node-children t2)) (length (node-children t)))))))
(printf "~a states, ~a moves, ~a boxes, ~a cells\n" states moves boxes cells)
