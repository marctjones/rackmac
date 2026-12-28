#lang rackmac/part
;; A heading with all under it, moved under another one or into another file. Rackmac asks where to, and writes the files.
(require racket/list racket/string rackmac/shell "parser.rkt" "edits.rkt" "links.rkt")
(provide section-at headings-for-moving section-moved)

(define (section-at d place)           ; -> (list from to title) or #f
  (define h (heading-at d place))
  (and h (list (node-begin h) (node-end h) (title-of (org-text-text d) h))))
(define (headings-for-moving d)
  (each-heading d (lambda (h s place) (outline-entry (first (node-facts h)) (let ([t (title-of s h)]) (if (string=? t "") "(no title)" t)) place))))

;; It is the last one under the heading at `to-place` of the text `to`, or for #f the last of that file. All its headings keep their distance from each other. Its line ends become
;; those of that file. -> (list place words), or a text that says why not: a state that the other file does not know would be read as a word of the title there, and the task as none.
(define (section-moved d place to to-place)
  (define s (org-text-text d))
  (define h (heading-at d place))
  (define target (and to-place (heading-at to to-place)))
  (define all (nodes-of h 'headline))
  (define states (settings-todo (org-text-settings to)))
  (define unknown (for*/first ([x (in-list all)] [word (in-value (second (node-facts x)))] #:when (and word (not (member word states)))) word))
  (define deeper (- (if target (add1 (first (node-facts target))) 1) (first (node-facts h))))
  (define text (org-text-text to))
  (define at (if target (node-end target) (string-length text)))
  (cond
    [unknown (format "the other file has no state \u201C~a\u201D. Give the task another state first, or add the word to a line #+TODO: of that file" unknown)]
    [else
     (define from (node-begin h))
     (define changed
       (apply-changes (substring s from (node-end h))
                      (for/list ([x (in-list all)])
                        (define i (- (node-begin x) from))
                        (if (negative? deeper) (list i (- i deeper) "") (list i i (make-string deeper #\*))))))
     (define newline (newline-at text (if target (node-begin target) 0)))
     (define words (string-join (string-split changed #px"\r?\n" #:trim? #f) newline))
     (list at (string-append (if (or (= at 0) (char=? (string-ref text (sub1 at)) #\newline)) "" newline) words (if (string-suffix? words "\n") "" newline)))]))
