#lang rackmac/part
;; Org files in Rackmac (docs/ORG-EXTENSION-DESIGN.md), as a part from outside: it uses what any part can. parser.rkt reads the text,
;; looks.rkt shows it, links.rkt says where a link leads, and edits.rkt says what each command changes. Opening a file, clicking in it and
;; editing it run nothing and fetch nothing.
(require racket/list racket/string rackmac/text rackmac/documents rackmac/shell rackmac/editor "parser.rkt" "looks.rkt" "links.rkt")
(provide start)

(define here (in-kind 'org))
(define (org? context) (document? (context-value context)))

;; ---- reading ------------------------------------------------------------------------------------------

;; The last texts that were read, the latest first, each as (cons text reading). A text is mostly one of them with an edit in it, and then
;; only the edit is read. A few, since several files can be open; the one with the most at its start and end in common is the one.
(define kept 4)
(define readings (box '()))
(define (reading s)
  (define all (unbox readings))
  (define same (findf (lambda (r) (string=? (car r) s)) all))
  (define d (if same (cdr same) (read-anew s all)))
  (unless (and same (eq? same (first all)))
    (define others (filter (lambda (r) (not (string=? (car r) s))) all))
    (set-box! readings (cons (cons s d) (take others (min (length others) (sub1 kept))))))
  d)
(define (read-anew s all)
  (define-values (old from to new)
    (for/fold ([old #f] [from 0] [to 0] [new s]) ([r (in-list all)])
      (define-values (a b text) (difference (car r) s))
      (if (< (string-length text) (string-length new)) (values r a b text) (values old from to new))))
  (if (and old (<= (+ (- to from) (string-length new)) (quotient (string-length s) 2))) (org-text-edit (cdr old) from to new) (read-document s)))
(define (difference a b)               ; -> from, to in a, and what stands there in b
  (define na (string-length a))
  (define nb (string-length b))
  (define least (min na nb))
  (define from (let loop ([i 0]) (if (and (< i least) (char=? (string-ref a i) (string-ref b i))) (loop (add1 i)) i)))
  (define same (let loop ([k 0]) (if (and (< k (- least from)) (char=? (string-ref a (- na k 1)) (string-ref b (- nb k 1)))) (loop (add1 k)) k)))
  (values from (- na same) (substring b from (- nb same))))
(define (text-of value) (rope->string (document-text value)))
(define (reading-of record) (reading (text-of (document-record-value record))))

;; ---- looks, outline and links -------------------------------------------------------------------------

;; Worked out in the background. Each is an entry of its own, since a set of decorations is moved with every key only when it is all that
;; was worked out.
(define (work-out-looks value)
  (define d (reading (text-of value)))
  (look (org-text-text d) (org-text-tree d) (org-text-settings d)))
(define (work-out-headings value)      ; -> list of (level title place)
  (each-heading (reading (text-of value)) (lambda (h s place) (list (first (node-facts h)) (title-of s h) place))))

(define (shown record selection)
  (define all (hash-ref (document-record-derived record) 'org #f))
  (define main (and selection (selection-main selection)))
  (cond [(not (decoration-set? all)) '()]
        [main (list (without-hiding-at all (sel-range-from main) (sel-range-to main) (rope-length (document-text (document-record-value record)))))]
        [else (list all)]))
(define (outline record)
  (for/list ([h (in-list (hash-ref (document-record-derived record) 'org-headings '()))]) (outline-entry (first h) (second h) (third h))))
(define (link-at record place)
  (define found (link-at-place (reading-of record) place))
  (and found
       (let-values ([(from to where words) (apply values found)])
         (if (string? where) (document-link from to where words) (command-link from to (string-append "#" words) words 'org-go-to (list where))))))
(define (go-to context place) (run-named-command 'select-range context place place))

;; -------------------------------------------------------------------------------------------------------

(define (start _grants)
  (register! 'document-kind 'org
             (make-text-kind 'org #:doc "An Org file." #:files '("*.org") #:examples '("* TODO Call the printer\n- [ ] ask about paper\n")))
  (register! 'derived 'org (derived work-out-looks 40) #:scope here)
  (register! 'derived 'org-headings (derived work-out-headings 40) #:scope here)
  (register! 'selection-decorations 'org shown #:scope here)
  (register! 'text-outline 'org outline #:scope here)
  (register! 'command 'org-go-to
             (make-command 'org-go-to go-to #:title "Go to a Place in This File" #:help "Shows the place that a link in this file leads to." #:applies org?
                           #:arguments (list (make-argument 'place number-type)) #:repeatable? #f)
             #:scope here)
  (register! 'text-links 'org link-at #:scope here))
