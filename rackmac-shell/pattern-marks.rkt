#lang racket/base
;; What a part marks in texts by a pattern alone (mark-pattern!, small-forms.rkt). The part looks for the pattern in the background, as what it derives from a text
;; is, under the limits of a command's time: a badly made pattern is stopped, and the part that has it is told of. The look is made here, so the part needs nothing to draw with.
(require racket/list
         (only-in "../rally/rally/main.rkt" signal-observe!) (only-in "../rally/rally/editor.rkt" decoration-set style-range text-style)
         "../rackmac-kernel/main.rkt" (only-in "../rackmac-kernel/part/text.rkt" document-text document? rope->string)
         "decorations.rkt" "derived.rkt" (only-in "entries.rkt" [derived make-derived]) "registry-changes.rkt" "small-forms.rkt")

(define-registry-kind marked-pattern
  #:key symbol? #:value marked-pattern? #:combine 'all #:role 'commit #:access '(documents read)
  #:doc "A pattern that is shown in another look wherever a text has it.")

(define pause 40)      ; ms after the last key, as for how a note looks

;; The id of the entry of each pattern -> those of the two entries that show it. Only the interface thread uses it.
(define shown (hash))
(define (show-them! _generation)
  (define now (registry-entries 'marked-pattern))
  (define ids (map entry-id now))
  (for ([(id its) (in-hash shown)] #:unless (member id ids))
    (for-each unregister! its)
    (set! shown (hash-remove shown id)))
  (for ([e (in-list now)] #:unless (hash-has-key? shown (entry-id e))) (set! shown (hash-set shown (entry-id e) (show! e)))))

(define (show! e)
  (define p (entry-value e))
  (define name (string->symbol (format "~a/~a" (owner-id (entry-owner e)) (entry-key e))))
  (define look (text-style #:color (marked-pattern-color p) #:background (marked-pattern-background p) #:weight (marked-pattern-weight p) #:slant (marked-pattern-slant p)
                           #:underline (marked-pattern-underline p) #:strike (marked-pattern-strike p)))
  (define (marks value)
    (and (document? value)
         (let ([words (rope->string (document-text value))])
           (define size (string-length words))
           (decoration-set (for/list ([at (in-list ((marked-pattern-find p) words))] #:when (< (car at) (cdr at) (add1 size))) (style-range (car at) (cdr at) look))))))
  (define (found record) (let ([its (hash-ref (document-record-derived record) name #f)]) (if its (list its) '())))
  (list (register! 'derived name (make-derived marks pause) #:scope (entry-scope e))
        (register! 'text-decorations name found #:scope (entry-scope e))))

(void (signal-observe! (registry-signal) show-them!))
