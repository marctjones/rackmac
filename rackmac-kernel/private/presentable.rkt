#lang racket/base
;; gen:presentable (docs/PRESENTATIONS.md §3): every value the editor holds can be shown as text. The methods a kind
;; writes are the generic's; the functions callers use are the ones below, which add the fallbacks and the promise
;; that present-text and present-title never raise.
(require racket/generic racket/list racket/string racket/treelist "text.rkt" "log.rkt")
(provide gen:presentable presentable? presentable-implements?
         (rename-out [text-of present-text] [title-of present-title] [parts-of present-parts] [key-of present-key]
                     [cells-of present-cells] [part-of present-part-ref] [read-text text->value])
         presented-text->string parts->text stand-in-text stand-in-text?
         (struct-out text-problem))

(define (immutable-hash? v) (and (hash? v) (immutable? v)))
(define-generics presentable
  (present-text presentable)
  (present-title presentable)
  (present-parts presentable)
  (present-key presentable)
  (present-cells presentable)
  (present-part-ref presentable key)
  (text->value presentable text)
  #:defined-predicate presentable-implements?
  #:defaults
  ([string? (define (present-text s) s)]
   [symbol? (define (present-text s) (symbol->string s))]
   [number? (define (present-text n) (number->string n))]
   [boolean? (define (present-text b) (if b "#t" "#f"))]
   [char? (define (present-text c) (string c))]
   [path? (define (present-text p) (path->string p))]
   [text? (define (present-text t) t)]
   [document? (define (present-text d) (document-text d))]   ; a text with its properties
   [list? (define (present-parts l) (list->treelist l))]
   [vector? (define (present-parts v) (vector->treelist v))]
   [treelist? (define (present-parts t) t)]
   [immutable-hash?
    (define (present-parts h)
      (list->treelist
       (sort (hash->list h) string<? #:key (lambda (p) (presented-text->string (text-of (car p)))) #:cache-keys? #t)))
    (define (present-part-ref h key) (and (hash-has-key? h key) (cons key (hash-ref h key))))]
   [pair?
    (define (present-text p) (string-append (one-line (car p)) "\t" (one-line (cdr p))))
    (define (present-key p) (car p))
    (define (present-cells p) (list (one-line (car p)) (one-line (cdr p))))]))

;; A mistake in an edited text: a half-open range of characters, from 0, and what is wrong there.
(struct text-problem (start end message) #:transparent)

(define (presented-text->string t) (if (string? t) t (text->string t)))

;; ---- the promise ----------------------------------------------------------------------------------

;; What a value shows when its kind cannot present it. A test over the registry fails a kind that shows this.
(define (kind-name v)
  (define-values (type _skipped?) (struct-info v))
  (cond [type (let-values ([(name a b c d e f g) (struct-type-info type)]) (symbol->string name))]
        [(struct? v) (regexp-replace #rx"^struct:" (symbol->string (vector-ref (struct->vector v) 0)) "")]
        [else "value"]))
(define (stand-in-text v) (format "‹~a›: could not be shown as text" (kind-name v)))
(define (stand-in-text? t) (and (string? t) (regexp-match? #rx"^‹.*›: could not be shown as text$" t)))

(define (text-of v)
  (with-handlers ([exn:fail? (lambda (e)
                               (log-kernel-problem "~a: present-text failed: ~a" (kind-name v) (exn-message e))
                               (stand-in-text v))])
    (define t (if (presentable-implements? v 'present-text) (present-text v) (parts->text (parts-of v #:required? #t))))
    (unless (or (string? t) (text? t)) (raise-result-error 'present-text "(or/c string? text?)" t))
    t))

;; ---- fallbacks (§3.4) -----------------------------------------------------------------------------

(define title-max 80)
(define (cut-title s) (if (<= (string-length s) title-max) s (string-append (substring s 0 (sub1 title-max)) "…")))
(define (first-line s)
  (or (for/first ([l (in-list (regexp-split #px"[\r\n]+" s))] #:unless (string=? (string-trim l) "")) (string-trim l)) ""))
;; Enough of a long text to find its first line without making a string of all of it.
(define (text-head t)
  (if (string? t) t (let ([s (text-ref-string t 0 (min (text-length t) 4000))]) s)))

(define (title-of v)
  (define own
    (and (presentable-implements? v 'present-title)
         (with-handlers ([exn:fail? (lambda (e)
                                      (log-kernel-problem "~a: present-title failed: ~a" (kind-name v) (exn-message e))
                                      #f)])
           (first-line (present-title v)))))
  (cut-title (or own (first-line (text-head (text-of v))))))

(define (parts-of v #:required? [required? #f])
  (cond [(presentable-implements? v 'present-parts) (present-parts v)]
        [required? (error 'present-text "the kind defines neither present-text nor present-parts")]
        [else (treelist)]))
(define (key-of v) (if (presentable-implements? v 'present-key) (present-key v) v))
(define (cells-of v) (if (presentable-implements? v 'present-cells) (present-cells v) (list (one-line v))))
(define (part-of v key)
  (if (presentable-implements? v 'present-part-ref)
      (present-part-ref v key)
      (for/first ([p (in-treelist (parts-of v))] #:when (equal? (key-of p) key)) p)))
(define (read-text v text)
  (unless (presentable-implements? v 'text->value)
    (raise-argument-error 'text->value "a value whose kind is editable as text" v))
  (text->value v text))

(define (one-line v) (string-join (regexp-split #px"[\r\n]+" (presented-text->string (text-of v))) " "))

;; One part a line: a row's cells joined by tabs, a part's own parts below it, two spaces further in.
(define (parts->text parts)
  (define (lines v indent)
    (define pad (make-string indent #\space))
    (define compound? (presentable-implements? v 'present-parts))
    (define own
      (cond [(presentable-implements? v 'present-cells) (string-join (present-cells v) "\t")]
            [(not compound?) (one-line v)]
            [(presentable-implements? v 'present-title) (title-of v)]
            [else #f]))
    (append (if own (list (string-append pad own)) '())
            (if compound?
                (append* (for/list ([p (in-treelist (present-parts v))]) (lines p (+ indent 2))))
                '())))
  (string-join (append* (for/list ([p parts]) (lines p 0))) "\n"))
