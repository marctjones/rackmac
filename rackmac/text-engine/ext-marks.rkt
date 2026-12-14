#lang racket/base
;; Extensions' decoration sets as `mark` decorations in an editor-state field (docs/TEXT-ENGINE-DESIGN.md
;; §4.3, §8 Phase 3, plan item 6; #544). Pure: no GUI. An extension names a set and gives its ranges
;; and a style through rackmac/api (buffer-api.rkt's set-buffer-decorations!); on a tab in the new engine
;; the set lands here, in one field that holds every set by name, and the field maps each set through
;; every later change by §4.3's rules (text typed at an edge is outside a mark, text typed inside it is
;; inside, a mark whose text is all deleted is dropped), as Find's marks map (find-marks.rkt). One
;; provider gives the view every set at once; the view draws every provider's `mark` decorations.
;;
;; A mark's spec is its set's style: an immutable hasheq with 'kind 'extension and any of 'background
;; (a theme token: a wash under the text), 'underline ('line or 'wavy) and 'color (the underline's
;; token). It is never 'match, which the view takes for Find's.
(require racket/list "../text-lib.rkt" "engine-extensions.rkt")
(provide ext-marks-field ext-marks-extension ext-marks-effect
         ext-marks-set-effect ext-marks-clear-effect ext-marks-carry
         state-ext-mark-ranges state-ext-mark-names state-ext-mark-style)

;; value: (list 'set name ranges style) — ranges in the new text's coordinates; it replaces the set
;;        (list 'clear name)                — the set goes
;;        (list 'carry sets)                — the whole field becomes `sets` (an edit group's end, below)
(define ext-marks-effect (effect-type 'extension-marks))
(define (ext-marks-set-effect name ranges style) (effect ext-marks-effect (list 'set name ranges style)))
(define (ext-marks-clear-effect name) (effect ext-marks-effect (list 'clear name)))

;; The field's value: an immutable hasheq, name -> (cons style decoration-set).
(define (ranges->set ranges style len)
  (decoration-set
   (for*/list ([r (in-list ranges)]
               [from (in-value (max 0 (min (car r) len)))]
               [to (in-value (max 0 (min (cdr r) len)))]
               #:when (< from to))
     (decoration-mark from to style))))

(define ext-marks-field
  (state-field 'extension-marks
               #:init (lambda (s) (hasheq))
               #:update (lambda (v tr s)
                          (define cs (transaction-changes tr))
                          (define mapped
                            (if (changes-empty? cs)
                                v
                                (for/hasheq ([(name st+set) (in-hash v)])
                                  (values name (cons (car st+set) (decoration-set-map (cdr st+set) cs))))))
                          (for/fold ([v mapped]) ([e (in-list (transaction-effects tr))]
                                                  #:when (effect-of? e ext-marks-effect))
                            (define x (effect-value e))
                            (case (car x)
                              [(set) (hash-set v (cadr x) (cons (cadddr x) (ranges->set (caddr x) (cadddr x) (editor-state-length s))))]
                              [(clear) (hash-remove v (cadr x))]
                              [else (cadr x)])))))

(define (sets-of s)
  (with-handlers ([exn:fail? (lambda (e) (hasheq))]) (state-field-ref s ext-marks-field)))

;; Every set as one decoration set, for the view. Remembered per field value (the value is immutable
;; and a new one is made only when a transaction changes it), so drawing a frame merges nothing.
(define merged (make-weak-hasheq))
(define (all-marks v)
  (cond
    [(zero? (hash-count v)) empty-decoration-set]
    [(= 1 (hash-count v)) (cdr (car (hash-values v)))]
    [else (hash-ref! merged v
                     (lambda () (decoration-set (append* (for/list ([st+set (in-hash-values v)])
                                                           (decoration-set->list (cdr st+set)))))))]))

(define ext-marks-extension
  (list ext-marks-field (decoration-provider 'extension-marks (lambda (s) (all-marks (sets-of s))))))
(register-engine-extension! 'plain-text 'extension-marks ext-marks-extension #:priority 40)

;; An edit group (text-engine/document.rkt) applies its edits to a pending state and then dispatches
;; ONE transaction from where it started; a set made inside the group is in the pending text's
;; coordinates and would be mapped away. This effect, added to the group's transaction, puts the
;; field's end value (every set, already mapped through each of the group's edits) in place. #f when
;; the state has no such field.
(define (ext-marks-carry s)
  (and (with-handlers ([exn:fail? (lambda (e) #f)]) (state-field-ref s ext-marks-field) #t)
       (effect ext-marks-effect (list 'carry (sets-of s)))))

;; The set's ranges now, as (cons from to), sorted; '() for a name never set or cleared.
(define (state-ext-mark-ranges s name)
  (define st+set (hash-ref (sets-of s) name #f))
  (if st+set
      (for/list ([d (in-list (decoration-set->list (cdr st+set)))]) (cons (decoration-from d) (decoration-to d)))
      '()))
(define (state-ext-mark-style s name) (let ([st+set (hash-ref (sets-of s) name #f)]) (and st+set (car st+set))))
;; The names of the sets the state holds, sorted.
(define (state-ext-mark-names s) (sort (hash-keys (sets-of s)) symbol<?))
