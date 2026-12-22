#lang racket/base
;; The kernel's one document kind, text (docs/KERNEL.md §3.7): a rope with its properties and derived fields, and
;; the change that edits them. Every position that lives through an edit is mapped here, in one place.
(require racket/list racket/contract/base "change.rkt" "presentable.rkt" "text.rkt" "value.rkt")
(provide (struct-out text-value) make-text-value text-value-string text-value-length text-value-ref text-value-field
         text-change text-change? text-change-edits text-change-effects
         text-kind set-field-effect remove-field-effect set-field remove-field)

;; ---- values ---------------------------------------------------------------------------------------

;; Ropes with the same text may be different trees, and so may property sets, so equality is by content.
(struct text-value (text properties fields)
  #:methods gen:equal+hash
  [(define (equal-proc a b rec)
     (and (same-text? (text-value-text a) (text-value-text b))
          (rec (property-set->list (text-value-properties a)) (property-set->list (text-value-properties b)))
          (rec (text-value-fields a) (text-value-fields b))))
   (define (hash-proc a rec) (+ (rec (text->bytes (text-value-text a))) (rec (text-value-fields a))))
   (define (hash2-proc a rec) (text-length (text-value-text a)))]
  #:methods gen:document
  [(define (document-encode v) (text->bytes (text-value-text v)))
   (define (document-summary v)
     (define n (text-length (text-value-text v)))
     (format "Text, ~a character~a" n (if (= n 1) "" "s")))]
  #:methods gen:presentable
  [(define (present-text v) (text-value-text v))
   (define (text->value v new) (make-text-value new #:properties (text-value-properties (retext v new))
                                                #:fields (text-value-fields v)))]
  #:property prop:custom-write
  (lambda (v port mode) (fprintf port "#<text-value: ~a characters>" (text-length (text-value-text v)))))

(define (same-text? a b)
  (or (eq? a b)
      (and (= (text-length a) (text-length b)) (= (text-byte-length a) (text-byte-length b))
           (bytes=? (text->bytes a) (text->bytes b)))))

(define (make-text-value content #:properties [properties empty-property-set] #:fields [fields (hasheq)])
  (text-value (cond [(string? content) (string->text content)] [(bytes? content) (bytes->text content)] [else content])
              properties fields))

(define (text-value-string v) (text->string (text-value-text v)))
(define (text-value-length v) (text-length (text-value-text v)))
(define (text-value-ref v from to) (text-ref-string (text-value-text v) from to))
(define (text-value-field v name) (hash-ref (text-value-fields v) name #f))

;; The value with its text replaced by `new`, as the one edit between their common start and end, so that properties
;; away from the difference stay where they are.
(define (retext v new)
  (define old (text-value-string v))
  (define shorter (min (string-length old) (string-length new)))
  (define start (or (for/first ([a (in-string old)] [b (in-string new)] [i (in-naturals)] #:unless (char=? a b)) i) shorter))
  (define end (let loop ([k 0])
                (if (and (< k (- shorter start))
                         (char=? (string-ref old (- (string-length old) k 1)) (string-ref new (- (string-length new) k 1))))
                    (loop (add1 k))
                    k)))
  (define-values (new-value _inverse)
    (change-apply (text-change (list (list start (- (string-length old) end)
                                           (substring new start (- (string-length new) end)))))
                  v))
  new-value)

;; ---- changes --------------------------------------------------------------------------------------

;; Effects the kernel knows, beside the text package's two property effects: a derived field set or removed. Any other
;; effect is a message for listeners and views, and changes nothing here.
(define (map-field f c) (list (car f) (map-field-value (cadr f) c)))
(define set-field-effect (effect-type 'set-field #:map map-field))   ; value: (list name value)
(define remove-field-effect (effect-type 'remove-field))             ; value: name
(define (set-field name value) (effect set-field-effect (list name value)))
(define (remove-field name) (effect remove-field-effect name))
;; A field that is a decoration set moves with the text, as any decoration does.
(define (map-field-value v c) (if (decoration-set? v) (decoration-set-map v c) v))

;; edits: (list from to inserted) in the old text's positions, none overlapping. effects: in the new text's positions.
(struct tchange (edits effects)
  #:transparent
  #:methods gen:change
  [(define (change-apply c v) (apply-text-change c v))
   (define (change-rebase c over) (and (tchange? over) (rebase-text-change c over)))
   (define (change-merge c later) (and (tchange? later) (merge-text-changes c later)))
   (define (change-neutral? c) (null? (tchange-edits c)))
   (define (change-map-selection c selection)
     (if (and (selection? selection) (pair? (tchange-edits c)))
         (selection-map selection (edits->changes (tchange-edits c)))
         selection))])
(define (text-change edits #:effects [effects '()])
  (tchange (filter (lambda (e) (not (and (= (first e) (second e)) (string=? (third e) "")))) edits) effects))
(define (text-change? v) (tchange? v))
(define (text-change-edits c) (tchange-edits c))
(define (text-change-effects c) (tchange-effects c))

;; Edits as the text package's change set, to map a position or to compose. A change does not say how long its text is,
;; and neither depends on it, so the set is for a text longer than any.
(define beyond (expt 2 40))
(define (edits->changes edits #:length [length beyond]) (changes length edits))
(define (growth edits) (for/sum ([e (in-list edits)]) (- (string-length (third e)) (- (second e) (first e)))))

(define (apply-text-change c v)
  (define old (text-value-text v))
  (define cs (changes (text-length old) (tchange-edits c)))
  (define edited? (pair? (tchange-edits c)))
  (define fields (if edited?
                     (for/hasheq ([(k f) (in-hash (text-value-fields v))]) (values k (map-field-value f cs)))
                     (text-value-fields v)))
  (define new
    (for/fold ([new (text-value (changes-apply cs old) (property-set-map (text-value-properties v) cs) fields)])
              ([e (in-list (tchange-effects c))])
      (apply-effect e new)))
  (values new (inverse-of c cs v new)))

(define (apply-effect e v)
  (define-syntax-rule (with-properties f) (struct-copy text-value v [properties (apply f (text-value-properties v) (effect-value e))]))
  (cond
    [(effect-of? e set-property-effect) (with-properties property-set-put)]
    [(effect-of? e remove-property-effect) (with-properties property-set-remove)]
    [(effect-of? e set-field-effect)
     (struct-copy text-value v [fields (hash-set (text-value-fields v) (first (effect-value e)) (second (effect-value e)))])]
    [(effect-of? e remove-field-effect)
     (struct-copy text-value v [fields (hash-remove (text-value-fields v) (effect-value e))])]
    [else v]))

;; The change that gives v back from new. Undoing the edits alone does not bring back a property or a decoration whose
;; text was deleted, so what still differs after them is put back by effects.
(define (inverse-of c cs v new)
  (define edits (changes-replacements (changes-invert cs (text-value-text v))))
  (define back (changes (text-length (text-value-text new)) edits))
  (define properties-back (property-set->list (property-set-map (text-value-properties new) back)))
  (define wanted (property-set->list (text-value-properties v)))
  (define property-effects
    (if (equal? properties-back wanted)
        '()
        (append (for/list ([p (in-list properties-back)] #:unless (member p wanted))
                  (effect remove-property-effect (take p 3)))
                (for/list ([p (in-list wanted)] #:unless (member p properties-back)) (effect set-property-effect p)))))
  (define old-fields (text-value-fields v))
  (define new-fields (text-value-fields new))
  (define field-effects
    (append (for/list ([(k f) (in-hash old-fields)] #:unless (same-field? f (map-field-value (hash-ref new-fields k #f) back)))
              (effect set-field-effect (list k f)))
            (for/list ([k (in-hash-keys new-fields)] #:unless (hash-has-key? old-fields k)) (effect remove-field-effect k))))
  (tchange edits (append property-effects field-effects)))
(define (same-field? a b)
  (or (eq? a b)
      (if (and (decoration-set? a) (decoration-set? b))
          (equal? (decoration-set->list a) (decoration-set->list b))
          (equal? a b))))

;; c, made for the text `over` was also made for, moved past it. An edit whose whole range the other replaced is dropped:
;; what it was about is gone. Two insertions at one place are both kept, `over`'s first.
(define (rebase-text-change c over)
  (define past (edits->changes (tchange-edits over)))
  (define (gone? from to)
    (for/or ([o (in-list (tchange-edits over))]) (and (< (first o) from) (< to (second o)))))
  (define edits
    (for/list ([e (in-list (tchange-edits c))] #:unless (gone? (first e) (second e)))
      (define from (changes-map-pos past (first e) #:side 'after))
      (define to (changes-map-pos past (second e) #:side 'before))
      (list from (max from to) (third e))))
  ;; c's effects are about the text c gives, so they move past `over` as it is there.
  (tchange edits (if (null? (tchange-effects c))
                     '()
                     (map-effects (tchange-effects c)
                                  (tchange-edits (rebase-text-change (tchange (tchange-edits over) '())
                                                                     (tchange (tchange-edits c) '())))))))

;; Effects, made for some text, moved past edits of that text. One whose range is gone is dropped.
(define (map-effects effects edits)
  (cond
    [(or (null? effects) (null? edits)) effects]
    [else
     (define cs (edits->changes edits))
     (filter-map (lambda (e) (if (property-effect? e) (map-property-effect e cs) (effect-map e cs))) effects)]))
(define (property-effect? e) (or (effect-of? e set-property-effect) (effect-of? e remove-property-effect)))
(define (map-property-effect e cs)
  (define from (changes-map-pos cs (first (effect-value e)) #:side 'after))
  (define to (changes-map-pos cs (second (effect-value e)) #:side 'before))
  (and (< from to)
       (effect (if (effect-of? e set-property-effect) set-property-effect remove-property-effect)
               (list* from to (drop (effect-value e) 2)))))

;; One change doing both, or #f when `later` has an edit away from what c changed: typing somewhere else is a step of its own.
(define (merge-text-changes c later)
  (define reach (max (apply max 0 (map second (tchange-edits c)))
                     (- (apply max 0 (map second (tchange-edits later))) (growth (tchange-edits c)))))
  (define first-changes (edits->changes (tchange-edits c) #:length reach))
  (define second-changes (changes (+ reach (growth (tchange-edits c))) (tchange-edits later)))
  (and (continues? (changes-replacements first-changes) (changes-replacements second-changes))
       (tchange (changes-replacements (changes-compose first-changes second-changes))
                (append (map-effects (tchange-effects c) (tchange-edits later)) (tchange-effects later)))))
;; Whether each later edit touches what an earlier one put in, or the place where it took something out. Both in order.
(define (continues? earlier later)
  (define-values (spans _shift)
    (for/fold ([spans '()] [shift 0] #:result (values (reverse spans) shift)) ([e (in-list earlier)])
      (define from (+ (first e) shift))
      (define to (+ from (string-length (third e))))
      (values (cons (cons from to) spans) (- to (second e)))))
  (or (null? earlier)
      (let loop ([spans spans] [later later])
        (cond [(null? later) #t]
              [(null? spans) #f]
              [(< (cdar spans) (first (car later))) (loop (cdr spans) later)]
              [else (and (<= (caar spans) (second (car later))) (loop spans (cdr later)))]))))

;; ---- the kind -------------------------------------------------------------------------------------

(define text-kind
  (make-document-kind
   'text
   #:value/c text-value?
   #:decode (lambda (bytes #:source [source #f]) (make-text-value bytes))
   #:empty (lambda () (make-text-value ""))
   #:files '("*.txt" "*.text")
   #:examples (list (make-text-value "") (make-text-value "One line") (make-text-value "Two\nlines, é and 😀\n"))
   #:type 'text
   #:place-message text-value-string
   #:doc "Plain text. Markdown and code are this kind with a grammar."))
