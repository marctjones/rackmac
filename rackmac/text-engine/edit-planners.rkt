#lang racket/base
;; The view's edit slots as registries keyed by document kind (fast path, ENGINE-CUT, rule 8: the slots two features
;; fight over; was view.rkt's single set-view-delete-planner! and set-view-clipboard-filters!). Pure (no GUI).
;;
;; The kind is the engine document's ('plain-text, 'markdown, 'code, 'docling: shared-doc-kind, view.rkt), so
;; Markdown's planner runs in a note's views only, and another kind's planner never replaces it.
;;
;; An edit planner, for editing where what shows is not the text (Markdown's Formatted view hides markup):
;;   (planner state op from to str) -> (cons edits caret), or #f to let the view do it as usual
;;     op     'backward / 'forward   Backspace / Delete of one character at the caret `from` (= to)
;;            'range                 deleting [from, to) (a selection, a word, to the line's start)
;;            'insert                typing str over [from, to)
;;     edits  a list of (list from to string) in state's coordinates; caret the caret after them.
;; Several planners for one kind are tried by priority (highest first); the first answer that is not #f wins.
;; A planner that raises refuses the edit (falling back to the raw edit would delete hidden markup); it is reported.
;;
;; plan-edit asks per range, CURSORS' shape (docs/MULTI-SELECTION-DESIGN.md; the old plan's VIEW-API-B brief): each
;; range on the one shared state, the last range first; the answers are joined into one list of edits for one
;; transaction; ranges whose edits overlap refuse the whole keystroke. Today the view passes one range.
;;
;; Clipboard filters, for Copy and Paste where what shows is not the text:
;;   copy   (state from to) -> the string for the system clipboard, or #f for the text itself; the first non-#f wins
;;   paste  (state str) -> the string to insert; each kind's run in turn, by priority
;;   copied ()  after a copy's string is on the clipboard (what a copy filter kept can then be tied to the view's
;;              clipboard owner, view.rkt's view-clipboard-owner)
;;
;; Every registration made while an extension loads is undone when it unloads (owner.rkt).
(require racket/list (only-in "../owner.rkt" register-undo!))
(provide register-edit-planner! register-clipboard-filter!
         edit-planners plan-edit kind-copy-filter kind-paste-filter kind-copied!
         planner-error-reporter)

;; (entry name priority value), sorted highest priority first, per kind
(struct entry (name priority value))
(define planners (make-hasheq))   ; kind -> entries of planners
(define filters (make-hasheq))    ; kind -> entries of (vector copy paste copied)

(define (put! table kind name priority value what)
  (define (others) (filter (lambda (e) (not (eq? (entry-name e) name))) (hash-ref table kind '())))
  (define before (findf (lambda (e) (eq? (entry-name e) name)) (hash-ref table kind '())))
  (define e (entry name priority value))
  (define (store! es) (hash-set! table kind (sort es > #:key entry-priority)))
  (store! (cons e (others)))
  (register-undo! what (lambda ()
                         (when (memq e (hash-ref table kind '()))
                           (store! (if before (cons before (others)) (others)))))))

(define (register-edit-planner! kind name planner #:priority [priority 100])
  (unless (procedure-arity-includes? planner 5)
    (raise-argument-error 'register-edit-planner! "(state op from to str -> (or/c #f (cons edits caret)))" planner))
  (put! planners kind name priority planner 'edit-planner))

(define (register-clipboard-filter! kind name #:copy [copy #f] #:paste [paste #f] #:copied [copied #f]
                                    #:priority [priority 100])
  (put! filters kind name priority (vector copy paste copied) 'clipboard-filter))

;; The planners of a kind, highest priority first (for tests and a reader).
(define (edit-planners kind) (map entry-value (hash-ref planners kind '())))

;; Where a raise in a planner or filter is told: (name exn) -> any. The document sets the Activity log's.
(define planner-error-reporter
  (make-parameter (lambda (name e) (log-error "edit planner ~a raised: ~a" name (exn-message e)))))

;; One range's plan: (cons edits caret), #f (none of the kind's planners has one), or 'refused (one raised).
(define (plan-range es s op from to str)
  (let loop ([es es])
    (cond
      [(null? es) #f]
      [else
       (define e (car es))
       (define r (with-handlers ([exn:fail? (lambda (x) ((planner-error-reporter) (entry-name e) x) 'refused)])
                   ((entry-value e) s op from to str)))
       (or r (loop (cdr es)))])))

;; The kind's plan for op over ranges, a list of (from . to) in state's coordinates:
;;   #f            no planner of the kind answered for any range: the view edits as usual
;;   'refused      a planner raised, or two ranges' edits overlap: nothing is done
;;   (cons edits carets)  the edits of every range joined (each range a planner did not answer gets the raw edit:
;;                 its range replaced by str), and the caret after each range, in the order of ranges
(define (plan-edit kind s op ranges str)
  (define es (hash-ref planners kind '()))
  (cond
    [(null? es) #f]
    [else
     ;; the last range first: each range's plan is read on the one shared state
     (define answers (for/list ([r (in-list (reverse ranges))]) (cons r (plan-range es s op (car r) (cdr r) str))))
     (cond
       [(for/or ([a (in-list answers)]) (eq? (cdr a) 'refused)) 'refused]
       [(for/and ([a (in-list answers)]) (not (cdr a))) #f]
       [else
        (define per-range
          (for/list ([a (in-list answers)])
            (define r (car a))
            (or (cdr a) (cons (list (list (car r) (cdr r) str)) (+ (car r) (string-length str))))))
        (if (overlapping? (map car per-range))
            'refused
            (cons (append* (map car per-range)) (reverse (map cdr per-range))))])]))

;; Whether two ranges' answers overlap: each answer's span (its first edit's start to its last edit's end) against
;; the next's; spans that only touch do not (one answer's edits may touch each other: they are one planner's).
(define (overlapping? answers)
  (define spans (sort (for/list ([es (in-list answers)] #:when (pair? es))
                        (cons (apply min (map car es)) (apply max (map cadr es))))
                      < #:key car))
  (for/or ([a (in-list spans)] [b (in-list (if (pair? spans) (cdr spans) '()))])
    (> (cdr a) (car b))))

(define (kind-filters kind) (map entry-value (hash-ref filters kind '())))
(define (guarded name thunk default)
  (with-handlers ([exn:fail? (lambda (x) ((planner-error-reporter) name x) default)]) (thunk)))

;; The string a copy of [from, to) puts on the clipboard, or #f for the text itself.
(define (kind-copy-filter kind s from to)
  (for/or ([e (in-list (hash-ref filters kind '()))] #:when (vector-ref (entry-value e) 0))
    (guarded (entry-name e) (lambda () ((vector-ref (entry-value e) 0) s from to)) #f)))
;; The string to insert for a paste of str.
(define (kind-paste-filter kind s str)
  (for/fold ([str str]) ([e (in-list (hash-ref filters kind '()))] #:when (vector-ref (entry-value e) 1))
    (guarded (entry-name e) (lambda () ((vector-ref (entry-value e) 1) s str)) str)))
;; After a copy is on the clipboard.
(define (kind-copied! kind)
  (for ([e (in-list (hash-ref filters kind '()))] #:when (vector-ref (entry-value e) 2))
    (guarded (entry-name e) (lambda () ((vector-ref (entry-value e) 2))) (void))))
