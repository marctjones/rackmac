#lang racket/base
;; The registry of the extensions (state fields, decoration providers, filters) a new-engine document's
;; editor-state starts with (docs/TEXT-ENGINE-DESIGN.md §4.4; the old 2026-12-13 plan §2.3, D0 #550). A feature
;; adds its field from its own file, by calling `register-engine-extension!` at module level, so no list
;; in text-engine/document.rkt is edited (two branches each adding to that list made Wave C's one code
;; conflict).
;;
;;   (register-engine-extension! kind name ext #:priority n)
;;     kind      the document kind the extension is for: 'plain-text, or 'markdown (Markdown in the
;;               engine, behind Settings > Experimental; its states also get every 'plain-text one)
;;     name      a symbol, unique within its kind; registering a name again replaces its entry (so
;;               re-instantiating a module in a test does not double a field)
;;     ext       whatever make-editor-state's #:extensions takes: an extension, or a list of them
;;     priority  a real number; extensions go in ascending priority, ties in registration order. Order
;;               matters (a field may read another's value), so it is in the number, not in which
;;               module happened to be instantiated first
;;   (engine-extensions kind [#:with kinds])  the extensions for a new state of that kind, in order;
;;               with #:with, those of the other kinds too, all in one order (Markdown in the
;;               engine, Phase 4 F0: 'markdown #:with '(plain-text))
;;   (engine-extension-names kind)  their names, in order (for tests and tools)
;;
;; A registration counts only if its module is instantiated before the state is made. The registry
;; cannot know which modules exist, so the module that makes states (text-engine/document.rkt)
;; `require`s every registering module, and tests/text-engine-extensions-test.rkt checks the list.
;; A new feature adds ONE require there, never an entry in a list.
;;
;; Live load (VIEW-API-A, docs/VIEW-API-DESIGN.md §4): while an extension loads, a registration records an
;; owner.rkt undo that puts back what the name held before (or removes it), so unloading the extension
;; removes its fields and providers. Each registration, and each undo, calls the handlers added with
;; on-engine-extensions-changed! with the kind; text-engine/document.rkt's reconfigures every open
;; document of that kind (rackmac-text's state-reconfigure, as a Language change does): a field added
;; starts from its init on the state as it is (one build), a field removed is dropped. Nothing is
;; looked up per transaction: the state's configuration holds the fields themselves.
;;
;; Priorities in use (leave gaps): 0 history, 10 folds, 20 Find's marks, 30 spelling, 40 extensions'
;; decorations. A new field that reads none of them takes 100 or more. 'markdown: 200 the Formatted
;; styles (md-engine-styles.rkt), 210 checkboxes and image previews (md-engine-inline.rkt).
(require "../text-lib.rkt" (only-in "../owner.rkt" register-undo!))
(provide register-engine-extension! engine-extensions engine-extension-names on-engine-extensions-changed!)

(define change-handlers '())
(define (on-engine-extensions-changed! f) (set! change-handlers (append change-handlers (list f))))
(define (changed! kind) (for ([f (in-list change-handlers)]) (f kind)))

(struct entry (name priority seq ext))

(define entries (make-hasheq))      ; kind -> list of entry (unsorted)
(define seq-counter 0)

(define (register-engine-extension! kind name ext #:priority [priority 100])
  (unless (symbol? kind) (raise-argument-error 'register-engine-extension! "symbol?" kind))
  (unless (symbol? name) (raise-argument-error 'register-engine-extension! "symbol?" name))
  (unless (real? priority) (raise-argument-error 'register-engine-extension! "real?" priority))
  (set! seq-counter (add1 seq-counter))
  (define old (hash-ref entries kind '()))
  (define prior (for/first ([e (in-list old)] #:when (eq? (entry-name e) name)) e))
  ;; a re-registration keeps its place in the tie order
  (define new (entry name priority (if prior (entry-seq prior) seq-counter) ext))
  (define (others) (filter (lambda (e) (not (eq? (entry-name e) name))) (hash-ref entries kind '())))
  (hash-set! entries kind (cons new (others)))
  (register-undo! 'engine-extension
                  (lambda ()
                    (when (memq new (hash-ref entries kind '()))      ; not registered again since
                      (hash-set! entries kind (if prior (cons prior (others)) (others)))
                      (changed! kind))))
  (changed! kind))

(define (sorted kind [also '()])
  (sort (apply append (for/list ([k (in-list (cons kind also))]) (hash-ref entries k '())))
        (lambda (a b) (or (< (entry-priority a) (entry-priority b))
                          (and (= (entry-priority a) (entry-priority b)) (< (entry-seq a) (entry-seq b)))))))

(define (engine-extensions kind #:with [also '()]) (map entry-ext (sorted kind also)))
(define (engine-extension-names kind) (map entry-name (sorted kind)))

;; Undo is the first extension of every plain-text state; it lives in rackmac-text, so it registers here.
(register-engine-extension! 'plain-text 'history (history-extension) #:priority 0)
