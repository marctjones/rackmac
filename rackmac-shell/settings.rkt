#lang racket/base
;; The person's settings (rackmac #893): the text of the settings part, kept with the session in Rally's settings file.
;;
;; A setting is the kernel's `setting` entry, and setting-ref is what reads one. To have a line in the Settings window
;; (settings-window.rkt) it has an item of the same name too:
;;
;;   (register! 'setting 'editor.wrap (make-setting-spec 'editor.wrap boolean? #t #:doc "Whether long lines wrap."))
;;   (register! 'settings-item 'editor.wrap (settings-item "Wrap long lines" #f "Text" 30 'switch))
;;
;; What the window sets applies everywhere, or to one kind of document. A line for one folder is kept and obeyed, and the window
;; does not show it. A setting that makes no sense for one kind says so with #:scopes '(everywhere).
(require racket/contract/base
         (only-in "../rally/rally/main.rkt" computed setting signal? signal-map signal-observe! signal-peek signal-ref signal-set!)
         "../rackmac-kernel/main.rkt" "entries.rkt"
         "registry-changes.rkt" "workspace.rkt")
(provide
 (struct-out settings-item)      ; entries.rkt has it, for parts
 (contract-out
  [load-settings! (-> void?)]                            ; as the last run left them; from then on they are kept
  ;; Of the value that applies everywhere, or in documents of a kind; the last one, when its part is gone.
  [setting-signal (->* (symbol?) ((or/c #f symbol?)) signal?)]
  [setting-of-kind? (-> symbol? symbol? boolean?)]       ; whether the person has set it for that kind itself
  [setting-now (-> symbol? any/c)]
  [set-setting! (->* (symbol? any/c) ((or/c #f symbol?)) void?)]
  [reset-settings! (->* ((listof symbol?)) ((or/c #f symbol?)) void?)]      ; to what they are when nobody has set them, or not for that kind
  [setting-in-view (-> symbol? workspace? (or/c #f view-id?) any/c)]
  [set-setting-in-view! (-> symbol? any/c (or/c #f view-id?) void?)]))      ; for the view's kind when it has a value of its own, or else everywhere

;; A part has lines for its own settings. A button is given the window, which no part gets.
(define (access _r e)
  (define name (entry-key e))
  (define control (settings-item-control (entry-value e)))
  (define declared (registry-lookup 'setting name))
  (cond [(and (pair? control) (eq? (car control) 'button)) 'kernel]
        [(and declared (eq? (owner-id (entry-owner declared)) (owner-id (entry-owner e)))) 'anyone]
        [else `(replace (setting ,name))]))
(define-registry-kind settings-item #:key symbol? #:value settings-item? #:access access #:doc "A line of the Settings window.")

(define (setting-signal name [kind #f])
  (define changes (registry-signal))
  (define last #f)       ; a box of the value: what shows a setting can be told that it is gone before it leaves the window
  (computed (lambda ()
              (signal-ref changes)
              (define w (signal-ref workspace-signal))
              (when (or (not last) (registry-lookup 'setting name))
                (set! last (box (value-for name kind w))))
              (unbox last))
            #:equal? equal?))
(define (setting-now name) (setting-ref name (scope-chain (current-workspace) (current-registry) #f)))
(define (set-setting! name value [kind #f]) (call-service 'settings 'set name value (and kind (list 'kind kind))))
(define (reset-settings! names [kind #f]) (for ([name (in-list names)]) (call-service 'settings 'remove name (and kind (list 'kind kind)))))

;; The entry with what the person has set for documents of this kind, not counting the kinds it is one of.
(define (own-entry name kind)
  (define its (in-kind kind))
  (define accepts? (flat-contract-predicate (setting-spec-contract (entry-value (registry-lookup 'setting name)))))
  (findf (lambda (e) (and (equal? (entry-scope e) its) (accepts? (entry-value e)))) (registry-entries 'setting-value name)))
;; A kind can come with a value of its own, such as code, whose lines are not wrapped: that is not the person's.
(define (setting-of-kind? name kind) (let ([e (own-entry name kind)]) (and e (eq? (owner-from (entry-owner e)) 'person))))
;; As a document of the kind has it that is in no folder with a value of its own.
(define (value-for name kind w)
  (define e (and kind (for/or ([k (in-list (kind-ancestors kind (current-registry)))]) (own-entry name k))))
  (if e (entry-value e) (setting-ref name (scope-chain w (current-registry) #f))))

(define (setting-in-view name w view) (setting-ref name (scope-chain w (current-registry) view)))
(define (set-setting-in-view! name value view)
  (define record (and view (view-record (current-workspace) view)))
  (define kind (and record (findf (lambda (k) (setting-of-kind? name k)) (kind-ancestors (document-record-kind record) (current-registry)))))
  (set-setting! name value kind))

;; ---- keeping them -----------------------------------------------------------------------------------

(define kept (setting 'settings-text #f #:contract (or/c #f string?)))   ; #f before there was one

(define (load-settings!)
  (call-service 'settings 'open (signal-peek kept))
  (define problems (call-service 'settings 'problems))
  (unless (null? problems)
    (change-workspace! (message-change (make-message (string-append "Some of your settings are not in use. " (car problems)) #:level 'warning))))
  ;; The settings part tells the kernel each change, which is one of the registry.
  (void (signal-observe! (registry-signal) (lambda (_) (signal-set! kept (call-service 'settings 'text))))))
