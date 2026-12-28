#lang racket/base
;; The person's settings (rackmac #893): the text of the settings part, kept with the session in Rally's settings file.
;;
;; A setting is the kernel's `setting` entry, and setting-ref is what reads one. To have a line in the Settings window
;; (settings-window.rkt) it has an item of the same name too:
;;
;;   (register! 'setting 'editor.wrap (make-setting-spec 'editor.wrap boolean? #t #:doc "Whether long lines wrap."))
;;   (register! 'settings-item 'editor.wrap (settings-item "Wrap long lines" #f "Text" 30 'switch))
;;
;; What the window sets applies in one place: everywhere, in documents of one kind, or in one folder and those in it. Where a kind and a folder both have a value the
;; kind's holds (docs/KERNEL.md 8.1). A setting that makes no sense for one place says so, as with #:scopes '(everywhere).
(require racket/contract/base racket/list racket/path
         (only-in "../rally/rally/main.rkt" computed setting signal? signal-map signal-observe! signal-peek signal-ref signal-set!)
         "../rackmac-kernel/main.rkt" "entries.rkt"
         "registry-changes.rkt" "workspace.rkt")
(provide
 (struct-out settings-item)      ; entries.rkt has it, for parts
 place/c
 (contract-out
  [load-settings! (-> void?)]                            ; as the last run left them; from then on they are kept
  ;; Of the value that applies in the place; the last one, when its part is gone.
  [setting-signal (->* (symbol?) (place/c) signal?)]
  [setting-set-in? (-> symbol? place/c boolean?)]        ; whether the person has set it for that place itself
  [folders-with-settings (-> (listof path?))]            ; those that have a value of their own, by name
  [setting-now (-> symbol? any/c)]
  [set-setting! (->* (symbol? any/c) (place/c) void?)]
  [reset-settings! (->* ((listof symbol?)) (place/c) void?)]      ; to what they are when nobody has set them, or not for that place
  [setting-in-view (-> symbol? workspace? (or/c #f view-id?) any/c)]
  [set-setting-in-view! (-> symbol? any/c (or/c #f view-id?) void?)]))      ; in the nearest place that has a value of its own, or else everywhere

;; A part has lines for its own settings. A button is given the window, which no part gets.
(define (access _r e)
  (define name (entry-key e))
  (define control (settings-item-control (entry-value e)))
  (define declared (registry-lookup 'setting name))
  (cond [(and (pair? control) (eq? (car control) 'button)) 'kernel]
        [(and declared (eq? (owner-id (entry-owner declared)) (owner-id (entry-owner e)))) 'anyone]
        [else `(replace (setting ,name))]))
(define-registry-kind settings-item #:key symbol? #:value settings-item? #:access access #:doc "A line of the Settings window.")

(define (setting-signal name [place #f])
  (define changes (registry-signal))
  (define last #f)       ; a box of the value: what shows a setting can be told that it is gone before it leaves the window
  (computed (lambda ()
              (signal-ref changes)
              (define w (signal-ref workspace-signal))
              (when (or (not last) (registry-lookup 'setting name))
                (set! last (box (value-for name place w))))
              (unbox last))
            #:equal? equal?))
(define (setting-now name) (setting-ref name (scope-chain (current-workspace) (current-registry) #f)))
(define (set-setting! name value [place #f]) (call-service 'settings 'set name value (place->datum place)))
(define (reset-settings! names [place #f]) (for ([name (in-list names)]) (call-service 'settings 'remove name (place->datum place))))

;; ---- places -------------------------------------------------------------------------------------------

;; Everywhere, a kind of document, or a folder.
(define place/c (or/c #f symbol? (and/c path? complete-path?)))
(define (place->scope place) (cond [(not place) everywhere] [(symbol? place) (in-kind place)] [else (in-folder place)]))
;; As the settings' text has it; a folder is always written in the same way, so that its line is found again.
(define (place->datum place)
  (cond [(not place) #f]
        [(symbol? place) (list 'kind place)]
        [else (list 'folder (string->immutable-string (path->string (scope-value (in-folder place)))))]))
;; The place and those round it that are of its sort, the nearest first.
(define (places-round place)
  (cond [(not place) '()]
        [(symbol? place) (kind-ancestors place (current-registry))]
        [else (let loop ([folder (scope-value (in-folder place))])
                (define-values (above _name _dir?) (split-path folder))
                (cons folder (if (path? above) (loop above) '())))]))

;; The entry with what is set for this place, not counting those round it.
(define (own-entry name place)
  (define its (place->scope place))
  (define accepts? (flat-contract-predicate (setting-spec-contract (entry-value (registry-lookup 'setting name)))))
  (findf (lambda (e) (and (equal? (entry-scope e) its) (accepts? (entry-value e)))) (registry-entries 'setting-value name)))
;; A kind can come with a value of its own, such as code, whose lines are not wrapped: that is not the person's.
(define (setting-set-in? name place) (let ([e (own-entry name place)]) (and e (eq? (owner-from (entry-owner e)) 'person))))
;; As a document has it that is of the kind and in no folder with a value of its own, or in the folder and of no such kind.
(define (value-for name place w)
  (define e (for/or ([p (in-list (places-round place))]) (own-entry name p)))
  (if e (entry-value e) (setting-ref name (scope-chain w (current-registry) #f))))
(define (folders-with-settings)
  (sort (remove-duplicates (for/list ([e (in-list (registry-entries 'setting-value))] #:when (eq? (scope-level (entry-scope e)) 'folder)) (scope-value (entry-scope e))))
        path<?))

(define (setting-in-view name w view) (setting-ref name (scope-chain w (current-registry) view)))
(define (set-setting-in-view! name value view)
  (define record (and view (view-record (current-workspace) view)))
  (define source (and record (document-record-source record)))
  (define places (if record (append (places-round (document-record-kind record)) (if source (places-round (path-only source)) '())) '()))
  (set-setting! name value (findf (lambda (p) (setting-set-in? name p)) places)))

;; ---- keeping them -----------------------------------------------------------------------------------

(define kept (setting 'settings-text #f #:contract (or/c #f string?)))   ; #f before there was one

(define (load-settings!)
  (call-service 'settings 'open (signal-peek kept))
  (define problems (call-service 'settings 'problems))
  (unless (null? problems)
    (change-workspace! (message-change (make-message (string-append "Some of your settings are not in use. " (car problems)) #:level 'warning))))
  ;; The settings part tells the kernel each change, which is one of the registry.
  (void (signal-observe! (registry-signal) (lambda (_) (signal-set! kept (call-service 'settings 'text))))))
