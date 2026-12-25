#lang racket/base
;; The person's settings (rackmac #893): the text of the settings part, kept with the session in Rally's settings file.
;;
;; A setting is the kernel's `setting` entry, and setting-ref is what reads one. To have a line in the Settings window
;; (settings-window.rkt) it has an item of the same name too:
;;
;;   (register! 'setting 'editor.wrap (make-setting-spec 'editor.wrap boolean? #t #:doc "Whether long lines wrap."))
;;   (register! 'settings-item 'editor.wrap (settings-item "Wrap long lines" #f "Text" 30 'switch))
;;
;; What the window sets applies everywhere. A line for one kind of document or one folder is kept and obeyed, and the window
;; does not show it.
(require racket/contract/base
         (only-in "../rally/rally/main.rkt" computed setting signal? signal-map signal-observe! signal-peek signal-ref signal-set!)
         "../rackmac-kernel/main.rkt" "entries.rkt"
         "registry-changes.rkt" "workspace.rkt")
(provide
 (struct-out settings-item)      ; entries.rkt has it, for parts
 (contract-out
  [load-settings! (-> void?)]                            ; as the last run left them; from then on they are kept
  [setting-signal (-> symbol? signal?)]                  ; of the value that applies everywhere; the last one, when its part is gone
  [setting-now (-> symbol? any/c)]
  [set-setting! (-> symbol? any/c void?)]
  [reset-settings! (-> (listof symbol?) void?)]))        ; to what they are when nobody has set them

;; A part has lines for its own settings. A button is given the window, which no part gets.
(define (access _r e)
  (define name (entry-key e))
  (define control (settings-item-control (entry-value e)))
  (define declared (registry-lookup 'setting name))
  (cond [(and (pair? control) (eq? (car control) 'button)) 'kernel]
        [(and declared (eq? (owner-id (entry-owner declared)) (owner-id (entry-owner e)))) 'anyone]
        [else `(replace (setting ,name))]))
(define-registry-kind settings-item #:key symbol? #:value settings-item? #:access access #:doc "A line of the Settings window.")

(define (setting-signal name)
  (define changes (registry-signal))
  (define last #f)       ; a box of the value: what shows a setting can be told that it is gone before it leaves the window
  (computed (lambda ()
              (signal-ref changes)
              (define w (signal-ref workspace-signal))
              (when (or (not last) (registry-lookup 'setting name))
                (set! last (box (setting-ref name (scope-chain w (current-registry) #f)))))
              (unbox last))
            #:equal? equal?))
(define (setting-now name) (setting-ref name (scope-chain (current-workspace) (current-registry) #f)))
(define (set-setting! name value) (call-service 'settings 'set name value #f))
(define (reset-settings! names) (for ([name (in-list names)]) (call-service 'settings 'remove name #f)))

;; ---- keeping them -----------------------------------------------------------------------------------

(define kept (setting 'settings-text #f #:contract (or/c #f string?)))   ; #f before there was one

(define (load-settings!)
  (call-service 'settings 'open (signal-peek kept))
  (define problems (call-service 'settings 'problems))
  (unless (null? problems)
    (change-workspace! (message-change (make-message (string-append "Some of your settings are not in use. " (car problems)) #:level 'warning))))
  ;; The settings part tells the kernel each change, which is one of the registry.
  (void (signal-observe! (registry-signal) (lambda (_) (signal-set! kept (call-service 'settings 'text))))))
