#lang racket/base
;; The person's settings (rackmac #893): the kernel's settings document, kept with the session in Rally's settings file.
;;
;; A setting is the kernel's `setting` entry, and setting-ref is what reads one. To have a line in the Settings window
;; (settings-window.rkt) it has an item of the same name too:
;;
;;   (register! 'setting 'editor.wrap (make-setting-spec 'editor.wrap boolean? #t #:doc "Whether long lines wrap."))
;;   (register! 'settings-item 'editor.wrap (settings-item "Wrap long lines" #f "Text" 30 'switch))
;;
;; What the window sets applies everywhere. A line for one kind of document or one folder is kept and obeyed, and the window
;; does not show it.
(require racket/contract/base racket/port
         (only-in "../rally/main.rkt" computed setting signal? signal-map signal-observe! signal-peek signal-ref signal-set! window?)
         "../rackmac-kernel/main.rkt" "registry-changes.rkt" "workspace.rkt")

;; How an item is changed: on or off, a whole number in a range, one of some values with their names, or a button of its own,
;; which is given the Settings window.
(define control/c
  (or/c 'switch
        (list/c 'number exact-integer? exact-integer?)
        (cons/c 'choice (non-empty-listof (cons/c any/c string?)))
        (list/c 'button string? (-> window? any))))
(provide
 (contract-out
  [struct settings-item ([label string?] [help (or/c #f string?)] [section string?] [order exact-integer?] [control control/c])]
  [load-settings! (-> void?)]                            ; as the last run left them; from then on they are kept
  [setting-signal (-> symbol? signal?)]                  ; of the value that applies everywhere
  [set-setting! (-> symbol? any/c void?)]
  [reset-settings! (-> (listof symbol?) void?)]))        ; to what they are when nobody has set them

(struct settings-item (label help section order control) #:transparent)
(define-registry-kind settings-item #:key symbol? #:value settings-item? #:doc "A line of the Settings window.")

(define (setting-signal name)
  (define changes (registry-signal))
  (computed (lambda ()
              (signal-ref changes)
              (setting-ref name (scope-chain (signal-ref workspace-signal) (current-registry) #f)))
            #:equal? equal?))
(define (set-setting! name value) (change-settings! (setting-change name value)))
(define (reset-settings! names) (apply change-settings! (map setting-removal names)))

;; ---- keeping them -----------------------------------------------------------------------------------

;; As the kernel writes the document, (rackmac-settings 1 (name value [scope]) ...), or #f before there was one.
(define kept (setting 'preferences #f #:contract (or/c #f list?)))

(define (settings->datum value) (call-with-input-bytes (document-encode value) read))
(define (datum->settings datum)
  ((document-kind-decode (entry-value (registry-lookup 'document-kind 'settings)))
   (call-with-output-bytes (lambda (out) (write datum out)))))

(define (load-settings!)
  (define datum (signal-peek kept))
  (when datum
    (with-handlers ([exn:fail? (lambda (e)
                                 (log-error "rackmac: the settings were not read: ~a" (exn-message e))
                                 (change-workspace!
                                  (message-change (make-message "Your settings could not be read, so the usual ones are in use."
                                                                #:level 'warning))))])
      (define lines (settings-lines (datum->settings datum)))
      (unless (null? lines)
        (apply change-settings!
               (for/list ([l (in-list lines)])
                 (setting-change (setting-line-name l) (setting-line-value l) #:scope (setting-line-scope l)))))))
  (define value (signal-map (lambda (w) (workspace-ref w settings-docref)) workspace-signal #:equal? eq?))
  (void (signal-observe! value (lambda (now) (signal-set! kept (settings->datum now))))))
