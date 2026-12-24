#lang racket/base
;; The status line, from the registry (docs/SERVICES.md §7.6; rackmac #892). A segment is an entry:
;;
;;   (register! 'status-segment 'words (status-segment (lambda (ctx) "12 words") 'count-words 30) #:scope (in-kind 'markdown))
;;
;; text is asked, with the context of the front view, after each change: a string, or #f to show nothing. It runs under the
;; kernel's limits for a callback, and one that fails is reported and left out. command: what a click runs, or #f. How the
;; segments are drawn is the service 'status.
(require racket/contract/base racket/list
         (only-in "../rally/main.rkt" action computed signal-map signal-peek signal-ref signal-view text toolbar)
         (only-in "../rally/editor.rkt" rope-line->offset rope-offset->line sel-range-head selection-main)
         "../rackmac-kernel/main.rkt" (only-in "../rackmac-kernel/part/text.rkt" document-text [document? text?])
         (only-in "entries.rkt" status-segment status-segment? status-segment-text status-segment-command status-segment-order)
         "document-pane.rkt" "keys.rkt" "registry-changes.rkt" "workspace.rkt")

;; What a segment says now: what the service draws.
(struct shown-segment (name text command) #:transparent)
(provide
 (contract-out
  [struct shown-segment ([name symbol?] [text string?] [command (or/c #f symbol?)])]
  [status-view (-> any/c)]))

;; A click runs the command with the person's power, so a part has its own there, or one that it was given to call.
(define (access r e)
  (define command (status-segment-command (entry-value e)))
  (if command (access-to-run r (list command) (entry-owner e)) 'anyone))
(define-registry-kind status-segment #:key symbol? #:value status-segment? #:access access #:doc "A part of the status line.")

(define (segments w)
  (define view (active-view w))
  (define ctx (make-context w #:view view #:source 'menu))
  (define chain (context-scope ctx))
  (define entries
    (sort (sort (remove-duplicates (resolve-every 'status-segment chain) #:key entry-key) symbol<? #:key entry-key)
          < #:key (lambda (e) (status-segment-order (entry-value e)))))
  (for*/list ([e (in-list entries)]
              [segment (in-value (entry-value e))]
              [says (in-value (with-handlers ([exn:fail? (lambda (_) #f)]) ((status-segment-text segment) ctx)))]
              #:when says)
    (shown-segment (entry-key e) says (status-segment-command segment))))

(define (default-status shown)
  (for/list ([s (in-list shown)])
    (define command (shown-segment-command s))
    (if command
        (action (shown-segment-name s) (shown-segment-text s)
                #:run (lambda ()
                        (define view (active-view (signal-peek workspace-signal)))
                        (when view (run! view command #:source 'menu))))
        (text (shown-segment-text s)))))

(register! 'service-slot 'status
           (make-service-slot 'status (-> (listof shown-segment?) list?) default-status #:doc "Draws the status line.")
           #:doc "Draws the status line.")
(register! 'setting 'services.status
           (make-setting-spec 'services.status symbol? 'default #:doc "Which provider the service status uses."))

;; The status line as an element of the window.
(define (status-view)
  (define changes (registry-signal))
  (define shown
    (computed (lambda ()
                (signal-ref changes)
                ;; read for the hint of a row of keys, which a segment shows
                (pending-hint)
                (segments (signal-ref workspace-signal)))
              #:equal? equal?))
  (signal-view shown
               (lambda (now)
                 (define draw (service-ref 'status (context-scope (make-context (signal-peek workspace-signal) #:source 'menu))))
                 (toolbar (draw now) #:name "Status" #:style-class 'status))))

;; ---- the shell's own segments -----------------------------------------------------------------------

;; Where the caret is, in a text.
(define (caret-place ctx)
  (define view (context-view ctx))
  (define value (context-value ctx))
  (define selection (and view (view-state-selection (hash-ref (workspace-views (context-workspace ctx)) view))))
  (and selection (text? value) (not (shows-own-view? (context-workspace ctx) view))
       (let* ([t (document-text value)]
              [head (sel-range-head (selection-main selection))]
              [line (rope-offset->line t head)])
         (format "Ln ~a, Col ~a" line (add1 (- head (rope-line->offset t line)))))))

(define (kind-name ctx)
  (define record (context-record ctx))
  (and record
       (case (document-record-kind record)
         [(text) "Plain Text"]
         [(csv) "CSV"]
         [(excel) "Excel"]
         [(picture) "Picture"]
         [(powerpoint) "PowerPoint"]
         [(markdown) (if (memq 'markdown-source (view-state-modes (hash-ref (workspace-views (context-workspace ctx))
                                                                            (context-view ctx))))
                         "Markdown Source"
                         "Markdown")]
         [else (symbol->string (document-record-kind record))])))

(register! 'status-segment 'keys (status-segment (lambda (_) (pending-hint)) #f 0))
(register! 'status-segment 'place (status-segment caret-place #f 10))
(register! 'status-segment 'kind (status-segment kind-name #f 20))
(register! 'status-segment 'source
           (status-segment (lambda (ctx) (and (context-record ctx) (eq? (document-record-kind (context-record ctx)) 'markdown)
                                              "Show Marks"))
                           'show-markdown-source 30))
