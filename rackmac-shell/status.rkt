#lang racket/base
;; The status line, from the registry (docs/SERVICES.md §7.6; rackmac #892). A segment is an entry:
;;
;;   (register! 'status-segment 'words (status-segment (lambda (ctx) "12 words") 'count-words 30) #:scope (in-kind 'markdown))
;;
;; text is asked, with the context of the front view, after each change: a string, or #f to show nothing. It runs under the
;; kernel's limits for a callback, and one that fails is reported and left out. command: what a click runs, or #f. In what
;; order they stand is said by the service 'status, a part (rackmac-parts/menus), which is given their names.
(require racket/contract/base racket/list racket/string racket/treelist
         (only-in "../rally/rally/main.rkt" action call-after call-soon computed signal signal-map signal-observe! signal-peek signal-ref signal-set! signal-view text toolbar)
         (only-in "../rally/rally/editor.rkt" rope-line->offset rope-offset->line sel-range-head selection-main)
         "../rackmac-kernel/main.rkt" (only-in "../rackmac-kernel/part/text.rkt" document-text [document? text?])
         (only-in "entries.rkt" offered-segment offered-segment? offered-segment-name
                  status-segment status-segment? status-segment-text status-segment-command status-segment-order)
         (only-in "activity.rkt") "document-pane.rkt" "keys.rkt" (only-in "panel.rkt" panel-in-front?) (only-in "paper.rkt" page-words) (only-in "recording.rkt" recording?) "registry-changes.rkt" "workspace.rkt")

;; What a segment says now. command: what a click runs, or #f.
(struct shown-segment (name text command) #:transparent)
(provide show-activity
         (contract-out [status-view (-> any/c)]))

;; ---- messages ---------------------------------------------------------------------------------------

;; The newest message stands in the line for a while; the Activity Log keeps them all.
(define message-shown (signal #f #:equal? eq?))
(define (stays-for m)     ; ms: a long one takes longer to read
  (if (eq? (message-level m) 'info) (min 30000 (max 8000 (* 60 (string-length (message-text m))))) 30000))
(define stop-waiting void)
(define (show-message! m)
  (stop-waiting)
  (set! stop-waiting (if m (call-after (stays-for m) (lambda () (void (signal-set! message-shown #f)))) void))
  (void (signal-set! message-shown m)))
(void (signal-observe! (signal-map (lambda (w) (let ([all (workspace-messages w)]) (and (not (treelist-empty? all)) (treelist-last all))))
                                   workspace-signal #:equal? eq?)
                       show-message!))
;; On one line, as the status line has only that.
(define (message-words m) (if m (string-join (string-split (message-text m))) ""))

(define-command (show-activity)
  #:title "Show &Activity Log" #:help "Shows what Rackmac and its parts told you since the start." #:repeatable? #f
  (unless (panel-in-front? (shown-layout (context-workspace ctx)) 'activity)
    (call-soon (lambda () (run-from-window! (active-view (signal-peek workspace-signal)) 'show-panel 'activity)))))

;; ---- the segments -----------------------------------------------------------------------------------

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

(define (names offers) (map offered-segment-name offers))
(define ((arranges? offers) v)
  (and (list? v) (memq 'message v) (not (check-duplicates v eq?)) (andmap (lambda (name) (memq name (names offers))) v) #t))
(define slot-doc "Arranges the status line.")
(void
 (register! 'service-slot 'status
            (make-service-slot 'status (->i ([offers (listof offered-segment?)])
                                            [result (offers) (flat-named-contract 'names-of-what-was-offered-with-message (arranges? offers))])
                               names #:deadline 100 #:doc slot-doc)
            #:doc slot-doc)
 (register! 'setting 'services.status
            (make-setting-spec 'services.status symbol? 'default #:doc "Which provider the service status uses.")))

;; The status line as an element of the window. Typing changes what a segment says, and neither asks the service nor makes the line again: that
;; is done when there are other segments, or another says how they stand.
(define (status-view)
  (define changes (registry-signal))
  (define shown
    (computed (lambda ()
                (signal-ref changes)
                ;; read for the hint of a row of keys, which a segment shows, and for the message
                (pending-hint)
                (signal-ref message-shown)
                (segments (signal-ref workspace-signal)))
              #:equal? equal?))
  ;; the words of a button are its title, which does not change while it is there
  (define what
    (signal-map (lambda (now) (for/list ([s (in-list now)]) (if (shown-segment-command s) s (struct-copy shown-segment s [text ""])))) shown))
  (define provider (following (lambda (chain) (provider-of 'status chain)) active-view))
  (define (drawn s)
    (define name (shown-segment-name s))
    (define command (shown-segment-command s))
    (define words
      (signal-map (lambda (now) (let ([s (findf (lambda (s) (eq? (shown-segment-name s) name)) now)]) (if s (shown-segment-text s) ""))) shown))
    (cond [(eq? name 'message) (text words #:grow 1 #:live 'polite #:tooltip (signal-map (lambda (s) (and (non-empty-string? s) s)) words))]
          [command (action name (shown-segment-text s)
                           #:run (lambda () (run-from-window! (active-view (signal-peek workspace-signal)) command #:source 'menu)))]
          [else (text words)]))
  (signal-view (computed (lambda () (list (signal-ref what) (signal-ref provider))) #:equal? equal?)
               (lambda (now)
                 (define arrange (service-ref 'status (context-scope (make-context (signal-peek workspace-signal) #:source 'menu))))
                 (define order (arrange (for/list ([s (in-list (first now))]) (offered-segment (shown-segment-name s) (and (shown-segment-command s) #t)))))
                 (toolbar (for/list ([name (in-list order)]) (drawn (findf (lambda (s) (eq? (shown-segment-name s) name)) (first now))))
                          #:name "Status" #:style-class 'status))))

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
         [(docx) ".docx"]
         [(doc) ".doc"]
         [(xlsx) ".xlsx"]
         [(docling) "Docling"]
         [(open-text) ".odt"]
         [(picture) "Picture"]
         [(pptx) ".pptx"]
         [(xls) ".xls"]
         [(ppt) ".ppt"]
         [(markdown) (if (memq 'markdown-source (view-state-modes (hash-ref (workspace-views (context-workspace ctx))
                                                                            (context-view ctx))))
                         "Markdown Source"
                         "Markdown")]
         [else (symbol->string (document-record-kind record))])))

;; Always there, so that what stands after it stays where it is.
(register! 'status-segment 'message (status-segment (lambda (_) (message-words (signal-peek message-shown))) #f -20))
(register! 'status-segment 'message-details
           (status-segment (lambda (_) (let ([m (signal-peek message-shown)]) (and m (not (eq? (message-level m) 'info)) "Details"))) 'show-activity -10))
(register! 'status-segment 'keys (status-segment (lambda (_) (pending-hint)) #f 0))
(register! 'status-segment 'recording (status-segment (lambda (_) (and (recording?) "Recording")) 'stop-recording 5))
(register! 'status-segment 'place (status-segment caret-place #f 10))
(register! 'status-segment 'page (status-segment (lambda (ctx) (and (context-view ctx) (page-words (context-view ctx)))) #f 5))
(register! 'status-segment 'kind (status-segment kind-name #f 20))
(register! 'status-segment 'source
           (status-segment (lambda (ctx) (and (context-record ctx) (eq? (document-record-kind (context-record ctx)) 'markdown)
                                              "Show Marks"))
                           'show-markdown-source 30))
