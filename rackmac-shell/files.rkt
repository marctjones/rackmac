#lang racket/base
;; The files behind the open views, as Rally's document set: it asks, reads, saves, keeps copies of unsaved work and notices when
;; another program changes a file. The documents service has the content, and the workspace the tabs. A view's id is its
;; document's in the set.
(require racket/contract/base racket/file racket/list file/glob
         (only-in "../rally/main.rkt" computed document document-path document-recover! document-set document-set-ids document-set-new!
                  document-set-open! document-set-recover! document-set-ref document-set? document-unsaved dock-apply dock-close-edit
                  dock-first-group dock-insert dock-panes dock-select-edit dock-selected? recovery-path recovery? signal-map
                  signal-observe! signal-peek signal-ref write-file!)
         (only-in "../rally/editor.rkt" selection-cursor selection-length-ok?)
         "../rackmac-kernel/main.rkt" (only-in "../rackmac-kernel/part/text.rkt" document-text rope-length [document? text?])
         "kinds/text.rkt" "workspace.rkt")
(provide
 (contract-out
  [application-name string?]
  [files document-set?]
  ;; Each shows the document, in a tab of its own when it has none; #f when there was nothing to show.
  [new-file! (->* () (symbol?) view-id?)]                     ; of the kind that is named
  [open-file! (-> path-string? (or/c #f view-id?))]
  [recover-file! (-> recovery? (or/c #f view-id?))]))

(define application-name "Rackmac")

;; What reading a file gives, before it is a document in the workspace.
(struct content (kind value) #:transparent)
(define (kind-for path)
  (define-values (_directory name _dir?) (split-path path))
  (define e (for/first ([e (in-list (registry-entries 'document-kind))]
                        #:when (ormap (lambda (pattern) (glob-match? pattern name)) (document-kind-files (entry-value e)))) e))
  (if e (entry-value e) text-kind))
(define (kind-named name) (entry-value (registry-lookup 'document-kind name)))
(define (read-content path)
  (define kind (kind-for path))
  (content (document-kind-name kind) ((document-kind-decode kind) (file->bytes path) #:source path)))
(define (write-record! record path)
  (write-file! path (lambda (out) (write-bytes ((document-kind-encode (kind-named (document-record-kind record))) (document-record-value record)) out))))
(define (same-content? a b)
  (or (eq? a b)
      (and a b (equal? (document-record-ref a) (document-record-ref b))
           (= (document-record-content-version a) (document-record-content-version b)))))

;; Where the caret is in what a view is about to show: where it was, when the content has that place, or else at the start.
(define (selection-for value old)
  (define selection (and old (view-state-selection old)))
  (if (and selection (text? value) (selection-length-ok? selection (rope-length (document-text value)))) selection (selection-cursor 0)))

;; Puts the content in the view as a document of its own, with nothing to undo, in place of the one there.
(define (show-content! view c)
  (define w (current-workspace))
  (define old (view-record w view))
  (define number (call-service 'documents 'open (content-kind c) (content-value c)))
  (apply change-workspace!
         (open-change number (and old (document-record-source old)))
         (view-change view (make-view-state number #:selection (selection-for (content-value c) (view-of w view))
                                            #:modes (let ([v (view-of w view)]) (if v (view-state-modes v) '()))))
         (if old (list (close-change (document-record-ref old))) '()))
  (when old (call-service 'documents 'close (document-record-ref old))))

;; ---- the tabs ---------------------------------------------------------------------------------------

;; Brings the view's tab to the front, or gives it one, and the focus with it.
(define (show-view! view)
  (define layout (shown-layout (current-workspace)))
  (change-workspace!
   (layout-change
    (cond [(not (memv view (dock-panes layout))) (dock-insert layout view (or (dock-first-group layout 'center) '(center)))]
          [(dock-selected? layout view) layout]
          [else (dock-apply layout (dock-select-edit view))]))
   (focus-change view)))

;; Takes away a view whose document is over.
(define (remove-view! view)
  (define w (current-workspace))
  (define layout (dock-apply (shown-layout w) (dock-close-edit view)))
  (define next
    (if (eqv? (workspace-focus w) view)
        (findf (lambda (v) (and (view-of w v) (dock-selected? layout v))) (dock-panes layout))
        (workspace-focus w)))
  (define number (document-record-ref (view-record w view)))
  (change-workspace! (layout-change layout) (close-change number) (focus-change next))
  (call-service 'documents 'close number))

;; ---- the documents ----------------------------------------------------------------------------------

;; The kind of the document that is being made: the set's New does not say one.
(define new-kind (make-parameter text-kind))
(define (make-file view)
  (define kind (new-kind))
  (document (computed (lambda () (view-record (signal-ref workspace-signal) view)) #:equal? eq?)
            #:read read-content #:write write-record! #:same? same-content?
            #:new (lambda () (content (document-kind-name kind) ((document-kind-empty kind))))
            #:show! (lambda (c) (show-content! view c))
            #:file-name (string-append "Untitled" (extension-of kind)) #:recovery application-name))
;; What a new document's name ends in: the first of the kind's patterns that is one ending, as *.md is.
(define (extension-of kind)
  (or (for/first ([pattern (in-list (document-kind-files kind))] #:when (regexp-match? #rx"^[*][.][^*?]+$" pattern)) (substring pattern 1)) ""))

(define files
  (document-set make-file #:front (signal-map active-view workspace-signal) #:show! show-view! #:remove! remove-view!))

(define (new-file! [kind 'text])
  (parameterize ([new-kind (kind-named kind)]) (document-set-new! files)))
(define (open-file! path) (document-set-open! files path))
;; A copy of unsaved work goes in the view its file has, unless there is unsaved work there too.
(define (recover-file! recovery)
  (define path (recovery-path recovery))
  (define view
    (and path
         (for/first ([view (in-list (signal-peek (document-set-ids files)))]
                     #:when (equal? (signal-peek (document-path (document-set-ref files view))) path))
           view)))
  (define d (and view (document-set-ref files view)))
  (cond [(or (not d) (signal-peek (document-unsaved d))) (document-set-recover! files recovery)]
        [(document-recover! d recovery) (show-view! view) view]
        [else #f]))

;; ---- what the workspace knows of them ------------------------------------------------------------------

;; Of each open document: its view, its file, and whether there is something to save.
(define standings
  (computed (lambda ()
              (for*/list ([view (in-list (signal-ref (document-set-ids files)))]
                          [d (in-value (document-set-ref files view))] #:when d)
                (list view (signal-ref (document-path d)) (signal-ref (document-unsaved d)))))
            #:equal? equal?))
;; The workspace's records say the same, for commands to read. Recovered work is a record nobody has edited, so it has to be
;; said that no disk has it.
(define (tell-workspace! now)
  (define changes
    (append*
     (for*/list ([standing (in-list now)]
                 [record (in-value (view-record (current-workspace) (first standing)))] #:when record)
       (define-values (ref path unsaved?) (values (document-record-ref record) (second standing) (third standing)))
       (append (if (equal? path (document-record-source record)) '() (list (source-change ref path)))
               (if (eq? unsaved? (document-modified? record))
                   '()
                   (list (saved-change ref (and (not unsaved?) (document-record-content-version record)))))))))
  (unless (null? changes) (apply change-workspace! changes)))
(void (signal-observe! standings tell-workspace!))
