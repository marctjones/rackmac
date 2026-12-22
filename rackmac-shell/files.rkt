#lang racket/base
;; The files behind the open views. Rally's document asks, reads, saves, keeps copies of unsaved work and notices when another
;; program changes a file; the kernel's record holds the content. A view has one document here from when it opens until it closes.
(require racket/contract/base racket/file racket/list racket/path file/glob
         (only-in "../rally/main.rkt" computed document [document? rally-document?] document-close! document-open! document-new! document-path
                  document-recover! document-unsaved dock-first-group dock-insert dock-layout? dock-panes dock-selected? recovery-path recovery? signal-map signal-observe!
                  signal-peek signal-ref write-file!)
         (only-in "../rally/editor.rkt" selection-cursor selection-length-ok?)
         "../rackmac-kernel/main.rkt" "workspace.rkt")
(provide
 (contract-out
  [application-name string?]
  [new-file! (->* () (symbol?) view-id?)]                     ; of the kind that is named
  [open-file! (-> path-string? (or/c #f view-id?))]
  [recover-file! (-> recovery? (or/c #f view-id?))]
  [close-view! (-> view-id? dock-layout? void?)]
  [view-file (-> view-id? (or/c #f rally-document?))]
  [open-files (-> (listof rally-document?))]))

(define application-name "Rackmac")

;; view -> its document, and what stops telling the kernel of it. Only the interface thread changes it.
(struct file (document stop))
(define files (make-hasheqv))
(define (view-file view) (let ([f (hash-ref files view #f)]) (and f (file-document f))))
(define (open-files) (map file-document (hash-values files)))
;; Never used twice in one run, so an element made for a view is never another's.
(define last-view 0)
(define (next-view!) (set! last-view (add1 last-view)) last-view)

;; What reading a file gives, before it is a document in the workspace.
(struct content (kind value) #:transparent)
(define (kind-for path)
  (define-values (_directory name _dir?) (split-path path))
  (define e (for/first ([e (in-list (registry-entries 'document-kind))]
                        #:when (ormap (lambda (pattern) (glob-match? pattern name)) (document-kind-files (entry-value e)))) e))
  (if e (entry-value e) text-kind))
(define (read-content path)
  (define kind (kind-for path))
  (content (document-kind-name kind) ((document-kind-decode kind) (file->bytes path) #:source path)))
(define (write-record! record path)
  (write-file! path (lambda (out) (write-bytes (document-encode (document-record-value record)) out))))
(define (same-content? a b)
  (or (eq? a b)
      (and a b (equal? (document-record-ref a) (document-record-ref b))
           (= (document-record-content-version a) (document-record-content-version b)))))

;; Where the caret is in what a view is about to show: where it was, when the content has that place, or else at the start.
(define (selection-for value old)
  (define selection (and old (view-state-selection old)))
  (if (and selection (text-value? value) (selection-length-ok? selection (text-value-length value))) selection (selection-cursor 0)))

;; Puts the content in the view as a document of its own, with nothing to undo, in place of the one there. A new view gets a tab.
(define (show-content! view c)
  (define w (current-workspace))
  (define old (view-record w view))
  (define layout (shown-layout w))
  (apply change-workspace!
         (open-change (content-kind c) (content-value c) (and old (document-record-source old)))
         (view-change view (make-view-state (workspace-next-docref w) #:selection (selection-for (content-value c) (view-of w view))
                                            #:modes (let ([v (view-of w view)]) (if v (view-state-modes v) '()))))
         (if old
             (list (close-change (document-record-ref old)))
             (list (layout-change (dock-insert layout view (or (dock-first-group layout 'center) '(center)))) (focus-change view)))))

;; The kernel's record says which file it is and whether there is something to save, for commands to read. Recovered work is a
;; record nobody has edited, so the kernel has to be told that no disk has it.
(define (tell-kernel! view path unsaved?)
  (define record (view-record (current-workspace) view))
  (when record
    (define ref (document-record-ref record))
    (apply change-workspace! (source-change ref path)
           (if (eq? unsaved? (document-modified? record))
               '()
               (list (saved-change ref (and (not unsaved?) (document-record-content-version record))))))))

;; Makes the document of a new view and gives it to start!, which shows something in it. The view, or #f when it did not.
(define (add-file! start! #:kind [kind text-kind])
  (define view (next-view!))
  (define d
    (document (computed (lambda () (view-record (signal-ref workspace-signal) view)) #:equal? eq?)
              #:read read-content #:write write-record! #:same? same-content?
              #:new (lambda () (content (document-kind-name kind) ((document-kind-empty kind))))
              #:show! (lambda (c) (show-content! view c))
              #:file-name (string-append "Untitled" (extension-of kind)) #:recovery application-name))
  (define stop
    (signal-observe! (signal-map cons (document-path d) (document-unsaved d))
                     (lambda (now) (tell-kernel! view (car now) (cdr now)))))
  (hash-set! files view (file d stop))
  (cond [(start! d) view]
        [else (forget! view) #f]))
(define (forget! view)
  (define f (hash-ref files view))
  (hash-remove! files view)
  ((file-stop f))
  (document-close! (file-document f)))

(define (new-file! [kind 'text])
  (add-file! (lambda (d) (document-new! d) #t) #:kind (entry-value (registry-lookup 'document-kind kind))))
;; What a new document's name ends in: the first of the kind's patterns that is one ending, as *.md is.
(define (extension-of kind)
  (or (for/first ([pattern (in-list (document-kind-files kind))] #:when (regexp-match? #rx"^[*][.][^*?]+$" pattern)) (substring pattern 1)) ""))
;; A file that is open already is shown, not opened again.
(define (open-file! path)
  (define whole (simple-form-path path))
  (or (view-with-file whole)
      (add-file! (lambda (d) (document-open! d whole)))))
(define (view-with-file path)
  (for/first ([(view f) (in-hash files)] #:when (equal? (signal-peek (document-path (file-document f))) path)) view))
;; A copy of unsaved work goes in the view its file has, unless there is unsaved work there too.
(define (recover-file! recovery)
  (define view (and (recovery-path recovery) (view-with-file (recovery-path recovery))))
  (if (and view (not (signal-peek (document-unsaved (view-file view)))))
      (begin (document-recover! (view-file view) recovery) view)
      (add-file! (lambda (d) (document-recover! d recovery)))))

;; Closes a view whose changes are saved or given up. layout: the one without it.
(define (close-view! view layout)
  (define record (view-record (current-workspace) view))
  (define next (findf (lambda (v) (dock-selected? layout v)) (dock-panes layout)))
  (forget! view)
  (change-workspace! (layout-change layout) (close-change (document-record-ref record)) (focus-change next)))
