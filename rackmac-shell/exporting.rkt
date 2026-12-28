#lang racket/base
;; A document that leaves as a file of another format: which file, and writing it. For Export as PDF (printing.rkt), and by the commands choose-new-file and open-new-file for a part that
;; makes files, such as the Markdown part. The document itself stays as it is, and where it is saved.
(require racket/contract/base racket/path
         (only-in "../rally/rally/main.rkt" call-soon choose-file)
         "../rackmac-kernel/main.rkt" (only-in "../rackmac-kernel/owner.rkt" grant-request) (only-in "../rackmac-kernel/files.rkt" may-be-granted? write-whole-file!) "files.rkt" (only-in "markdown-arrivals.rkt" assets-folder) (only-in "folders.rkt" listed-notes) "picked.rkt" "workspace.rkt")
(provide choose-new-file open-new-file
 (contract-out
  [title-of (-> document-record? string?)]            ; the name of its file without the ending, or Untitled
  ;; Asks where it goes. kind: PDF. ending: .pdf. export: is given the path, when there is one that may be written. For the window's thread, as all here.
  [choose-export! (-> document-record? string? string? (-> path? any) any)]
  [choose-place! (-> string? string? string? (-> path? any) any)]        ; the same, with the name that is offered and the title of the panel. kind: what it is, as in "the Word file"
  [write-export! (-> path? string? bytes? string? any)]        ; ... kind made with: ends the sentence that says that it is written, such as ", with 2 pages"
  [tell-export! (->* (string?) (#:level symbol?) any)]))

(define (tell-export! words #:level [level 'warning]) (change-workspace! (message-change (make-message words #:level level))))
(define (title-of record) (let ([source (document-record-source record)]) (if (path? source) (path->string (path-replace-extension (file-name-from-path source) #"")) "Untitled")))
(define (name-of path) (path->string (file-name-from-path path)))

(define (choose-export! record kind ending export)
  (choose-place! (string-append (title-of record) ending) (string-append "Export as " kind) (string-append kind " file") export))
(define (choose-place! name title kind go)
  (choose-file #f 'save #:name name #:title title
    (lambda (paths)
      (when paths
        (define path (simple-form-path (car paths)))
        (cond
          ;; it would take the text of a document that is open away
          [(view-of-file path) (tell-export! (format "\u201C~a\u201D is open in Rackmac. Choose another name for the ~a." (name-of path) kind))]
          [(not (may-be-granted? path)) (tell-export! (format "The ~a cannot be written there." kind))]
          [else (go path)])))))
(define (write-export! path kind made with)
  (with-handlers ([exn:fail? (lambda (e) (tell-export! (format "The ~a file was not written. ~a" kind (exn-message e))))])
    (write-whole-file! path made)
    (tell-export! (format "\u201C~a\u201D is written~a." (name-of path) with) #:level 'info)))

;; ---- for a part --------------------------------------------------------------------------------------

;; name: the one that is offered. kind: what it is, as in "the Word file". then: the part's command that makes it. It is run in the view, and is given `data`, if there is any, a grant to
;; write the file, and with own-folder? one for the folder beside it that has its pictures, "<name> assets", which need not be there.
(define-command (choose-new-file [name string-type] [title string-type] [kind string-type] [then symbol-type] [data value-type #:optional] [own-folder? boolean-type #:optional])
  #:title "Choose a New File" #:help "Asks where a file goes, and has a command make it." #:repeatable? #f
  (let* ([view (context-view ctx)]
         [entry (or (resolve 'command then (context-scope ctx)) (raise-argument-error 'choose-new-file "the name of a command" then))]
         [granted (lambda (path what) (picked-grant path what 'read-write #:for (entry-owner entry)))])
    (call-soon
     (lambda ()
       (choose-place! name title kind
         (lambda (path)
           (define file (granted path 'file))
           (define folder (and own-folder? (granted (assets-folder path) 'folder)))
           (cond [(hash-has-key? (listed-notes) (path->string path)) (tell-export! (format "That is one of your notes. Choose another name for the ~a." kind))]
                 [(and file (or folder (not own-folder?)))
                  (void (apply run-from-window! view then (append (if data (list data) '()) (list file) (if folder (list folder) '()))))]
                 [else (tell-export! (format "The ~a cannot be written there." kind))])))))
    (void)))
(define-command (open-new-file [file file-to-write-type])
  #:title "Open a New File" #:help "Shows a file that was just made in a tab."
  (call-soon (lambda () (void (open-file! (string->path (cadr (grant-request file))))))))
