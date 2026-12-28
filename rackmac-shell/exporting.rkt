#lang racket/base
;; A document that leaves as a file of another format: which file, and writing it. For Export as PDF (printing.rkt) and Export as Word (markdown-word.rkt).
;; Import Word Document asks here too where its note goes (note-from-word.rkt). The document itself stays as
;; it is, and where it is saved.
(require racket/contract/base racket/path
         (only-in "../rally/rally/main.rkt" choose-file)
         "../rackmac-kernel/main.rkt" (only-in "../rackmac-kernel/files.rkt" may-be-granted? write-whole-file!) "files.rkt" "workspace.rkt")
(provide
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
