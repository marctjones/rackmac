#lang racket/base
;; Documents that open to be read, and why (#438): their author restricted them, they are signed, or another program has them open. A bar above the document says
;; it, with a button to edit it all the same where that can be. That is for as long as the document is open, and nothing is written in the file.
;;
;; What is in the file its kind says: a text on all of itself, 'only-to-read, (list why anyway?), and any other kind with a reason-to-read.
(require racket/contract/base racket/file racket/list racket/path racket/string
         (only-in "../rally/rally/main.rkt" action call-soon column computed element? signal-ref) (only-in "../rally/rally-kit/info-bar.rkt" info-bar)
         "../rackmac-kernel/main.rkt" (only-in "../rackmac-kernel/part/text.rkt" document-properties document-text property-set-at rope-length [document? text?])
         "commands.rkt" "menus.rkt" "restrictions.rkt" "workspace.rkt")
(provide (contract-out
          ;; Why this value of a kind, read from this file, is only to be read; #f when it is not. path: #f for what is in no file.
          [why-held (-> symbol? any/c (or/c #f path?) (or/c #f why-to-read/c))]
          [held-bar (-> element?)]))

(define-registry-kind reason-to-read
  #:key symbol? #:value (-> any/c any/c)
  #:doc "Why a file of this kind, whose value is no text, opens to be read: a list of the reason and whether it can be edited all the same, or #f.")
(define (why-held kind value path)
  (define n (if (text? value) (rope-length (document-text value)) 0))
  (define reason (registry-lookup 'reason-to-read kind))
  (define said (cond [(positive? n) (hash-ref (property-set-at (document-properties value) (sub1 n)) 'only-to-read #f)]
                     [reason (with-handlers ([exn:fail? (lambda (e) (log-warning "rackmac: whether a file is only to be read: ~a" (exn-message e)) #f)]) ((entry-value reason) value))]
                     [else #f]))
  (define open? (and path (or (positive? n) reason) (open-elsewhere? path)))
  (define all (append (if open? (list "Word, Excel, PowerPoint or LibreOffice seems to have it open, and one of you would write over what the other did.") '())
                      (if (why-to-read/c said) (list (string->immutable-string (first said))) '())))
  (and (pair? all) (list (string-join all) (or (not (why-to-read/c said)) (second said)))))

;; While Office's programs and LibreOffice have a document open they keep a file beside it: ~$ and the name, and .~lock. and the name and #. Word leaves out the first
;; letter of a name of seven before the ending, and the first two of a longer one. One that was left behind after a crash looks the same.
(define (open-elsewhere? path)
  (define-values (folder name _dir?) (split-path (path->complete-path path)))
  (define its-name (path->string name))
  (define letters (string-length (path->string (path-replace-extension name #""))))
  (define short (substring its-name (cond [(< letters 7) 0] [(= letters 7) 1] [else 2])))
  (for/or ([beside (in-list (list (string-append "~$" its-name) (string-append "~$" short) (string-append ".~lock." its-name "#")))])
    (file-exists? (build-path folder beside))))

(define reviewing '("You are reviewing it, and it stays as it is." #t))
(define-command (review-document)
  #:title "&Review (Read-Only)" #:help "Keeps the program as it is while you read it, so that no key changes it. Edit Anyway ends that." #:repeatable? #f
  #:applies (lambda (ctx) (let ([record (context-record ctx)]) (and record (eq? (document-record-kind record) 'code) (not (read-only-document? record)))))
  (let ([number (context-document ctx)]) (call-soon (lambda () (only-to-read! number reviewing)))))
(void (register! 'menu-item 'review-document (menu-item 'review-document 'edit 5 5)))

(define (why-of record) (and record (why-to-read (document-record-ref record))))

(define-command (edit-anyway)
  #:title "Edit &Anyway" #:help "Lets you change a document that opened to be read. What its author restricted stays in the file." #:repeatable? #f
  #:applies (lambda (ctx) (let ([why (why-of (context-record ctx))]) (and why (second why))))
  (define why (why-of (context-record ctx)))
  (unless (and why (second why)) (raise-user-error "This document cannot be changed here."))
  (define number (context-document ctx))
  (call-soon (lambda ()
               (no-longer-only-to-read! number)
               (change-workspace! (message-change (make-message (if (equal? why reviewing) "You can change this document again." (string-append "You can change this document now, though it opened to be read. " (first why)))))))))
(void (register! 'menu-item 'edit-anyway (menu-item 'edit-anyway 'edit 5 10)))

;; Above the documents, for the one in front.
(define (held-bar)
  (define why (computed (lambda () (let* ([w (signal-ref shown-signal)] [view (active-view w)]) (why-of (and view (view-record w view)))))))
  (define words (computed (lambda () (let ([its (signal-ref why)]) (if its (string-append "This document is open to be read. " (first its)) "")))))
  (define (shown-when anyway?) (computed (lambda () (let ([its (signal-ref why)]) (and its (eq? (second its) anyway?))))))
  (column (info-bar words #:kind 'info #:visible? (shown-when #t)
                    #:action (action 'edit-anyway "Edit Anyway" #:run (lambda () (run-from-window! (active-view (current-workspace)) 'edit-anyway))))
          (info-bar words #:kind 'info #:visible? (shown-when #f))))
