#lang racket/base
;; Documents that open to be read, and why (#438): they are signed, or another program has them open. A bar above the document says it, with a button to edit it all the same
;; where that can be. That is for as long as the document is open, and nothing is written in the file. What its author restricted only opens it to be read when the person
;; follows that (restrictions.rkt). Otherwise the bar says it, and the document is changed like any other; the file keeps the restriction.
;;
;; What is in the file its kind says: a text on all of itself, 'only-to-read, (list why anyway?), and 'author-restriction, (list what only-reading?); any other kind with
;; a reason-to-read and an author-restriction.
(require racket/contract/base racket/file racket/list racket/path racket/string
         (only-in "../rally/rally/main.rkt" action call-soon column computed element? signal signal-peek signal-ref signal-set!) (only-in "../rally/rally-kit/info-bar.rkt" info-bar)
         "../rackmac-kernel/main.rkt" (only-in "../rackmac-kernel/part/text.rkt" document-properties document-text property-set-at rope-length [document? text?])
         "commands.rkt" "menus.rkt" "restrictions.rkt" "workspace.rkt")
(provide (contract-out
          ;; Of this value of a kind, read from this file: why it is only to be read, or #f, and what its author restricted when it can be changed all the same, or #f.
          ;; path: #f for what is in no file.
          [why-held (-> symbol? any/c (or/c #f path?) (values (or/c #f why-to-read/c) (or/c #f string?)))]
          [tell-restriction! (-> document-number? (or/c #f string?) void?)]      ; in the bar; #f: no longer
          [held-bar (-> element?)]))

(define-registry-kind reason-to-read
  #:key symbol? #:value (-> any/c any/c)
  #:doc "Why a file of this kind, whose value is no text, opens to be read: a list of the reason and whether it can be edited all the same, or #f.")
(define-registry-kind author-restriction
  #:key symbol? #:value (-> any/c any/c)
  #:doc "What the author of a file of this kind, whose value is no text, restricted: a list of that in words and whether it is to be read only, or #f.")
(define (why-held kind value path)
  (define n (if (text? value) (rope-length (document-text value)) 0))
  (define (asked key entries)
    (define entry (registry-lookup entries kind))
    (define its (cond [(positive? n) (hash-ref (property-set-at (document-properties value) (sub1 n)) key #f)]
                      [entry (with-handlers ([exn:fail? (lambda (e) (log-warning "rackmac: whether a file is only to be read: ~a" (exn-message e)) #f)]) ((entry-value entry) value))]
                      [else #f]))
    (and (why-to-read/c its) (list (string->immutable-string (first its)) (second its))))
  (define-values (said restricted) (values (asked 'only-to-read 'reason-to-read) (asked 'author-restriction 'author-restriction)))
  (define open? (and path (or (positive? n) (registry-lookup 'reason-to-read kind)) (open-elsewhere? path)))
  (define followed? (and restricted (second restricted) (follows-restrictions?)))
  (define all (append (if open? (list "Word, Excel, PowerPoint or LibreOffice seems to have it open, and one of you would write over what the other did.") '())
                      (if said (list (first said)) '())
                      (if followed? (list (first restricted)) '())))
  (values (and (pair? all) (list (string-join all) (or (not said) (second said))))
          (and restricted (not (follows-restrictions?)) (first restricted))))

(define told (signal (hasheqv)))      ; document's number -> what its author restricted
(define (tell-restriction! number words)
  (define now (signal-peek told))
  (define next (if words (hash-set now number words) (hash-remove now number)))
  (unless (eq? now next) (void (signal-set! told next))))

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
  (define record (computed (lambda () (let* ([w (signal-ref shown-signal)] [view (active-view w)]) (and view (view-record w view))))))
  (define why (computed (lambda () (why-of (signal-ref record)))))
  (define words (computed (lambda () (let ([its (signal-ref why)]) (if its (string-append "This document is open to be read. " (first its)) "")))))
  (define (shown-when anyway?) (computed (lambda () (let ([its (signal-ref why)]) (and its (eq? (second its) anyway?))))))
  (define restriction (computed (lambda () (let ([its (signal-ref record)]) (and its (not (signal-ref why)) (hash-ref (signal-ref told) (document-record-ref its) #f))))))
  (column (info-bar words #:kind 'info #:visible? (shown-when #t)
                    #:action (action 'edit-anyway "Edit Anyway" #:run (lambda () (run-from-window! (active-view (current-workspace)) 'edit-anyway))))
          (info-bar words #:kind 'info #:visible? (shown-when #f))
          (info-bar (computed (lambda () (let ([its (signal-ref restriction)]) (if its (string-append its " You can change it all the same, and the file keeps the restriction.") ""))))
                    #:kind 'info #:visible? (computed (lambda () (and (signal-ref restriction) #t)))
                    #:on-dismiss (lambda () (let ([its (signal-peek record)]) (when its (tell-restriction! (document-record-ref its) #f)))))))
