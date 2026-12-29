#lang racket/base
;; What the kernel's tests share: the shipped parts, a stand-in for the window that says what files, modes and views the open
;; documents have, and owners, which only the kernel makes.
(require racket/file racket/runtime-path racket/treelist "../main.rkt" "../part/documents.rkt" "../part/text.rkt"
         (only-in "../private/register.rkt" add-owner!)
         (only-in "../private/ambient.rkt" kernel-owner kernel-custodian owner)
         (only-in "../private/compartment.rkt" make-compartment compartment-owner call-in-compartment)
         (only-in "../private/invoker.rkt" call-as-owner) (only-in "../private/space.rkt" make-space))
(provide open! close! open-view! know! text-now version-now insert! edit! undo! redo! undo-steps set-setting! context-on
         with-owner with-part bare-space unload quiet-limits reports-about eventually call-as-owner kernel-owner)

;; ---- the shipped parts ----------------------------------------------------------------------------

(define-runtime-path shipped "../../rackmac-parts")
(define home (make-temporary-directory))
(void (plumber-add-flush! (current-plumber) (lambda (_) (delete-directory/files home #:must-exist? #f))))
(set-kernel-home! #:file (build-path home "kernel.rktd") #:shipped shipped)
(define-values (_parts _questions)
  (load-parts! (for/list ([name (in-list '("documents" "history" "settings" "text"))]) (build-path shipped name))))

(define (text s) (make-document (string->rope s)))
(void (register! 'document-kind 'text
                 (make-document-kind 'text #:value/c document? #:decode (lambda (bytes #:source [_source #f]) (make-document (bytes->rope bytes)))
                                     #:encode (lambda (v) (rope->bytes (document-text v)))
                                     #:empty (lambda () (text "")) #:examples (list (text "a\nb")) #:doc "Text.")))

;; ---- a window -------------------------------------------------------------------------------------

;; known: number -> (record -> record), what the window knows of the document. changes: how often anything here changed.
(struct window (known views focus changes))
(define the-window (box (window (hasheqv) (hash) #f 0)))
(define (change-window! #:known [known (window-known (unbox the-window))] #:views [views (window-views (unbox the-window))]
                        #:focus [focus (window-focus (unbox the-window))])
  (set-box! the-window (window known views focus (add1 (window-changes (unbox the-window))))))
(define (workspace-now)
  (define w (unbox the-window))
  (define documents
    (for/hasheqv ([(number r) (in-hash (open-documents))] #:when (record? r))
      (values number ((hash-ref (window-known w) number (lambda () values))
                      (new-document-record number (record-kind r) (record-value r) #f #:version (record-version r))))))
  (define views (for/hash ([(id v) (in-hash (window-views w))] #:when (hash-has-key? documents (view-state-ref v))) (values id v)))
  (workspace documents (list->treelist (sort (hash-keys documents) <)) #f (and (hash-has-key? views (window-focus w)) (window-focus w)) views (treelist)
             (+ (window-changes w) (for/sum ([r (in-hash-values documents)]) (add1 (document-record-version r))))))
(void (register! 'workspace-source 'test workspace-now))

(define (know! number change)
  (define before (hash-ref (window-known (unbox the-window)) number (lambda () values)))
  (change-window! #:known (hash-set (window-known (unbox the-window)) number (lambda (r) (change (before r))))))

;; ---- documents ------------------------------------------------------------------------------------

(define (open! value #:kind [kind 'text] #:source [source #f])
  (define number (call-service 'documents 'open kind (if (string? value) (text value) value)))
  (when source (know! number (lambda (r) (struct-copy document-record r [source source]))))
  number)
;; The number of the workspace's version goes up at this too, by more than what the document counted for in it.
(define (close! number)
  (define version (version-now number))
  (call-service 'documents 'close number)
  (define w (unbox the-window))
  (set-box! the-window (struct-copy window w [changes (+ (window-changes w) version 2)])))
(define (open-view! number id #:selection [selection #f])
  (change-window! #:views (hash-set (window-views (unbox the-window)) id (make-view-state number #:selection selection)) #:focus id))
(define (value-now number) (snapshot-value (call-service 'documents 'read number)))
(define (version-now number) (snapshot-version (call-service 'documents 'read number)))
(define (text-now number) (rope->string (document-text (value-now number))))
;; Each gives the document's version after it, or #f. base: the version the edits are for, whose text must be as long as now's.
(define (edit! number edits #:base [base (version-now number)] #:note [note (hasheq)])
  (call-service 'documents 'commit-one number base (text-change (value-now number) edits) note))
(define (insert! number at s #:base [base (version-now number)] #:note [note (hasheq)]) (edit! number (list (list at at s)) #:base base #:note note))
(define (undo! number) (call-service 'history 'undo number))
(define (redo! number) (call-service 'history 'redo number))
(define (undo-steps number) (call-service 'history 'steps number))

(call-service 'settings 'open #f)
;; scope: as in the file of settings, or #f for everywhere
(define (set-setting! name value [scope #f]) (call-service 'settings 'set name value scope))

;; A context in a view of the document, made for the occasion.
(define (context-on number #:source [source 'script] #:subject [subject no-subject])
  (define id (string->symbol (format "view-of-~a" number)))
  (open-view! number id)
  (make-context (current-workspace) #:view id #:source source #:subject subject))

;; ---- owners ---------------------------------------------------------------------------------------

(define quiet-limits (limits (* 64 1024 1024) 100 400 5000))
;; Each gives the owner, and 'loaded or (list 'failed message); a failure leaves nothing of it.
;; An owner held to no list, as the shell's code is.
(define (with-owner id thunk #:from [from 'installed])
  (define o (owner id from #f (make-custodian kernel-custodian) quiet-limits (hash) #f (make-semaphore)))
  (values o (status-of o (lambda () (call-as-owner o thunk #:role 'load)))))
;; A part, held to the requests given. Its code is the test's and not the part language's, so what stops it is the rest.
;; Racket alone, without the part language.
(define (bare-space) (make-space (make-base-empty-namespace) (hasheq)))
(define (with-part id thunk #:given [requests '()] #:limits [l quiet-limits])
  (define c (make-compartment id #f (bare-space) l #:asked requests #:approved requests))
  (define o (compartment-owner c))
  (values o (status-of o (lambda () (call-in-compartment c thunk #:deadline-ms (limits-load-ms l) #:subject 'start)))))
(define (status-of o start)
  (add-owner! o)
  (with-handlers ([exn:fail? (lambda (e) (unload-owner! o) (list 'failed (exn-message e)))])
    (start)
    'loaded))
(define (unload o) (unload-owner! o))

(define (reports-about id) (filter (lambda (r) (eq? (owner-id (report-owner r)) id)) (recent-reports 200)))
;; Waits for something that happens on another thread. The half minute is for a machine that hangs, not a limit on speed.
(define (eventually ok?)
  (let loop ([left 3000]) (or (ok?) (and (positive? left) (begin (sleep 0.01) (loop (sub1 left)))))))
