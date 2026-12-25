#lang racket/base
;; Writing a command of one's own without leaving Rackmac: New Command makes a part with a command that works and opens it, and Load This Part
;; saves it, asks whether to allow it, and puts it in the place of the version that was loaded.
(require racket/contract/base racket/file racket/string
         (only-in "../rally/rally/main.rkt" call-soon document-save! document-set-ref)
         "../rackmac-kernel/main.rkt" "approvals.rkt" "files.rkt" "menus.rkt" "parts.rkt" "window.rkt" "workspace.rkt")
(provide new-command load-this-part
         (contract-out [make-own-command! (-> string? path?)]))   ; the folder of a new part whose command has this title

(define (make-own-command! title)
  (define id (free-id title))
  (define folder (build-path (parts-folder) (symbol->string id)))
  (make-directory* folder)
  (display-to-file (format "(part 1\n (id ~a))\n" id) (build-path folder "part.rktd"))
  (display-to-file (source-of id title) (build-path folder "main.rkt"))
  folder)

;; A name for the part and its command that nobody has: small letters, digits and hyphens.
(define (free-id title)
  (define words (string-trim (regexp-replace* #px"[^a-z0-9]+" (string-foldcase title) "-") "-"))
  (define base (if (string=? words "") "my-command" words))
  (define (taken? name)
    (define id (string->symbol name))
    (or (memq id '(kernel person)) (memq id (shipped-parts)) (registry-lookup 'command id) (approved-before? id)
        (directory-exists? (build-path (parts-folder) name))))
  (let try ([name base] [n 2])
    (if (taken? name) (try (format "~a-~a" base n) (add1 n)) (string->symbol name))))
(define (approved-before? id) (ormap (lambda (a) (eq? (approval-part a) id)) (approvals-now)))

(define (source-of id title)
  (string-append
   "#lang rackmac/part\n"
   ";; Your command. Change it, then choose Tools > Load This Part: the new version takes the place of this one at once.\n"
   "(require rackmac/documents rackmac/text)\n"
   "(provide start)\n\n"
   ";; What is put in place of the words that are selected.\n"
   "(define (change words)\n"
   "  (if (string=? words \"\") \"Hello!\" (string-upcase words)))\n\n"
   "(define (start _grants)\n"
   (format "  (register! 'command '~a\n" id)
   (format "             (make-command '~a run #:title ~s #:help \"Puts the selected words in capitals.\"\n" id title)
   "                           #:applies (lambda (context) (document? (context-value context)))\n"
   "                           #:arguments (list (make-argument 'document document-handle-type)))))\n\n"
   ";; Runs when you choose the command, with the document that you are in.\n"
   "(define (run context document)\n"
   "  (define now (call-service 'documents 'read document))\n"
   "  (define content (snapshot-value now))\n"
   "  (define place (or (context-selection context) (list 0 0)))\n"
   "  (define words (substring (rope->string (document-text content)) (car place) (cadr place)))\n"
   "  (define edits (list (list (car place) (cadr place) (change words))))\n"
   (format "  (call-service 'documents 'commit-one document (snapshot-version now) (text-change content edits) (hasheq 'label ~s))\n" title)
   "  (void))\n"))

(define-command (new-command [title string-type #:prompt "What the command is called"])
  #:title "New &Command\u2026" #:help "Makes a command of your own, which you can change while Rackmac runs." #:repeatable? #f
  (call-soon (lambda () (void (open-file! (build-path (make-own-command! title) "main.rkt"))))))

;; ---- loading what is in front ------------------------------------------------------------------------

(define (its-part ctx)
  (define record (context-record ctx))
  (define source (and record (document-record-source record)))
  (and source (part-of-file source)))

(define-command (load-this-part)
  #:title "&Load This Part" #:help "Saves the part you are writing and turns it on, in place of the version before." #:repeatable? #f
  #:applies (lambda (ctx) (and (not (safe-mode?)) (its-part ctx) #t))
  (let ([folder (its-part ctx)] [view (context-view ctx)])
    (call-soon (lambda ()
                 (define d (document-set-ref files view))
                 (when d (document-save! d (lambda () (load-with-approval! folder #:owner (open-shell!) #:on-allowed told!))))))))
(define (told! id)
  (change-workspace! (message-change (make-message (format "Your part \u201c~a\u201d is on." id) #:level 'info))))

(void (register! 'menu-item 'new-command (menu-item 'new-command 'tools 20 10))
      (register! 'menu-item 'load-this-part (menu-item 'load-this-part 'tools 20 20))
      (register! 'key-binding (key-chord "Mod+Shift+R") (invocation-template 'load-this-part '())))
