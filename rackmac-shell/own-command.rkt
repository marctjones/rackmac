#lang racket/base
;; Writing a command of one's own without leaving Rackmac: New Command makes a part with a command that works and opens it, and Load This Part
;; saves it, asks whether to allow it, and puts it in the place of the version that was loaded.
(require racket/contract/base racket/file racket/list racket/path racket/port racket/string
         (only-in "../rally/rally/main.rkt" call-soon)
         (only-in "../rally/rally/documents.rkt" document-save! document-set-ref)
         "../rackmac-kernel/main.rkt" "approvals.rkt" "files.rkt" "menus.rkt" "part-name.rkt" "parts.rkt" "recording.rkt" "start.rkt" "window.rkt" "workspace.rkt")
(provide new-command save-recording load-this-part customize-a-copy
         (contract-out
          ;; The folder of a new part whose command has this title. steps: of a recording that it does (recording.rkt).
  [make-own-command! (->* (string?) (#:steps (or/c #f list?)) path?)]
          ;; The folder of the person's copy of the part of Rackmac's own with this name: a new one, or the one that is there.
          [copy-of-shipped! (-> symbol? path?)]
          [free-folder (-> string? path?)]                    ; in the parts folder, with this name or one like it
          [its-part (-> context? (or/c #f path?))]            ; the folder of the person's part whose file is in front
          ;; Writes what the part's program plainly needs into its manifest, where the person is asked about it. Gives what was missing.
          [ask-for-what-it-needs! (-> path? (listof request?))]
          [customize! (-> symbol? void?)]))           ; makes it and opens it

(define (make-own-command! title #:steps [steps #f])
  (define id (free-id title))
  (define-values (source needs) (if steps (steps->source id title steps) (values (source-of id title) '())))
  (define folder (build-path (parts-folder) (symbol->string id)))
  (make-directory* folder)
  (change-own-files! folder (lambda ()
  (display-to-file (format "(part 1\n (id ~a)~a)\n" id (if (null? needs) "" (format "\n ~s" (cons 'needs needs)))) (build-path folder "part.rktd"))
  (display-to-file source (build-path folder "main.rkt"))))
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
   ";; Your command. Change it, then choose Tools > Load This Part. While it is on, Tools > Run This Definition puts a change to use at once.\n\n"
   (format "(define-command (~a ctx)\n" id)
   "  \"Puts the selected words in capitals.\"\n"
   (format "  #:title ~s\n" title)
   "  (replace-selection! ctx (string-upcase (selected-text ctx))))\n"))

(define-command (new-command [title string-type #:prompt "What the command is called"])
  #:title "New &Command\u2026" #:help "Makes a command of your own, which you can change while Rackmac runs." #:repeatable? #f
  (call-soon (lambda () (void (open-file! (build-path (make-own-command! title) "main.rkt"))))))

(define-command (save-recording [title string-type #:prompt "What the command is called"])
  #:title "Save Recording as a &Command\u2026" #:help "Makes a command of your own that does what you recorded, and opens it." #:repeatable? #f
  #:applies (lambda (_ctx) (and (not (recording?)) (pair? (recorded-steps))))
  (let ([folder (make-own-command! title #:steps (recorded-steps))])
    (call-soon (lambda () (void (open-file! (build-path folder "main.rkt")))))))

;; ---- what it asks for --------------------------------------------------------------------------------

;; The rest of the file stays as the person wrote it.
(define (ask-for-what-it-needs! folder)
  (define missing (with-handlers ([exn:fail? (lambda (_) '())]) (unasked-requests folder)))   ; loading it tells what is wrong
  (unless (null? missing)
    (define file (build-path folder "part.rktd"))
    (define text (file->string file))
    (define form (call-with-input-string text (lambda (in) (port-count-lines! in) (read-syntax file in))))
    (define (end-of stx) (+ (sub1 (syntax-position stx)) (syntax-span stx) -1))
    (define needs (findf (lambda (f) (let ([parts (syntax->list f)]) (and parts (pair? parts) (eq? 'needs (syntax-e (car parts)))))) (syntax->list form)))
    (define at (end-of (or needs form)))
    (define words (string-join (map (lambda (q) (format "~s" q)) missing) "\n        "))
    (display-to-file (string-append (substring text 0 at) (if needs (string-append "\n        " words) (format "\n (needs ~a)" words)) (substring text at)) file #:exists 'truncate))
  missing)

;; ---- a copy of one of Rackmac's own parts --------------------------------------------------------------

;; It has the original's name, since it takes its place, and its manifest says which version it is a copy of (docs/KERNEL.md §9.6).
(define (copy-of-shipped! id)
  (define (its-copy? p) (and (eq? (own-part-id p) id) (own-part-copy p)))
  (define there (findf its-copy? (own-parts)))
  (cond
    [there (own-part-path there)]
    [else
     (define from (build-path shipped-folder (symbol->string id)))
     (define-values (_manifest hash) (read-part-manifest from))
     (define folder (free-folder (format "my-~a" id)))
     (make-directory* folder)
     (for ([file (in-list (directory-list from))] #:when (path-has-extension? file #".rkt")) (copy-file (build-path from file) (build-path folder file)))
     (display-to-file (string-replace (file->string (build-path from "part.rktd")) (format "(id ~a)" id) (format "(id ~a)\n (copy-of ~s)" id hash))
                      (build-path folder "part.rktd"))
     folder]))
(define (free-folder name)
  (let try ([n 1])
    (define folder (build-path (parts-folder) (if (= n 1) name (format "~a-~a" name n))))
    (if (or (directory-exists? folder) (file-exists? folder)) (try (add1 n)) folder)))

(define (customize! id)
  (if (for/or ([p (in-list (own-parts))]) (and (eq? (own-part-id p) id) (pair? (own-part-patches p))))
      (change-workspace!
       (message-change (make-message (format "You have changed single definitions of \u201c~a\u201d. Take them back in Tools > Parts before you change a copy of all of it." (part-name id)) #:level 'warning)))
      (customize-copy! id)))
(define (customize-copy! id)
  (define new? (not (findf (lambda (p) (and (eq? (own-part-id p) id) (own-part-copy p))) (own-parts))))
  (define folder (copy-of-shipped! id))
  (when new? (claim-part! folder))
  (define-values (manifest _hash) (read-part-manifest folder))
  (void (open-file! (build-path folder (part-manifest-main manifest))))
  (change-workspace!
   (message-change (make-message (format "This is your copy of \u201c~a\u201d. Change it, then choose Tools > Load This Part to use it in place of Rackmac\u2019s own." (part-name id))
                                 #:level 'info))))

(struct shipped-part (id) #:transparent
  #:methods gen:presentable
  [(define (present-title p) (part-name (shipped-part-id p)))
   (define (present-text p) (part-name (shipped-part-id p)))])
(define-presentation-type shipped-part
  #:contract shipped-part? #:noun "part" #:examples (list (shipped-part 'editor)) #:candidates (lambda (_ctx) (map shipped-part (shipped-parts)))
  #:doc "One of the parts that Rackmac is made of.")
(define-command (customize-a-copy [part shipped-part-type #:prompt "Which part of Rackmac to change"])
  #:title "&Customize a Copy\u2026" #:help "Copies one of Rackmac's own parts for you to change. Yours is used in its place once you load it." #:repeatable? #f
  (call-soon (lambda () (customize! (shipped-part-id part)))))

;; ---- loading what is in front ------------------------------------------------------------------------

(define (its-part ctx)
  (define record (context-record ctx))
  (define source (and record (document-record-source record)))
  (and source (part-of-file source)))

(define-command (load-this-part)
  #:title "&Load This Part" #:help "Saves the part you are writing and turns it on, in place of the version before. What its program needs is added to what it asks for." #:repeatable? #f
  #:applies (lambda (ctx) (and (not (safe-mode?)) (its-part ctx) #t))
  (let ([folder (its-part ctx)] [view (context-view ctx)])
    (call-soon (lambda ()
                 (define d (document-set-ref files view))
                 (when d (document-save! d (lambda ()
                                             (change-own-files! folder (lambda () (ask-for-what-it-needs! folder)))
                                             (load-with-approval! folder #:owner (open-shell!) #:on-allowed told!))))))))
(define (told! id)
  (change-workspace! (message-change (make-message (format (if (memq id (shipped-parts)) "Your copy of \u201c~a\u201d is used now, in place of Rackmac\u2019s own." "Your part \u201c~a\u201d is on.") (part-name id)) #:level 'info))))

(void (register! 'menu-item 'new-command (menu-item 'new-command 'tools 20 10))
      (register! 'menu-item 'save-recording (menu-item 'save-recording 'tools 15 50))
      (register! 'menu-item 'load-this-part (menu-item 'load-this-part 'tools 20 20))
      (register! 'menu-item 'customize-a-copy (menu-item 'customize-a-copy 'tools 20 15))
      (register! 'key-binding (key-chord "Mod+Shift+R") (invocation-template 'load-this-part '())))
