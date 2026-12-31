#lang racket/base
;; Changing one definition of a part of Rackmac's own (rackmac #1060, docs/REDESIGN.md §3.10). The person's version is in a file of theirs, and the loader makes a copy
;; of the part with it, which takes the part's place. All else of the part stays Rackmac's, so an update reaches it.
(require racket/contract/base racket/file racket/list racket/path racket/string
         (only-in "../rally/rally/main.rkt" ask-choice call-soon window?)
         (only-in "../rally/rally/editor.rkt" sel-range-head selection-cursor selection-main)
         "../rackmac-kernel/main.rkt"
         "approvals.rkt" "compare-window.rkt" "files.rkt" "menus.rkt" "own-command.rkt" "part-name.rkt" "parts.rkt" "shown-source.rkt" "start.rkt" "window.rkt" "workspace.rkt")
(provide change-this-definition use-rackmacs-definition
         (contract-out
          ;; The part, the name of its module, and the definition: the file with the person's version, a new one or the one that is there.
          [change-definition! (-> symbol? string? symbol? path?)]
          ;; For the Parts window, which it is asked in. on-done: called once it is done.
          [take-back! (-> own-part? patch? window? (-> any) void?)]                   ; asks first
          [keep-mine! (-> own-part? patch? window? (-> any) void?)]                   ; though Rackmac's own is another by now
          [compare-with-own! (-> own-part? patch? void?)]
          [edit-mine! (-> own-part? patch? void?)]))

;; ---- making one -------------------------------------------------------------------------------------

(define (change-definition! id module name)
  (define its (part-named id))
  (define now (or (definition-named (build-path shipped-folder (symbol->string id) module) name) (raise-arguments-error 'change-definition! "there is no such definition" "part" id "module" module "name" name)))
  (define patches (if its (map car (own-part-patches its)) '()))
  (define there (findf (lambda (p) (and (eq? (patch-name p) name) (string=? (patch-module p) module))) patches))
  (define folder (if its (own-part-path its) (free-folder (format "my-~a" id))))
  (cond
    [there (build-path folder (patch-file there))]
    [else
     (define file (free-file id folder (format "~a-~a" (regexp-replace #rx"[.]rkt$" module "") (string-trim (regexp-replace* #px"[^A-Za-z0-9]+" (symbol->string name) "-") "-"))))
     (make-directory* folder)
     (change-own-files! folder (lambda ()
     (display-to-file (string-append "#lang rackmac/part\n"
                                     (format ";; Your version of ~a, from ~a of Rackmac's own part \u201C~a\u201D. Change it, then choose Tools > Load This Part.\n" name module (part-name id))
                                     ";; All else of the part stays Rackmac's own. Tools > Parts compares the two, and has Rackmac's back.\n\n"
                                     (part-definition-text now) "\n")
                      (build-path folder file))
     (write-patches! folder id (append patches (list (patch file module name (part-definition-hash now)))))))
     (build-path folder file)]))
(define (part-named id) (findf (lambda (p) (and (eq? (own-part-id p) id) (or (own-part-copy p) (pair? (own-part-patches p))))) (own-parts)))
(define (definition-named file name) (findf (lambda (d) (eq? (part-definition-name d) name)) (module-definitions file)))
(define (write-patches! folder id patches)
  (define lines (for/list ([p (in-list patches)]) (format "~s" (list (patch-file p) (patch-module p) (patch-name p) (patch-replaces p)))))
  (display-to-file (format "(part 1\n (id ~a)\n (patches ~a))\n" id (string-join lines "\n          ")) (build-path folder "part.rktd") #:exists 'truncate))
;; A name that no file of the folder has, nor a module of Rackmac's own part, so that an error's place names one file.
(define (free-file id folder base)
  (define taken (map (lambda (f) (string-downcase (path->string f)))
                     (append (directory-list (build-path shipped-folder (symbol->string id))) (if (directory-exists? folder) (directory-list folder) '()))))
  (let try ([n 1])
    (define name (format "~a~a.rkt" base (if (= n 1) "" (format "-~a" n))))
    (if (member (string-downcase name) taken) (try (add1 n)) name)))

(define-command (change-this-definition)
  #:title "Change This De&finition" #:repeatable? #f #:scope (in-kind 'code)
  #:help "Makes a version of your own of the definition at the caret, in one of the parts that Rackmac is made of. The rest of the part stays Rackmac's own."
  #:applies (lambda (ctx) (and (its-module ctx) #t))
  (let* ([its (its-module ctx)] [path (path-shown (context-view ctx))] [at (caret-in ctx)]
         [d (findf (lambda (d) (<= (part-definition-from d) at (part-definition-to d))) (module-definitions path))])
    (unless d (raise-user-error "The caret is in no definition. Put it in one that begins with (define, and choose this again."))
    (define-values (id module name) (values (car its) (cdr its) (part-definition-name d)))
    (define mine (part-named id))
    (call-soon
     (lambda ()
       (cond
         [(and mine (null? (own-part-patches mine)))
          (define file (build-path (own-part-path mine) module))
          (void (open-file! (if (file-exists? file) file (build-path (own-part-path mine) "part.rktd"))))
          (tell! (format "You have a copy of the whole part \u201C~a\u201D already. Change \u201C~a\u201D in it." (part-name id) name))]
         [else
          (open-at-definition! (change-definition! id module name) name)
          (tell! (format "This is your version of \u201C~a\u201D. Change it, then choose Tools > Load This Part. The rest of the part stays Rackmac\u2019s own." name))])))))
(define (its-module ctx)
  (define view (context-view ctx))
  (define path (and view (path-shown view)))
  (and path (shipped-module path)))
(define (caret-in ctx)
  (define its (view-of (context-workspace ctx) (context-view ctx)))
  (define selection (and its (view-state-selection its)))
  (if selection (sel-range-head (selection-main selection)) 0))
(define (tell! words) (change-workspace! (message-change (make-message words #:level 'info))))
(define (open-at-definition! file name)
  (define view (open-file! file))
  (define d (with-handlers ([exn:fail? (lambda (_) #f)]) (definition-named file name)))
  (when (and view d) (update-view! view #:selection (selection-cursor (part-definition-from d))))
  (void (open-shell!)))

;; ---- those there are --------------------------------------------------------------------------------

(define (file-of part p) (build-path (own-part-path part) (patch-file p)))
(define (edit-mine! part p) (open-at-definition! (file-of part p) (patch-name p)))
(define (compare-with-own! part p)
  (define now (cdr (assoc p (own-part-patches part))))
  (define mine (with-handlers ([exn:fail? (lambda (_) #f)]) (definition-named (file-of part p) (patch-name p))))
  (compare-texts! "Yours" (if mine (part-definition-text mine) (file->string (file-of part p)))
                  "Rackmac\u2019s own" (if now (part-definition-text now) "") #:language 'racket))

(define (take-back! part p window on-done)
  (define file (file-of part p))
  (ask-choice window (format "Use Rackmac\u2019s own \u201C~a\u201D again?" (patch-name p)) '("Take Back" "Cancel")
              (lambda (answer)
                (when (eqv? answer 0)
                  (with-handlers ([exn:fail? (lambda (e) (ask-choice window "That could not be done." '("OK") void #:detail (exn-message e) #:default 0))])
                    (without! part p window on-done))))
              #:detail "Your version goes to the trash." #:default 0))
(define (without! part p window on-done)
  (define-values (id folder) (values (own-part-id part) (own-part-path part)))
  (define left (remove p (map car (own-part-patches part))))
  (define approval (and (memq (own-part-state part) '(on off)) (with-handlers ([exn:fail? (lambda (_) #f)]) (approval-for folder))))
  (cond
    [(null? left)
     (withdraw! id)                                   ; which has Rackmac's own part back
     (when (part-off? id) (turn-on-part! id))
     (delete-file (build-path folder "part.rktd"))
     (discard! (file-of part p))
     (when (null? (directory-list folder)) (delete-directory folder))]
    [else
     (change-own-files! folder (lambda () (write-patches! folder id left)))
     (discard! (file-of part p))
     ;; The person allowed all that is left, as part of what there was.
     (define q (and approval (part-question folder)))
     (when q (answer-question! q (filter (lambda (r) (member r (question-requests q))) (approval-grants approval))
                             #:inside? (let-inside? (approval-grants approval))))
     (unless (memq (own-part-state part) '(off safe-mode)) (load-with-approval! folder #:owner window #:on-allowed (lambda (_id) (on-done))))])
  (void (on-done)))
;; Without a trash the file stays where it is, and nothing uses it.
(define (discard! file)
  (define view (view-of-file file))
  (when view (give-up-file! view))
  (with-handlers ([exn:fail? (lambda (e) (log-warning "rackmac: ~a was not moved to the trash: ~a" file (exn-message e)))])
    ((entry-value (registry-lookup 'host-door 'trash)) file)))

(define (keep-mine! part p window on-done)
  (define-values (id folder) (values (own-part-id part) (own-part-path part)))
  (define now (cdr (assoc p (own-part-patches part))))
  (unless now (raise-user-error (format "Rackmac\u2019s own part has no \u201C~a\u201D any more. Take yours back." (patch-name p))))
  (change-own-files! folder (lambda ()
    (write-patches! folder id (for/list ([its (in-list (map car (own-part-patches part)))]) (if (equal? its p) (struct-copy patch p [replaces (part-definition-hash now)]) its)))))
  (load-with-approval! folder #:owner window #:on-allowed (lambda (_id) (on-done))))

;; The change whose file is in front: its part and the patch, or #f and #f.
(define (patch-in-front ctx)
  (define path (and (context-view ctx) (path-shown (context-view ctx))))
  (define folder (and path (part-of-file path)))
  (define its (and folder (findf (lambda (p) (equal? (own-part-path p) folder)) (own-parts))))
  (define p (and its (findf (lambda (p) (equal? (file-of its p) path)) (map car (own-part-patches its)))))
  (values (and p its) p))
(define-command (use-rackmacs-definition)
  #:title "Use Rackmac\u2019s &Own Definition\u2026" #:help "Takes back the change of a definition that this file has, so that Rackmac's own is used again." #:repeatable? #f #:scope (in-kind 'code)
  #:applies (lambda (ctx) (let-values ([(_part p) (patch-in-front ctx)]) (and p #t)))
  (let-values ([(part p) (patch-in-front ctx)])
    (call-soon (lambda () (take-back! part p (open-shell!) (lambda () (tell! (format "Rackmac\u2019s own \u201C~a\u201D is used again." (patch-name p)))))))))

(void (register! 'menu-item 'use-rackmacs-definition (menu-item (list 'when-it-applies 'use-rackmacs-definition) 'tools 20 18) #:scope (in-kind 'code))
      (register! 'menu-item 'change-this-definition (menu-item (list 'when-it-applies 'change-this-definition) 'tools 20 17) #:scope (in-kind 'code))
      (register! 'menu-item 'context-change-this-definition (menu-item (list 'when-it-applies 'change-this-definition) 'context 6 30) #:scope (in-kind 'code)))
