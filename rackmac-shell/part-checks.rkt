#lang racket/base
;; The checks of a part (rackmac #685): what the person who writes it expects of it, kept with its program, and run by Check This Part as the part is loaded now.
;;
;;   (register! 'part-check "puts words in capitals" (part-check (lambda () (expect (change "a b") "A B"))))
;;   (register! 'part-check "leaves the rest as it is" (command-check 'capitals "one two" "ONE two" #:select '(0 3)))
;;
;; The second kind runs a command in a document of its own, which shows in no tab and is thrown away. Both are in entries.rkt, for parts.
(require racket/contract/base racket/file racket/list racket/path racket/string
         (only-in "../rally/rally/main.rkt" call-soon signal signal-ref signal-set!)
         (only-in "../rally/rally/documents.rkt" document-save! document-set-ref)
         (only-in "../rally/rally/editor.rkt" rope->string selection-cursor selection-single string->rope)
         "../rackmac-kernel/main.rkt" (only-in "../rackmac-kernel/part/documents.rkt" snapshot-value)
         (only-in "../rackmac-kernel/part/text.rkt" document-text make-document)
         "approvals.rkt" "entries.rkt" "files.rkt" "menus.rkt" "own-command.rkt" "panel.rkt" "part-name.rkt" "parts.rkt" "window.rkt" "workspace.rkt")
(provide check-this-part open-part-check
         (contract-out
          [part-checked (-> (or/c #f (cons/c symbol? (listof (cons/c string? (or/c #f string?))))))]))     ; the last part that was checked, and of each check what is wrong

(define-registry-kind part-check
  #:key string? #:value (or/c command-check? (-> any/c)) #:doc "What a part is expected to do, for Check This Part.")

;; ---- running them ---------------------------------------------------------------------------------------

(define longest 10)        ; seconds that a command has

;; Does it on the window's thread and gives what it gave. For another thread.
(define (on-window thunk)
  (define answer (make-channel))
  (call-soon (lambda ()
               (define given (with-handlers ([exn:fail? values]) (thunk)))
               (thread (lambda () (channel-put answer given)))))
  (define given (channel-get answer))
  (if (exn? given) (raise given) given))

(define (words-of e)
  (define cause (and (exn:fail:kernel:owner? e) (exn:fail:kernel:owner-cause e)))
  (exn-message (if (exn? cause) cause e)))

;; What is wrong, or #f.
(define (wrong-with check)
  (with-handlers ([exn:fail? words-of])
    (if (command-check? check) (wrong-after check) (check))))
(define (wrong-after c)
  (define-values (number view) (apply values (on-window (lambda () (open-apart! c)))))
  (dynamic-wind
   void
   (lambda ()
     (define done (run-command-evt (command-check-command c) (make-context (current-workspace) #:view view) #:arguments (command-check-arguments c)))
     (cond [(sync/timeout longest done)
            (define after (rope->string (document-text (snapshot-value (call-service 'documents 'read number)))))
            (not-as-expected after (command-check-after c))]
           [else (stop!) (format "It had not ended after ~a seconds." longest)]))
   (lambda ()
     (on-window (lambda () (change-workspace! (close-change number)) (call-service 'documents 'close number))))))
;; A document in a view that has no tab. -> (list number view)
(define (open-apart! c)
  (define text (command-check-before c))
  (define select (command-check-select c))
  (define number (call-service 'documents 'open (command-check-kind c) (make-document (string->rope text))))
  (define view (string->symbol (format "check-~a" number)))
  (change-workspace! (open-change number #f)
                     (view-change view (make-view-state number #:selection (if select (selection-single (first select) (second select)) (selection-cursor 0)) #:modes '())))
  (list number view))

;; ---- the panel ------------------------------------------------------------------------------------------

(define checked (signal #f))
(define (part-checked) (signal-ref checked))
(define (outcome problem) (if problem (string-append "Wrong. " problem) "As expected"))

(struct checked-line (part title)
  #:transparent #:methods gen:presentable [(define (present-text l) (checked-line-title l)) (define (present-title l) (checked-line-title l))])
(define-presentation-type checked-line
  #:contract checked-line? #:noun "check" #:default 'open-part-check #:examples (list (checked-line 'capitals "puts words in capitals")) #:doc "A check of a part, in the panel Checks.")

;; The program in which the check stands, with the caret at it.
(define-command (open-part-check [line checked-line-type #:from-subject])
  #:title "Go to This Check" #:help "Opens the part's program where this check is." #:repeatable? #f
  (call-soon
   (lambda ()
     (define folder (build-path (parts-folder) (symbol->string (checked-line-part line))))
     (define written (format "~s" (checked-line-title line)))
     (define programs (if (directory-exists? folder) (filter (lambda (p) (path-has-extension? p #".rkt")) (directory-list folder #:build? #t)) '()))
     (for/first ([p (in-list programs)] #:when (string-contains? (file->string p) written))
       (define view (open-file! p))
       (define record (and view (view-record (current-workspace) view)))
       (define place (and record (regexp-match-positions (regexp-quote written) (rope->string (document-text (document-record-value record))))))
       (when place (update-view! view #:selection (selection-single (caar place) (cdar place))))))))

(define (rows _ctx)
  (define now (signal-ref checked))
  (if now
      (for/list ([c (in-list (cdr now))] [i (in-naturals)]) (panel-item i (list (car c) (outcome (cdr c))) (checked-line (car now) (car c)) '() #f))
      '()))

;; ---- the command ----------------------------------------------------------------------------------------

(define (tell! words [level 'info]) (change-workspace! (message-change (make-message words #:level level))))
;; As they stand in the program: the registry gives the last one first.
(define (checks-of id)
  (reverse (filter (lambda (e) (eq? (owner-id (entry-owner e)) id)) (registry-entries 'part-check))))
(define (check! id)
  (define its (checks-of id))
  (cond
    [(null? its) (tell! (format "The part \u201C~a\u201D has no checks. Making a Part, in Rackmac's manual, says how to write one." (part-name id)) 'warning)]
    [else
     (void
      (thread
       (lambda ()
         (define found (for/list ([e (in-list its)]) (cons (entry-key e) (wrong-with (entry-value e)))))
         (call-soon
          (lambda ()
            (signal-set! checked (cons id found))
            (define wrong (count cdr found))
            (define all (length found))
            (if (zero? wrong)
                (tell! (format "The part \u201C~a\u201D does what is expected of it: ~a." (part-name id) (if (= all 1) "1 check" (format "~a checks" all))))
                (tell! (format "The part \u201C~a\u201D: ~a of ~a ~a wrong." (part-name id) wrong (if (= all 1) "1 check" (format "~a checks" all)) (if (= wrong 1) "is" "are")) 'warning))
            (define w (current-workspace))
            (unless (panel-in-front? (shown-layout w) 'part-checks) (void (run-from-window! (active-view w) 'show-panel 'part-checks))))))))]))

(define-command (check-this-part)
  #:title "Chec&k This Part" #:help "Saves the part you are writing, turns it on, and runs the checks that are written in it." #:repeatable? #f
  #:applies (lambda (ctx) (and (not (safe-mode?)) (its-part ctx) #t))
  (let ([folder (its-part ctx)] [view (context-view ctx)])
    (call-soon (lambda ()
                 (define d (document-set-ref files view))
                 (when d (document-save! d (lambda () (load-with-approval! folder #:owner (open-shell!) #:on-allowed check!))))))))

(void (register! 'panel 'part-checks (panel "Checks" 'bottom rows #:type 'checked-line #:activate-on 'click #:columns '(("Check" #f) ("Result" #f)) #:empty "Choose Tools > Check This Part."))
      (register! 'menu-item 'check-this-part (menu-item 'check-this-part 'tools 20 25)))
