#lang racket/base
;; How this window asks for what a command still needs (docs/SERVICES.md §7.1): one argument after another, in the picker, with a way back to the one before. What can
;; be picked are the candidates of the argument's type; without any, the answer is typed and the type reads it. A file or a folder is picked
;; in the system's dialog, and a new name is typed in the row of what gets it (panel.rkt's renames), and the command is given a grant for that one.
(require racket/contract/base racket/list racket/match
         (only-in "../rally/rally/main.rkt" call-soon choose-file signal-peek) (only-in "../rally/rally/element.rkt" menu-label-text)
         "../rackmac-kernel/main.rkt" "day-picker.rkt" "entries.rkt" "panels.rkt" "picked.rkt" "picker.rkt" "view-asking.rkt" "workspace.rkt")
(provide (contract-out [can-ask-for? (-> argument? boolean?)]))

;; A symbol is a name of the program's, which nobody is asked to type.
(define (can-ask-for? a)
  (define type (argument-type a))
  (and (or (presentation-type-candidates type) (yes-or-no? type) (hash-ref dialogs (presentation-type-name type) #f)
           (and (presentation-type-read type) (not (eq? (presentation-type-name type) 'symbol))))
       #t))
(define (yes-or-no? type) (eq? (presentation-type-name type) 'boolean))
;; The kernel's types that the system's dialog answers: the dialog, and what is granted. One to write in may be new.
(define dialogs
  (hasheq 'file-to-read '(open file read) 'file-to-write '(save file read-write)
          'folder-to-read '(folder folder read) 'folder-to-write '(folder folder read-write)))

;; On the loop's thread, which goes on; the picker shows at the window's next turn.
(define (ask command missing ctx answered)
  (define impossible (findf (lambda (a) (not (can-ask-for? a))) missing))
  (cond
    [impossible
     ;; Not raised: that would count as a failure of the asker's own.
     (arrange! (message-change (make-message (format "~a needs to be given a ~a." (menu-label-text (command-title command))
                                                     (presentation-type-noun (argument-type impossible)))
                                             #:level 'warning)))
     (answered cancelled)]
    [else (call-soon (lambda () (ask-next command missing ctx answered)))]))

(define (told outcome)     ; nobody waits for the command any longer, so why it failed is said here
  (match outcome [(cons 'raise (? exn? e)) (arrange! (failure-told e))] [_ (void)]))
(define (ask-next command missing ctx answered)
  ;; before: the argument that each answer is for, the last first
  (let next ([left missing] [answers '()] [before '()] [problem #f] [typed #f])
    (cond
      [(null? left) (answered (reverse answers) #:ended told)]
      [(hash-ref dialogs (presentation-type-name (argument-type (first left))) #f)
       => (lambda (how) (pick-place! command (first left) how
                                     (lambda (v) (if v (next (rest left) (cons (if (argument-many? (first left)) (list v) v) answers) (cons (first left) before) #f #f) (answered cancelled)))))]
      [else
       (define a (first left))
       (define type (argument-type a))
       ;; a part's own list of what there is can fail: then the command is not run, and the person is told
       (define-values (choices failed)
         (with-handlers ([exn:fail? (lambda (e) (values '() e))]) (values (choices-for a ctx) #f)))
       (define (take v) (next (rest left) (cons (if (argument-many? a) (list v) v) answers) (cons a before) #f #f))
       ;; What was typed there is there again.
       (define (back!)
         (define its (first answers))
         (next (cons (first before) left) (rest answers) (rest before) #f (and (or (string? its) (number? its)) (null? (choices-for (first before) ctx)) (as-typed its))))
       (define (typed! answer)
         (define v ((presentation-type-read type) answer))
         (if (and v (presentation-type-accepts? type v))
             (take v)
             (next left answers before (format "\u201c~a\u201d is not a ~a." answer (presentation-type-noun type)) answer)))
       (define initial (or typed (and (null? choices) (as-typed (proposed a ctx))) ""))
       (define (ask-day!)
         (pick-day! (menu-label-text (command-title command)) (argument-prompt a) initial
                    (lambda (answer) (if answer (take answer) (answered cancelled))) #:back (and (pair? before) back!)))
       (define (ask-in-picker!)
         (define request
           (pick-request (menu-label-text (command-title command)) (argument-prompt a) problem
                         (for/list ([v (in-list choices)] [i (in-naturals)])
                           (candidate i (cond [(eq? v #t) "Yes"] [(not v) "No"] [else (present-title v)]) #f #f))
                         (and (null? choices) (presentation-type-read type) #t)
                         initial))
         (pick! request #:back (and (pair? before) back!)
                #:values (for/list ([v (in-list choices)] [i (in-naturals)])
                           (presented v (address 'workspace (list 'picker i)) (workspace-version (signal-peek workspace-signal)) (presentation-type-name type)))
                (lambda (answer)
                  (cond
                    [(not answer) (answered cancelled)]
                    [(candidate? answer) (take (list-ref choices (candidate-key answer)))]
                    [else (typed! answer)]))))
       (when failed (arrange! (failure-told failed)) (answered cancelled))
       (unless (or failed (and (null? choices) (null? (rest left)) (null? before) (not typed) (presentation-type-read type)
                    (name-in-row! (command-name command) (context-subject ctx) initial (lambda (answer) (if answer (typed! answer) (answered cancelled))))))
         (case (presentation-type-name type)
           [(day) (ask-day!)]
           [(view-question) (ask-question! (menu-label-text (command-title command)) initial (lambda (answer) (if answer (take answer) (answered cancelled))) #:back (and (pair? before) back!))]
           [else (ask-in-picker!)]))])))

;; take: is given a grant, which ends with the command's part, or #f.
(define (pick-place! command a how take)
  (define-values (dialog kind mode) (apply values how))
  (define its (registry-lookup 'command (command-name command)))
  (choose-file #f dialog #:title (or (argument-prompt a) (menu-label-text (command-title command)))
               (lambda (paths)
                 (define path (and (pair? paths) (first paths)))
                 (define g (and path (picked-grant path kind mode #:for (and its (entry-owner its)))))
                 (when (and path (not g))
                   (change-workspace! (message-change (make-message (format "\u201c~a\u201d is Rackmac\u2019s own, and no command is given it." path) #:level 'warning))))
                 (take g))))

;; A value as the text to begin with in the field, such as a number.
(define (as-typed v) (if (or (not v) (string? v)) v (present-title v)))
;; What the command proposes for the argument, or #f: the first of the choices, or what the answer that is typed begins with.
(define (proposed a ctx) (and (argument-default a) ((argument-default a) ctx)))
(define (choices-for a ctx)
  (define type (argument-type a))
  (define candidates (presentation-type-candidates type))
  (define all (cond [candidates (for/list ([v (candidates ctx)]) v)] [(yes-or-no? type) '(#t #f)] [else '()]))
  (define first-one (and (pair? all) (proposed a ctx)))
  (if first-one (cons first-one (remove first-one all)) all))

(void (register! 'service 'asker (make-provider 'window ask "Rackmac's window")))
