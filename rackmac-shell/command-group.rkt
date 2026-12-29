#lang racket/base
;; A group of commands as a menu for the keyboard (rackmac #846): one key opens it, a letter runs a command, and a digit changes a choice that the commands
;; share, such as the order to sort in. A part names the group and gives it a key; the letters, the digits and the choices come from what
;; the commands declare:
;;
;;   (register! 'command-group 'lines (command-group "Lines" '(sort-lines join-lines)))
;;   (register! 'key-binding (key-chord "Mod+Alt+L") (invocation-template 'show-command-group '(lines)))
;;
;; A choice is an argument whose type has a few values to pick from. What was chosen last comes back for the same document, or for another one of its
;; folder. An argument of any other kind is asked for after the letter, as it always is.
(require racket/contract/base racket/list racket/match racket/path racket/string
         (only-in "../rally/rally/main.rkt" button call-soon column row scroll-area setting signal signal-map signal-peek signal-set! text)
         (only-in "../rally/rally/element.rkt" menu-label-text)
         "../rackmac-kernel/main.rkt"
         "entries.rkt" "menus.rkt" "picker.rkt" "workspace.rkt")
(provide show-command-group)

(define-registry-kind command-group
  #:key symbol? #:value command-group? #:access (lambda (r e) (access-to-run r (command-group-commands (entry-value e)) (entry-owner e)))
  #:doc "Commands that one key shows together, each with a letter.")

;; ---- what stands in it ------------------------------------------------------------------------------

;; arguments: those of the commands that it is, which have one name and the same values. values: with #f first where it may be left out, as `none`.
(struct choice (key title name arguments values titles) #:transparent)
(struct offer (key title command applies?) #:transparent)
(define none (string->uninterned-symbol "none"))

(define most-values 12)   ; more are asked for in the picker, where one can search
(define (values-of a ctx)
  (define type (argument-type a))
  (cond
    [(or (argument-many? a) (argument-from-subject? a) (eq? type document-type)) '()]
    [(eq? type boolean-type) '(#f #t)]
    [(presentation-type-candidates type)
     => (lambda (candidates)
          (define all (for/list ([v (candidates ctx)] [_ (in-range (add1 most-values))]) (if (presented? v) (presented-value v) v)))
          (define proposed (and (argument-default a) ((argument-default a) ctx)))
          (cond [(> (length all) most-values) '()]
                [(argument-optional? a) (cons none all)]
                [(member proposed all) (cons proposed (remove proposed all))]
                [else all]))]
    [else '()]))
(define (title-of v) (cond [(eq? v none) "Not chosen"] [(eq? v #t) "Yes"] [(not v) "No"] [else (present-title v)]))

(define (choices-of commands ctx)
  (define found (for*/list ([a (in-list (append-map command-arguments commands))] [its (in-value (values-of a ctx))] #:when (pair? its)) (cons a its)))
  (define alike (group-by (lambda (f) (cons (argument-name (car f)) (map title-of (cdr f)))) found))
  (for/list ([fs (in-list alike)] [digit (in-string "123456789")])
    (match-define (cons a its) (first fs))
    (choice digit (argument-prompt a) (argument-name a) (map car fs) its (map title-of its))))

;; The letter that a menu underlines, or else one of the title's that is free, or any that is.
(define (offers-of commands ctx)
  (define limit (limits-at ctx))
  (define-values (offers _taken)
    (for/fold ([offers '()] [taken '()] #:result (values (reverse offers) taken)) ([c (in-list commands)])
      (define title (command-title c))
      (define marked (regexp-match #px"&([[:alpha:]])" title))
      (define wanted (append (if marked (string->list (second marked)) '()) (string->list title) (string->list "abcdefghijklmnopqrstuvwxyz")))
      (define letter (for/first ([l (in-list wanted)] #:when (let ([l (char-downcase l)]) (and (char<=? #\a l #\z) (not (memv l taken))))) (char-downcase l)))
      (if letter
          (values (cons (offer letter (string-trim (menu-label-text title) "\u2026" #:left? #f) (command-name c)
                               (let ([applies? (command-applies c)]) (and (not (limit (command-name c))) (with-handlers ([exn:fail? (lambda (_) #f)]) (and (applies? ctx) #t)))))
                        offers)
                  (cons letter taken))
          (values offers taken))))
  offers)

;; ---- what was chosen last ---------------------------------------------------------------------------

;; ((group place argument title) ...), newest first: by its title, since a value need not be one that can be written.
(define most-kept 300)
(define kept (setting 'command-group-choices '() #:contract (listof (list/c symbol? string? symbol? string?))))
(define (places ctx)
  (define record (context-record ctx))
  (define source (and record (document-record-source record)))
  (if (path? source) (list (path->string source) (path->string (or (path-only source) source))) '("")))
(define (last-chosen group c ctx)
  (or (for*/or ([place (in-list (places ctx))] [k (in-list (signal-peek kept))])
        (and (equal? (take k 3) (list group place (choice-name c))) (index-of (choice-titles c) (fourth k))))
      0))
(define (keep! group choices chosen ctx)
  (define new (for*/list ([place (in-list (places ctx))] [c (in-list choices)]) (list group place (choice-name c) (list-ref (choice-titles c) (hash-ref chosen (choice-key c))))))
  (define all (remove-duplicates (append new (signal-peek kept)) #:key (lambda (k) (take k 3))))
  (void (signal-set! kept (if (> (length all) most-kept) (take all most-kept) all))))

;; ---- the menu ---------------------------------------------------------------------------------------

(define (show-group! name view)
  (define ctx (make-context (signal-peek workspace-signal) #:view view #:source 'key #:subject (signal-peek subject-signal)))
  (define group (entry-value (or (resolve 'command-group name (context-scope ctx)) (raise-user-error (format "There is no group of commands named ~a here." name)))))
  (define commands
    (for*/list ([n (in-list (command-group-commands group))] [e (in-value (resolve 'command n (context-scope ctx)))] #:when e) (entry-value e)))
  (define choices (choices-of commands ctx))
  (define offers (offers-of commands ctx))
  (define chosen (signal (for/hasheqv ([c (in-list choices)]) (values (choice-key c) (last-chosen name c ctx)))))
  (define (change! c)
    (signal-set! chosen (hash-update (signal-peek chosen) (choice-key c) (lambda (i) (modulo (add1 i) (length (choice-values c)))))))
  (define give! void)
  (define (choose! o) (when (offer-applies? o) (call-soon (lambda () (give! o)))))   ; not while the key is being handled
  (define keys
    (for/fold ([keys (for/hash ([c (in-list choices)]) (values (list (choice-key c)) (lambda () (change! c))))]) ([o (in-list offers)])
      (hash-set keys (list (offer-key o)) (lambda () (choose! o)))))
  (define (offer-line o)
    (line (offer-key o) (button (offer-title o) #:style-class 'subtle #:enabled? (offer-applies? o) #:action (lambda () (choose! o)))))
  (define (choice-line c)
    (line (choice-key c)
          (button (choice-title c) #:style-class 'subtle #:action (lambda () (change! c)))
          (text (signal-map (lambda (now) (list-ref (choice-titles c) (hash-ref now (choice-key c)))) chosen) #:live 'polite)))
  (define title (command-group-title group))
  (define (its-menu)
    (column #:grow 1 #:gap 6 #:align 'stretch #:keys keys
            (text title #:style-class 'heading)
            (scroll-area #:grow 1 (apply column #:gap 2 #:align 'stretch (append (map offer-line offers) (map choice-line choices))))))
  (define (run-it! o)
    (when o
      (define now (signal-peek chosen))
      (keep! name choices now ctx)
      (define c (findf (lambda (c) (eq? (command-name c) (offer-command o))) commands))
      (apply run-from-window! view (offer-command o) #:source 'key #:subject (signal-peek subject-signal)
             (for/list ([a (in-list (command-arguments c))])
               (define its (findf (lambda (ch) (memq a (choice-arguments ch))) choices))
               (define v (if its (list-ref (choice-values its) (hash-ref now (choice-key its))) none))
               (if (eq? v none) '#:missing v)))))
  (set! give! (show-over! title its-menu run-it!)))
(define (line key . elements) (apply row #:gap 8 #:align 'center (text (string (char-upcase key)) #:width 20 #:foreground 'text-2) elements))

(struct named-group (name title) #:transparent
  #:methods gen:presentable
  [(define (present-title g) (named-group-title g))
   (define (present-text g) (named-group-title g))])
(define-presentation-type named-group
  #:contract (lambda (v) (or (symbol? v) (named-group? v))) #:noun "group of commands" #:examples '(recording)
  #:candidates (lambda (ctx)
                 (for/list ([e (in-list (remove-duplicates (resolve-every 'command-group (context-scope ctx)) #:key entry-key))])
                   (named-group (entry-key e) (command-group-title (entry-value e)))))
  #:doc "Commands that one key shows together.")
(define-command (show-command-group [group named-group-type #:prompt "Which group of commands"])
  #:title "Commands by &Letter\u2026" #:help "Shows a group of commands, each with a letter that runs it." #:repeatable? #f
  #:open? #t   ; it runs nothing by itself, so a part may give any group a key
  (let ([name (if (symbol? group) group (named-group-name group))] [view (context-view ctx)])
    (call-soon (lambda () (show-group! name view)))))

(void (register! 'command-group 'recording
                 (command-group "Recording" '(start-recording stop-recording play-recording play-recording-times save-recording)))
      (register! 'key-binding (key-chord "Mod+Alt+R") (invocation-template 'show-command-group '(recording))))
