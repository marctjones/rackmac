#lang racket/base
;; The keys service (docs/SERVICES.md §7.3; rackmac #892): what a key, or keys in a row, run.
;;
;; A single key is the kernel's `key-binding` entry. Keys in a row are a `key-sequence`, and a `key-preset` is a named set
;; of both, chosen by the setting keys.preset:
;;
;;   (register! 'key-binding (key-chord "Mod+Shift+L") (invocation-template 'sort-lines '()))
;;   (register! 'key-sequence (list (key-chord "Mod+K") (key-chord "S")) (invocation-template 'sort-lines '()))
;;   (register! 'key-preset 'mine (list (cons '("Mod+K" "U") (invocation-template 'undo '()))))
;;
;; An entry wins over the preset's line for the same keys. Which step a key takes is the service 'keys, so a provider can
;; give keys other ways to work, such as modes, over the same entries. The Stop key is the kernel's and never gets here.
(require racket/contract/base racket/list racket/string
         (only-in "../rally/main.rkt" computed set-property! shortcut->string signal signal-observe! signal-peek signal-ref signal-set!
                  while-attached!)
         "../rackmac-kernel/main.rkt" "registry-changes.rkt" "workspace.rkt")

(define sequence/c (non-empty-listof key-chord?))
;; What the keys that were typed so far and one more come to.
(struct run-it (invocation) #:transparent)
(struct wait-for-more (keys) #:transparent)
(provide
 (contract-out
  [struct run-it ([invocation invocation-template?])]
  [struct wait-for-more ([keys sequence/c])]
  [bindings (-> scope-chain? (hash/c sequence/c invocation-template? #:immutable #t))]
  [bound-chords (-> scope-chain? (hash/c symbol? (listof key-chord?) #:immutable #t))]
  [chord->shortcut (-> key-chord? list?)]
  [follow-keys! (->* (any/c (-> workspace? (or/c #f view-id?))) (#:also (hash/c list? procedure? #:immutable #t)) any/c)]
  [pending-hint (-> any/c)]))

(define-registry-kind key-sequence #:key sequence/c #:value invocation-template? #:doc "What keys in a row do, in a scope.")
(define-registry-kind key-preset
  #:key symbol? #:value (listof (cons/c (non-empty-listof string?) invocation-template?))
  #:doc "A named set of key bindings.")

(register! 'setting 'keys.preset (make-setting-spec 'keys.preset symbol? 'rackmac #:doc "Which set of key bindings is used."))

(define (one key command) (cons (list key) (invocation-template command '())))
(register! 'key-preset 'rackmac
           (list (one "Mod+Z" 'undo) (one "Mod+Shift+Z" 'redo) (one "Mod+Alt+U" 'show-markdown-source)))

;; ---- which keys are bound here ----------------------------------------------------------------------

;; keys -> what they run: the preset's lines, and over them the entries that apply, a narrower scope last so that it wins.
(define (bindings chain)
  (define preset (resolve 'key-preset (setting-ref 'keys.preset chain) chain))
  (define from-preset
    (for/fold ([table (hash)]) ([line (in-list (if preset (entry-value preset) '()))])
      (hash-set table (map key-chord (car line)) (cdr line))))
  (define entries
    (append (for/list ([e (in-list (resolve-every 'key-binding chain))]) (cons (list (entry-key e)) (entry-value e)))
            (for/list ([e (in-list (resolve-every 'key-sequence chain))]) (cons (entry-key e) (entry-value e)))))
  (for/fold ([table from-preset]) ([line (in-list (reverse (remove-duplicates entries #:key car)))])
    (hash-set table (car line) (cdr line))))

;; command -> the single chords bound to it here, without arguments: what a menu can show.
(define (bound-chords chain)
  (for/fold ([chords (hasheq)]) ([(keys bound) (in-hash (bindings chain))]
                                 #:when (and (null? (cdr keys)) (null? (invocation-template-arguments bound))))
    (hash-update chords (invocation-template-command bound)
                 (lambda (so-far) (sort (cons (car keys) so-far) string<? #:key key-chord->string))
                 '())))

;; ---- the step ---------------------------------------------------------------------------------------

(define (starts-with? keys start)
  (and (> (length keys) (length start)) (equal? (take keys (length start)) start)))

;; -> run-it, wait-for-more, or #f when nothing begins that way. Keys that are bound and also begin longer ones run.
(define (default-step table so-far chord)
  (define keys (append so-far (list chord)))
  (cond
    [(hash-ref table keys #f) => run-it]
    [(for/or ([bound (in-hash-keys table)]) (starts-with? bound keys)) (wait-for-more keys)]
    [else #f]))

(define step/c
  (-> (hash/c sequence/c invocation-template?) (listof key-chord?) key-chord? (or/c run-it? wait-for-more? #f)))
(register! 'service-slot 'keys (make-service-slot 'keys step/c default-step #:deadline 5 #:doc "Says what a key does.")
           #:doc "Says what a key does.")
(register! 'setting 'services.keys
           (make-setting-spec 'services.keys symbol? 'default #:doc "Which provider the service keys uses."))

;; ---- the keys of a pane -----------------------------------------------------------------------------

;; The keys of a row typed so far, and how the status line shows them: as this system writes keys, like the menus.
(define pending (signal '()))

(define (pending-hint)
  (define keys (signal-ref pending))
  (and (pair? keys) (string-append (string-join (map (lambda (k) (shortcut->string (chord->shortcut k))) keys) " ") " \u2026")))

;; A chord as Rally writes it. Shift with a digit or sign is written as that: Rally hears it whatever the keyboard's
;; layout makes Shift type there.
(define (chord->shortcut chord)
  (define name (key-chord-key chord))
  (define key
    (case name
      [("Space") #\space]
      [("Plus") #\+]
      [("PageUp") 'page-up]
      [("PageDown") 'page-down]
      [else (if (= (string-length name) 1)
                (char-downcase (string-ref name 0))
                (string->symbol (string-downcase name)))]))
  (append (for/list ([m (in-list (key-chord-modifiers chord))])
            (case m [("Mod") 'meta] [("Ctrl") 'control] [("Alt") 'alt] [("Shift") 'shift]))
          (list key)))

;; Every key that would type or move: while a row of keys waits for its next one, the wrong one ends the row and does
;; nothing else.
(define plain-keys
  (append (for*/list ([c (in-string "abcdefghijklmnopqrstuvwxyz0123456789 -=[]\\;',./`")]
                      [shortcut (in-list (list (list c) (list 'shift c)))])
            shortcut)
          (for/list ([name (in-list '(enter escape tab backspace delete left right up down home end page-up page-down))])
            (list name))))

(define (context-of w view-in) (make-context w #:view (view-in w) #:source 'key))

(define (press! view-in chord)
  (define w (signal-peek workspace-signal))
  (define chain (context-scope (context-of w view-in)))
  (define outcome ((service-ref 'keys chain) (bindings chain) (signal-peek pending) chord))
  (signal-set! pending (if (wait-for-more? outcome) (wait-for-more-keys outcome) '()))
  (when (run-it? outcome)
    (define invocation (run-it-invocation outcome))
    (apply run! (view-in w) (invocation-template-command invocation) #:source 'key #:subject (signal-peek subject-signal)
           (invocation-template-arguments invocation))))

;; The chords that can come next: as data, so that a pane's keys are set only when they change.
(define (next-chords view-in)
  (define so-far (signal-ref pending))
  (define depth (length so-far))
  (define table (bindings (context-scope (context-of (signal-ref workspace-signal) view-in))))
  (cons so-far
        (sort (remove-duplicates
               (for/list ([keys (in-hash-keys table)] #:when (and (> (length keys) depth) (equal? (take keys depth) so-far)))
                 (list-ref keys depth)))
              string<? #:key key-chord->string)))

(define (key-table view-in so-far+next also)
  (define-values (so-far next) (values (car so-far+next) (cdr so-far+next)))
  (define cancels
    (if (null? so-far)
        also
        (for/hash ([shortcut (in-list plain-keys)]) (values shortcut (lambda () (signal-set! pending '()))))))
  (for/fold ([table cancels]) ([chord (in-list next)])
    (hash-set table (chord->shortcut chord) (lambda () (press! view-in chord)))))

;; Gives a pane the keys bound where it is, and keeps them up to date. A key the pane binds is heard before what the pane
;; does with it by itself; a single key that a menu shows is heard by the menu first. view-in: the view the keys act in, of a
;; workspace: a document's own, or for a panel the front one. Closed, a view is out of the workspace before its pane is out of the
;; window, and then it is #f. also: shortcut -> thunk, the pane's own keys, where nothing is bound to them.
(define (follow-keys! pane view-in #:also [also (hash)])
  (define changes (registry-signal))
  (define next
    (computed (lambda ()
                (signal-ref changes)
                (next-chords view-in))
              #:equal? equal?))
  (define (show! now) (set-property! pane 'keys (key-table view-in now also)))
  (show! (signal-peek next))
  (while-attached! pane (lambda () (signal-observe! next show!))))
