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
         (only-in "../rally/main.rkt" computed set-property! signal signal-observe! signal-peek signal-ref signal-set!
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
  [chord->shortcut (-> key-chord? list?)]
  [follow-keys! (-> any/c view-id? any/c)]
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
(register! 'service-slot 'keys (service-slot 'keys step/c default-step 5 '(everywhere) "Says what a key does.")
           #:doc "Says what a key does.")
(register! 'setting 'services.keys
           (make-setting-spec 'services.keys symbol? 'default #:doc "Which provider the service keys uses."))

;; ---- the keys of a pane -----------------------------------------------------------------------------

;; The keys of a row typed so far.
(define pending (signal '()))

(define (pending-hint)
  (define keys (signal-ref pending))
  (and (pair? keys) (string-append (string-join (map key-chord->string keys) " ") " \u2026")))

;; Rally knows a key that is not a letter by the character it types, and takes it without Shift (rally keys.rkt). So
;; Shift with such a key is written as the character that Shift types on a US keyboard. Another layout types other
;; characters there.
(define us-shifted
  (for/hasheqv ([plain (in-string "`1234567890-=[]\\;',./")]
                [shifted (in-string "~!@#$%^&*()_+{}|:\"<>?")])
    (values plain shifted)))

(define (chord->shortcut chord)
  (define name (key-chord-key chord))
  (define written
    (case name
      [("Space") #\space]
      [("Plus") #\+]
      [("PageUp") 'page-up]
      [("PageDown") 'page-down]
      [else (if (= (string-length name) 1)
                (char-downcase (string-ref name 0))
                (string->symbol (string-downcase name)))]))
  (define sign? (and (char? written) (not (char-alphabetic? written)) (not (char-whitespace? written))))
  (define shift? (and (member "Shift" (key-chord-modifiers chord)) #t))
  (define key (if (and sign? shift?) (hash-ref us-shifted written written) written))
  (append (for/list ([m (in-list (key-chord-modifiers chord))] #:unless (and sign? (equal? m "Shift")))
            (case m [("Mod") 'meta] [("Ctrl") 'control] [("Alt") 'alt] [("Shift") 'shift]))
          (list key)))

;; Every key that would type or move: while a row of keys waits for its next one, the wrong one ends the row and does
;; nothing else.
(define plain-keys
  (append (for*/list ([c (in-string "abcdefghijklmnopqrstuvwxyz0123456789 -=[]\\;',./`")]) (list c))
          (for/list ([c (in-string "abcdefghijklmnopqrstuvwxyz")]) (list 'shift c))
          (for/list ([name (in-list '(enter escape tab backspace delete left right up down home end page-up page-down))])
            (list name))))

(define (context-of view) (make-context (signal-peek workspace-signal) #:view view #:source 'key))

(define (press! view chord)
  (define chain (context-scope (context-of view)))
  (define outcome ((service-ref 'keys chain) (bindings chain) (signal-peek pending) chord))
  (signal-set! pending (if (wait-for-more? outcome) (wait-for-more-keys outcome) '()))
  (when (run-it? outcome)
    (define invocation (run-it-invocation outcome))
    (apply run! view (invocation-template-command invocation) #:source 'key (invocation-template-arguments invocation))))

;; The chords that can come next: as data, so that a pane's keys are set only when they change.
(define (next-chords view)
  (define so-far (signal-ref pending))
  (define depth (length so-far))
  (define w (signal-ref workspace-signal))
  ;; closed, a view is out of the workspace before its pane is out of the window
  (define table
    (if (view-of w view) (bindings (context-scope (make-context w #:view view #:source 'key))) (hash)))
  (cons so-far
        (sort (remove-duplicates
               (for/list ([keys (in-hash-keys table)] #:when (and (> (length keys) depth) (equal? (take keys depth) so-far)))
                 (list-ref keys depth)))
              string<? #:key key-chord->string)))

(define (key-table view so-far+next)
  (define-values (so-far next) (values (car so-far+next) (cdr so-far+next)))
  (define cancels
    (if (null? so-far)
        (hash)
        (for/hash ([shortcut (in-list plain-keys)]) (values shortcut (lambda () (signal-set! pending '()))))))
  (for/fold ([table cancels]) ([chord (in-list next)])
    (hash-set table (chord->shortcut chord) (lambda () (press! view chord)))))

;; Gives a pane the keys bound where it is, and keeps them up to date. A key the pane binds is heard before what the pane
;; does with it by itself; a single key that a menu shows is heard by the menu first.
(define (follow-keys! pane view)
  (define changes (registry-signal))
  (define next
    (computed (lambda ()
                (signal-ref changes)
                (next-chords view))
              #:equal? equal?))
  (define (show! now) (set-property! pane 'keys (key-table view now)))
  (show! (signal-peek next))
  (while-attached! pane (lambda () (signal-observe! next show!))))
