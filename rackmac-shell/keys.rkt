#lang racket/base
;; Keys (docs/SERVICES.md §7.3; rackmac #892, #942): which keys are bound where the person is, and hearing them in a pane.
;;
;; A single key is the kernel's `key-binding` entry. Keys in a row are a `key-sequence`, and a `key-preset` is a named set
;; of both, chosen by the setting keys.preset (key-presets.rkt):
;;
;;   (register! 'key-binding (key-chord "Mod+Shift+L") (invocation-template 'sort-lines '()))
;;   (register! 'key-sequence (list (key-chord "Mod+K") (key-chord "S")) (invocation-template 'sort-lines '()))
;;
;; An entry wins over the preset's line for the same keys, and what the person gave a command (own-keys.rkt) over both. What each key does is said by the service 'keys, a part
;; (rackmac-parts/keys), as data and before any key is pressed (entries.rkt). So a part can give keys other ways to work, such as
;; modes, over the same entries, and none of its code runs between a key and the command. Without that part the single keys still
;; work. The Stop keys (stop.rkt) are never bound here.
(require racket/contract/base racket/list
         (only-in "../rally/rally/main.rkt" computed set-property! shortcut->string signal signal-observe! signal-peek signal-ref signal-set!)
         (only-in "../rally/rally/element.rkt" menu-label-text shortcut-matches?)
         "../rackmac-kernel/main.rkt" "entries.rkt" "key-presets.rkt" "own-keys.rkt" "registry-changes.rkt" "stop.rkt" "workspace.rkt" (only-in "../rackmac-elements/owners.rkt" while-attached!))

(define sequence/c (non-empty-listof key-chord?))
(provide
 chord->shortcut
 (contract-out
  [bindings (-> scope-chain? (hash/c sequence/c invocation-template? #:immutable #t))]
  [bound-keys (-> scope-chain? (hash/c symbol? (listof sequence/c) #:immutable #t))]     ; the one to show first is first
  [bound-chords (-> scope-chain? (hash/c symbol? (listof key-chord?) #:immutable #t))]
  [keys-shown (-> sequence/c string?)]                   ; as a menu writes them
  ;; Each name of the keys that were pressed, as an event has them, such as Mod+Plus and Mod+Shift+=, the best to read first. Asked while the event is heard.
  [pressed->chords (-> any/c list? (listof key-chord?))]
  [follow-keys! (->* (any/c (-> workspace? (or/c #f view-id?))) (#:also (hash/c list? procedure? #:immutable #t)) any/c)]
  [pending-hint (-> any/c)]))

(define-registry-kind key-sequence
  #:key sequence/c #:value invocation-template?
  #:access (lambda (r e) (access-to-run r (list (invocation-template-command (entry-value e))) (entry-owner e)))
  #:taken 'leave-out
  #:doc "What keys in a row do, in a scope.")
;; ---- which keys are bound here ----------------------------------------------------------------------

;; keys -> what they run: the preset's lines, and over them the entries that apply, a narrower scope last so that it wins. Where the preset goes with a key
;; profile, such as Emacs's, its lines are over the single keys that commands came with, and of those the profile's own keys are left out.
(define (bindings chain)
  (define name (setting-ref 'keys.preset chain))
  (define (entered kind keys-of) (for/list ([e (in-list (resolve-every kind chain))]) (cons (keys-of e) (entry-value e))))
  (define (over table lines) (for/fold ([table table]) ([l (in-list lines)]) (hash-set table (car l) (cdr l))))
  (define (narrower-last lines) (reverse (remove-duplicates lines #:key car)))
  (define (lines-here name) (filter (lambda (l) (resolve 'command (invocation-template-command (cdr l)) chain)) (preset-lines name)))
  (define single (entered 'key-binding (lambda (e) (list (entry-key e)))))
  (define in-a-row (entered 'key-sequence entry-key))
  (define all
    (if (with-profile? name)
        (over (for/hash ([(keys runs) (in-hash (over (over (hash) (lines-here 'rackmac)) (narrower-last single)))] #:unless (used-by-profile? (car keys))) (values keys runs))
              (append (lines-here name) (narrower-last in-a-row)))
        (over (over (hash) (lines-here name)) (narrower-last (append single in-a-row)))))
  (for/hash ([(keys bound) (in-hash (with-own-keys all chain))] #:unless (ormap stop-chord? keys)) (values keys bound)))

;; Of two commands that the person gave one key, the one for fewer documents has it, as with entries.
(define (with-own-keys table chain)
  (define levels (scope-chain-levels chain))
  (define lines
    (for*/list ([line (in-list (own-keys chain))] [e (in-value (resolve 'command (car line) chain))] #:when e)
      (cons (or (index-of levels (entry-scope e)) (length levels)) line)))
  (define (its-own? runs) (and (null? (invocation-template-arguments runs)) (assq (invocation-template-command runs) (map cdr lines)) #t))
  (for*/fold ([table (for/hash ([(keys runs) (in-hash table)] #:unless (its-own? runs)) (values keys runs))])
             ([line (in-list (sort lines > #:key car))] [chord (in-list (cddr line))])
    (hash-set table (list chord) (invocation-template (cadr line) '()))))

;; command -> what is bound to it here, without arguments: each the chords in a row. Those of the preset's lines come first, as it has them, and the others by name.
(define (bound-keys chain)
  (define preset (setting-ref 'keys.preset chain))
  (define lines (if (with-profile? preset) (map car (preset-lines preset)) '()))
  (define (before? a b)
    (define (place keys) (or (index-of lines keys) (length lines)))
    (define (words keys) (format "~s" (map key-chord->string keys)))
    (if (= (place a) (place b)) (string<? (words a) (words b)) (< (place a) (place b))))
  (for/hasheq ([(name all) (in-hash (for/fold ([all (hasheq)]) ([(keys bound) (in-hash (bindings chain))] #:when (null? (invocation-template-arguments bound)))
                                      (hash-update all (invocation-template-command bound) (lambda (so-far) (cons keys so-far)) '())))])
    (values name (sort all before?))))
;; Only the single chords, which a menu's item is given. Keys in a row it has from the key profile (key-presets.rkt).
(define (bound-chords chain)
  (for*/hasheq ([(name all) (in-hash (bound-keys chain))] [single (in-value (filter (lambda (keys) (null? (cdr keys))) all))] #:when (pair? single))
    (values name (map car single))))
(define (keys-shown keys) (shortcut->string (keys->shortcut keys)))

;; Every key that can be written, with every set of modifiers: those that Rally would hear in what was pressed.
(define (pressed->chords key mods)
  (define names
    (append (for/list ([c (in-string "abcdefghijklmnopqrstuvwxyz0123456789-=[]\\;',./`*!@#$%^&()_{}|:\"<>?~")]) (string c))
            '("Plus" "Enter" "Tab" "Escape" "Space" "Backspace" "Delete" "Insert" "Left" "Right" "Up" "Down" "Home" "End" "PageUp" "PageDown")
            (for/list ([n (in-range 1 25)]) (format "F~a" n))))
  (define modifiers
    (for*/list ([main '("Mod+" "Ctrl+" "Mod+Ctrl+" "")] [alt '("" "Alt+")] [shift '("Shift+" "")]) (string-append main alt shift)))
  (for*/list ([m (in-list modifiers)] [n (in-list names)]
              [chord (in-value (key-chord (string-append m n)))]
              #:when (shortcut-matches? (chord->shortcut chord) key mods))
    chord))

;; ---- the service ------------------------------------------------------------------------------------

;; table: keys as strings -> what they run. rows: the same for the service, in an order that does not change by itself.
(struct bound (table rows) #:transparent)
(define (bound-here chain)
  (define-values (table rows)
    (for/fold ([table (hash)] [rows '()]) ([(keys runs) (in-hash (bindings chain))])
      (define names (map key-chord->string keys))
      (define command (resolve 'command (invocation-template-command runs) chain))
      (values (hash-set table names runs)
              (cons (key-row names (map (lambda (k) (shortcut->string (chord->shortcut k))) keys)
                             (if command (menu-label-text (command-title (entry-value command))) ""))
                    rows))))
  (bound table (sort rows string<? #:key (lambda (row) (format "~s" (key-row-keys row))))))

(define (key-name? v) (and (string? v) (with-handlers ([exn:fail? (lambda (_) #f)]) (key-chord v) #t)))
;; What each key does: a row that a step runs has to be one of those that are bound.
(define (keymap/c rows)
  (define bound (map key-row-keys rows))
  (hash/c (or/c 'other key-name?) (flat-named-contract 'step-that-runs-what-is-bound
                                                      (lambda (s) (and (key-step? s) (or (not (key-step-keys s)) (member (key-step-keys s) bound)) #t)))
          #:immutable #t #:flat? #t))

(define (single-keys _state rows)
  (for/hash ([row (in-list rows)] #:when (null? (rest (key-row-keys row))))
    (values (first (key-row-keys row)) (key-step #f (key-row-keys row) #f))))

(define slot-doc "Says what each key does.")
(register! 'service-slot 'keys
           (make-service-slot 'keys (->i ([state any/c] [rows (listof key-row?)]) [result (rows) (keymap/c rows)]) single-keys
                              #:deadline 100 #:doc slot-doc)
           #:doc slot-doc)
(register! 'setting 'services.keys
           (make-setting-spec 'services.keys symbol? 'default #:doc "Which provider the service keys uses."))

;; ---- the keys of a pane -----------------------------------------------------------------------------

;; Where the provider is, such as in the middle of a row of keys, with what the status line shows for that.
(struct standing (state hint) #:transparent)
(define at-rest (standing #f #f))
(define now-at (signal at-rest))
(define (pending-hint) (standing-hint (signal-ref now-at)))

;; Every key that would type or move: what 'other stands for.
(define plain-keys
  (append (for*/list ([c (in-string "abcdefghijklmnopqrstuvwxyz0123456789 -=[]\\;',./`")]
                      [shortcut (in-list (list (list c) (list 'shift c)))])
            shortcut)
          (for/list ([name (in-list '(enter escape tab backspace delete left right up down home end page-up page-down))])
            (list name))))

(define (press! view-in step table)
  (signal-set! now-at (standing (key-step-state step) (key-step-hint step)))
  (when (key-step-keys step)
    (define runs (hash-ref table (key-step-keys step)))
    (apply run-in-focus! (view-in (signal-peek workspace-signal)) (invocation-template-command runs) #:source 'key
           #:subject (signal-peek subject-signal) (invocation-template-arguments runs))))

;; What the pane hears: a keymap of the service's, what its rows run, and the keys in a row that Rally hears. Those are all of them while a key profile is in use:
;; its own rows, such as Ctrl+X H in a text, begin with the same keys, and only Rally knows all that go on from there.
(struct heard (keymap table rows) #:transparent)
(define (key-table view-in now also)
  (define keymap (heard-keymap now))
  (define (pressed step) (lambda () (press! view-in step (heard-table now))))
  (define other (hash-ref keymap 'other #f))
  (define plain (if other (for/hash ([shortcut (in-list plain-keys)]) (values shortcut (pressed other))) also))
  (define with-rows
    (for/fold ([table plain]) ([names (in-list (heard-rows now))])
      (hash-set table (keys->shortcut (map key-chord names)) (pressed (key-step #f names #f)))))
  (for/fold ([table with-rows]) ([(name step) (in-hash keymap)] #:unless (eq? name 'other))
    (hash-set table (chord->shortcut (key-chord name)) (pressed step))))

;; Gives a pane the keys bound where it is, and keeps them up to date. A key the pane binds is heard before what the pane
;; does with it by itself; a single key that a menu shows is heard by the menu first. view-in: the view the keys act in, of a
;; workspace: a document's own, or for a panel the front one. Closed, a view is out of the workspace before its pane is out of the
;; window, and then it is #f. also: shortcut -> thunk, the pane's own keys, where nothing is bound to them.
(define (follow-keys! pane view-in #:also [also (hash)])
  (define here (following (lambda (chain) (cons (provider-of 'keys chain) (bound-here chain))) view-in))
  (define next
    (computed (lambda ()
                (define b (cdr (signal-ref here)))
                (define state (standing-state (signal-ref now-at)))
                (define w (signal-peek workspace-signal))
                (define chain (chain-at w (view-in w)))
                (define-values (by-rally rows)
                  (if (with-profile? (setting-ref 'keys.preset chain)) (partition (lambda (row) (pair? (rest (key-row-keys row)))) (bound-rows b)) (values '() (bound-rows b))))
                (heard ((service-ref 'keys chain) state rows) (bound-table b) (map key-row-keys by-rally)))
              #:equal? equal?))
  (define (show! now) (set-property! pane 'keys (key-table view-in now also)))
  (show! (signal-peek next))
  (while-attached! pane (lambda () (signal-observe! next show!))))
