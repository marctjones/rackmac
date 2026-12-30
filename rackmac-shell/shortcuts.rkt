#lang racket/base
;; The panel Keyboard Shortcuts: every command that a person can run, with its keys and where it can be used; and the window in which a command gets other
;; keys, by pressing them (rackmac #965, #461). What is chosen is kept by own-keys.rkt.
(require racket/contract/base racket/list racket/string
         (only-in "../rally/rally/main.rkt" action? action-keys-now action-title button call-soon column computed edit-menu open-window row shortcut->string signal signal-map
                  signal-peek signal-ref signal-set! text window-close! window-closed? window-to-front! window?)
         (only-in "../rally/rally/element.rkt" element-root-of menu-label-text root-add-key-hook! root-remove-key-hook!)
         "../rackmac-kernel/main.rkt" "asker.rkt" "entries.rkt" "key-presets.rkt" "keys.rkt" "look.rkt" "own-keys.rkt" "palette.rkt" "panel.rkt" "settings.rkt" "stop.rkt" "window.rkt" "workspace.rkt" (only-in "../rackmac-elements/owners.rkt" while-attached!))
(provide change-shortcut usual-shortcuts
         (contract-out
          [shortcut-rows (-> (listof named-command?))]
          [keys-asking-window (-> (or/c #f window?))]))      ; the window that waits for the keys, while it is open

;; ---- which keys a command has ------------------------------------------------------------------------

(define (command-entries) (remove-duplicates (registry-entries 'command) #:key entry-key))     ; the newest of a name is first
(define (entry-of name) (registry-lookup 'command name))
(define (title-of name) (let ([e (entry-of name)]) (if e (menu-label-text (command-title (entry-value e))) (symbol->string name))))
(define written keys-shown)

;; Whether the first is wherever the second is, and whether there can be a document in which both of them are.
(define (within? s in)
  (or (eq? (scope-level in) 'everywhere) (equal? s in)
      (and (eq? (scope-level s) 'kind) (eq? (scope-level in) 'kind) (kind-is-a? (scope-value s) (scope-value in) (current-registry)))))
(define (covers? a b) (for/and ([s (in-list (scopes-of b))]) (for/or ([in (in-list (scopes-of a))]) (within? s in))))
(define (meet? a b)
  (for*/or ([x (in-list (scopes-of a))] [y (in-list (scopes-of b))])
    (or (within? x y) (within? y x) (not (and (eq? (scope-level x) 'kind) (eq? (scope-level y) 'kind))))))

;; The keys that the command came with, each a list of chords in a row.
(define (usual-keys name)
  (define (its? runs) (and (eq? (invocation-template-command runs) name) (null? (invocation-template-arguments runs))))
  (define preset (setting-now 'keys.preset))
  (define (lines-of preset) (for/list ([l (in-list (preset-lines preset))] #:when (its? (cdr l))) (car l)))
  (define single (for/list ([e (in-list (registry-entries 'key-binding))] #:when (its? (entry-value e))) (list (entry-key e))))
  (define in-a-row (for/list ([e (in-list (registry-entries 'key-sequence))] #:when (its? (entry-value e))) (entry-key e)))
  (remove-duplicates
   (if (with-profile? preset)      ; as in keys.rkt
       (append (lines-of preset) (filter-not (lambda (keys) (used-by-profile? (first keys))) (append single (lines-of 'rackmac))) in-a-row)
       (append single in-a-row (lines-of preset)))))
;; Those that it has now, wherever it can be used. own: what own-keys-now gives.
(define (keys-of e own)
  (define name (entry-key e))
  (define line (assq name own))
  (define (taken? keys)
    (for/or ([l (in-list own)] #:when (member (first keys) (cdr l))) (and (entry-of (car l)) (covers? (car l) name))))
  (if line (map list (cdr line)) (filter-not (lambda (keys) (and (null? (rest keys)) (taken? keys))) (usual-keys name))))

;; The other commands that have one of these chords where this one can be used too: (cons name chord).
(define (holders name chords)
  (define own (own-keys-now))
  (for*/list ([other (in-list (command-entries))] #:unless (eq? (entry-key other) name)
              [keys (in-list (keys-of other own))] #:when (and (null? (rest keys)) (member (first keys) chords) (meet? name (entry-key other))))
    (cons (entry-key other) (first keys))))

;; ---- what cannot be changed ---------------------------------------------------------------------------

;; (cons title shortcut), as Rally writes one: the documents' actions, what every program has, and what the system keeps for itself.
(define (fixed)
  (append (for*/list ([a (in-list (append (all-actions) (edit-menu #:commands '(cut copy paste select-all))))] #:when (action? a) [k (in-list (action-keys-now a))])
            (cons (menu-label-text (action-title a)) k))
          '(("Settings\u2026" meta #\,) ("Stop the Running Command" meta #\.))
          (if (eq? (system-type) 'macosx) '(("Quit Rackmac" meta #\q) ("Hide Rackmac" meta #\h) ("Minimize" meta #\m)) '(("Close the Window" alt f4)))))
(define (fixed-title chords)
  (define names (map (lambda (c) (shortcut->string (chord->shortcut c))) chords))
  (for/first ([f (in-list (fixed))] #:when (member (shortcut->string (cdr f)) names)) (car f)))

;; Keys in a row, as Rally writes them, that begin with this one, or #f: it could never be pressed alone.
(define (begins-a-row c)
  (define name (shortcut->string (chord->shortcut c)))
  (define rows
    (append (filter (lambda (s) (eq? (first s) 'sequence)) (map cdr (fixed)))
            (for*/list ([e (in-list (command-entries))] [keys (in-list (usual-keys (entry-key e)))] #:when (pair? (rest keys))) (keys->shortcut keys))))
  (findf (lambda (s) (string=? name (shortcut->string (second s)))) rows))

;; What the system usually hears before Rackmac does (rackmac #968). It is said and not refused: keys that were heard here may have been changed there.
(define-values (system-name kept-by-system)
  (case (system-type)
    [(macosx)
     (values "macOS"
             '(("Spotlight" "Mod+Space" "Mod+Alt+Space") ("the next window of an app" "Mod+`" "Mod+Shift+`")
               ("pictures of the screen" "Mod+Shift+3" "Mod+Shift+4" "Mod+Shift+5") ("the emoji and symbols" "Mod+Ctrl+Space") ("locking the screen" "Mod+Ctrl+Q")
               ("logging out" "Mod+Shift+Q") ("hiding the Dock" "Mod+Alt+D") ("hiding the other apps" "Mod+Alt+H")
               ("full screen" "Mod+Ctrl+F") ("the next keyboard" "Ctrl+Space" "Ctrl+Alt+Space") ("VoiceOver" "Mod+F5")))]
    [(windows)
     (values "Windows"
             '(("the window's menu" "Alt+Space") ("the menu bar" "F10")))]
    [else
     (values "the desktop"
             '(("the window's menu" "Alt+Space") ("running a program" "Alt+F2") ("the menu bar" "F10") ("a terminal" "Mod+Alt+T")
               ("locking the screen" "Mod+Alt+L")))]))
(define system-keys (for*/hash ([line (in-list kept-by-system)] [name (in-list (rest line))]) (values (key-chord name) (first line))))

(define moving '("Left" "Right" "Up" "Down" "Home" "End" "PageUp" "PageDown" "Backspace" "Delete" "Tab" "Escape"))
(define (types? chord)
  (not (or (member "Mod" (key-chord-modifiers chord)) (member "Ctrl" (key-chord-modifiers chord)) (regexp-match? #px"^F\\d" (key-chord-key chord)))))

;; What pressing these would do for the command: the chord, or #f when it cannot have it, and what the person is told.
(struct offer (chord words taken-from) #:transparent)
(define (offer-for name chords)
  (define chord (first chords))
  (define shown (written (list chord)))
  (define fixed-one (fixed-title chords))
  (define usual (append* (filter (lambda (keys) (null? (rest keys))) (usual-keys name))))
  (cond
    [(findf (lambda (c) (member c usual)) chords)
     => (lambda (c) (offer-or-taken name (list c) c))]
    [(types? chord) (offer #f (format "~a types or moves. Hold ~a with it, or use one of F1 to F12." shown (if (eq? (system-type) 'macosx) "\u2318 or \u2303" "Ctrl")) '())]
    [fixed-one (offer #f (format "~a is for \u201C~a\u201D, which cannot be changed." shown fixed-one) '())]
    [(for/or ([c (in-list chords)]) (begins-a-row c))
     => (lambda (row) (offer #f (format "~a begins other keys, such as ~a." shown (shortcut->string row)) '()))]
    [(member (key-chord-key chord) moving) (offer #f (format "~a moves through text or between tabs." shown) '())]
    [else
     (define o (offer-or-taken name chords chord))
     (define what (for/or ([c (in-list chords)]) (hash-ref system-keys c #f)))
     (if what (struct-copy offer o [words (format "~a usually belongs to ~a, for ~a. ~a" shown system-name what (offer-words o))]) o)]))
(define (offer-or-taken name chords chord)
  (define had (holders name chords))
  (if (null? had)
      (offer chord "Nothing else has these keys." '())
      (offer (cdr (first had))
             (format "~a now does ~a." (written (list (cdr (first had))))
                     (string-join (remove-duplicates
                                   (for/list ([h (in-list had)])
                                     (format "\u201C~a\u201D, which will not have it any more~a" (title-of (car h))
                                             (if (covers? name (car h)) "" (format " in: ~a" (where-words (scopes-of name)))))))
                                  " and "))
             ;; one that is in more documents keeps it in the others: there keys.rkt gives it to the one for fewer
             (filter (lambda (h) (covers? name (car h))) had))))

;; ---- the window ---------------------------------------------------------------------------------------

(define asking #f)
(define (keys-asking-window) (and asking (not (window-closed? asking)) asking))

(define (ask-keys! name)
  (when (keys-asking-window) (window-close! asking))
  (define now (signal #f))        ; an offer, once keys were pressed
  (define its (keys-of (entry-of name) (own-keys-now)))
  (define (close!) (window-close! window))
  (define (use!)
    (define o (signal-peek now))
    (when (and o (offer-chord o) (entry-of name))
      (for ([h (in-list (offer-taken-from o))]) (take-key! (car h) (cdr h)))
      (if (equal? (usual-keys name) (list (list (offer-chord o)))) (usual-keys! name) (give-keys! name (list (offer-chord o)))))
    (close!))
  ;; Heard before the window's buttons, so what has no modifier is theirs: Tab, Space and Enter work them. Stop's keys go on to stop.rkt, Escape too.
  (define (hear type key mods)
    (define chords (if (eq? type 'key-down) (pressed->chords key mods) '()))
    (cond [(or (null? chords) (ormap stop-chord? chords)) #f]
          [(and (eq? key 'escape) (null? mods)) (call-soon (lambda () (when (eq? window (keys-asking-window)) (close!)))) #f]
          [(and (types? (first chords)) (not (and (char? key) (not (char-whitespace? key))))) #f]
          [else (signal-set! now (offer-for name chords)) #t]))
  (define page
    (column #:grow 1 #:padding 20 #:gap 12 #:align 'stretch
            (text (format "Press the new keys for \u201C~a\u201D" (title-of name)) #:style-class 'heading #:wrap? #t)
            (text (signal-map (lambda (o) (cond [(and o (offer-chord o)) (written (list (offer-chord o)))]
                                                [(null? its) "It has none now."]
                                                [else (format "Now: ~a" (string-join (map written its) ", "))]))
                              now))
            (text (signal-map (lambda (o) (if o (offer-words o) (format "When nothing happens here as you press them, ~a or another app keeps those keys." system-name))) now) #:wrap? #t #:foreground 'text-2)
            (column #:grow 1)
            (row #:gap 8
                 (button "Usual Keys" #:enabled? (and (assq name (own-keys-now)) #t) #:action (lambda () (usual-keys! name) (close!)))
                 (button "No Keys" #:enabled? (pair? its) #:action (lambda () (give-keys! name '()) (close!)))
                 (column #:grow 1)
                 (button "Cancel" #:action close!)
                 (button "Use These Keys" #:enabled? (signal-map (lambda (o) (and o (offer-chord o) #t)) now) #:action use!))))
  (while-attached! page (lambda ()
                          (define root (element-root-of page))
                          (root-add-key-hook! root hear)
                          (lambda () (root-remove-key-hook! root hear))))
  (define window
    (open-window (hear-stop! page) #:title "Keyboard Shortcut" #:width 480 #:height 240 #:min-width 420 #:min-height 220 #:menu-bar? #f
                 #:follow-appearance window-theme #:owner (open-shell!)))
  (set! asking window)
  (window-to-front! window))

;; ---- the panel ----------------------------------------------------------------------------------------

;; Whether a person can have it run at all: the rest of what it needs can be asked for. One that types is for the program.
(define (for-a-person? c)
  (for/and ([a (in-list (command-arguments c))])
    (or (argument-optional? a) (argument-from-subject? a) (eq? (presentation-type-name (argument-type a)) 'document-handle) (can-ask-for? a))))
(define (shortcut-rows)
  (define own (own-keys-now))
  (define commands
    (for/list ([e (in-list (command-entries))] #:when (for-a-person? (entry-value e)))
      (named-command (entry-key e) (title-of (entry-key e)) (string-join (map written (keys-of e own)) ", ") (where-words (scopes-of (entry-key e))))))
  (define actions (for/list ([f (in-list (remove-duplicates (fixed)))]) (named-command #f (car f) (shortcut->string (cdr f)) "Cannot be changed")))
  (sort (append commands actions) string-ci<? #:key named-command-title))

(void
 (register! 'panel 'shortcuts
            (panel "Keyboard Shortcuts" 'bottom (lambda (_ctx) (shortcut-rows)) #:type (lambda (c) (and (named-command-name c) 'command-by-name))
                   #:columns '(("Command" #f) ("Keys" 140) ("Where" 160)) #:empty "No command")))

(define-command (change-shortcut [command command-by-name-type #:from-subject #:prompt "Which command"])
  #:title "Change Shortcut\u2026" #:help "Gives a command other keys, or none." #:repeatable? #f
  (let ([name (named-command-name command)]) (call-soon (lambda () (when (entry-of name) (ask-keys! name))))))
(define-command (usual-shortcuts)
  #:title "Usual Keyboard Shortcuts" #:help "Takes back every change you made to the keys of commands." #:repeatable? #f
  #:applies (lambda (_ctx) (pair? (own-keys-now)))
  (call-soon (lambda () (usual-keys!))))

(define (show-panel!)
  (void (open-shell!))
  (define w (signal-peek workspace-signal))
  (unless (panel-in-front? (shown-layout w) 'shortcuts) (void (run-from-window! (active-view w) 'show-panel 'shortcuts))))
(void
 (register! 'settings-item 'keys.show
            (settings-item "Keyboard Shortcuts" "Shows every command with its keys. A double-click on one gives it others." "Window" 17
                           (list 'button "Show" (lambda (_window) (show-panel!)))))
 (register! 'settings-item 'keys.own
            (settings-item "Usual shortcuts" "Takes back every change you made to the keys of commands." "Window" 18
                           (list 'button "Usual Keys" (lambda (_window) (usual-keys!))))))
