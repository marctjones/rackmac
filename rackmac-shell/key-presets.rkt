#lang racket/base
;; The sets of keys that a person can choose between, by the setting keys.preset: the system's usual ones, and those of Emacs (the owner's choice, 2026-12-30).
;;
;; A `key-preset` is a name with lines, each some keys in a row and what they run:
;;
;;   (register! 'key-preset 'mine (list (cons '("Mod+K" "U") (invocation-template 'undo '()))))
;;
;; Where Rally has a key profile of the same name, as for emacs, that profile says what the keys do in every text, field and menu, and the preset's lines are added
;; to it. The keys that commands came with stay beside those, but for the ones that the profile has another use for (keys.rkt).
(require racket/contract/base
         (only-in "../rally/rally/main.rkt" action action-keys-now computed current-key-profile find-key-profile key-profile set-key-profile! signal-ref system-key-profile)
         "../rackmac-kernel/main.rkt" "entries.rkt" "own-keys.rkt" "registry-changes.rkt" "settings.rkt")
(provide
 (contract-out
  [chord->shortcut (-> key-chord? list?)]
  [keys->shortcut (-> (non-empty-listof key-chord?) list?)]           ; keys in a row
  [preset-lines (-> symbol? (listof (cons/c (non-empty-listof key-chord?) invocation-template?)))]
  [with-profile? (-> symbol? boolean?)]                               ; whether the preset goes with a key profile of Rally's
  ;; Whether the key profile in use does something else with this key. Inside a computed signal it follows the profile.
  [used-by-profile? (-> key-chord? boolean?)]))

(define-registry-kind key-preset
  #:key symbol? #:value (listof (cons/c (non-empty-listof string?) invocation-template?))
  #:access (lambda (r e) (access-to-run r (map (lambda (line) (invocation-template-command (cdr line))) (entry-value e)) (entry-owner e)))
  #:doc "A named set of key bindings.")

(define (line command . keys) (cons keys (invocation-template command '())))
;; A Mac's own menu bar holds the first single key of each command and takes it even as a later key of a row, so Ctrl+X Ctrl+S would be Find's Ctrl+S
;; (marctjones/rally#732, #1084). There the commands whose keys end such rows have their Command key before those.
(define (mac-first . keys) (if (eq? (system-type 'os) 'macosx) keys '()))
(void
 (register! 'setting 'keys.preset (make-setting-spec 'keys.preset symbol? 'rackmac #:doc "Which set of key bindings is used." #:scopes '(everywhere)))
 (register! 'settings-item 'keys.preset
            (settings-item "Shortcuts" "The usual ones of this system, or those of Emacs, such as Ctrl+X Ctrl+S for Save. Menus show the ones in use." "Window" 16
                           '(choice (rackmac . "The system's") (emacs . "Emacs"))))
 (register! 'key-preset 'rackmac
            (list (line 'undo "Mod+Z") (line 'redo "Mod+Shift+Z") (line 'save "Mod+S") (line 'show-markdown-source "Mod+Alt+U")))
 ;; Rally's profile has what moves, selects, cuts, pastes and undoes in a text, and Open, Save As, Close and Quit, which are no commands here.
 ;; Of keys for one command the first is the one that is shown.
 (register! 'key-preset 'emacs
            (append (mac-first (line 'find-in-text "Mod+F"))
                    (list (line 'save "Ctrl+X" "Ctrl+S")
                          (line 'find-command "Alt+X")
                          (line 'find-in-text "Ctrl+S") (line 'find-in-text "Alt+%") (line 'find-previous "Ctrl+R")
                          (line 'paste-earlier "Alt+Y")
                          (line 'quick-open "Ctrl+X" "B") (line 'next-tab "Ctrl+X" "Right") (line 'previous-tab "Ctrl+X" "Left")
                          (line 'next-pane "Ctrl+X" "O") (line 'show-library "Ctrl+X" "D")
                          (line 'go-to-line "Alt+G" "G") (line 'go-to-line "Alt+G" "Alt+G")
                          (line 'show-definition "Alt+.") (line 'go-back "Alt+,")
                          (line 'what-does-this-do "Ctrl+H" "K") (line 'what-does-this-do "Ctrl+H" "F")
                          (line 'run-this-definition "Ctrl+Alt+X")
                          (line 'start-recording "Ctrl+X" "(") (line 'stop-recording "Ctrl+X" ")") (line 'play-recording "Ctrl+X" "E")
                          (line 'next-misspelled "Alt+$")
                          (line 'bigger-text "Ctrl+X" "Ctrl+=") (line 'smaller-text "Ctrl+X" "Ctrl+-") (line 'usual-text-size "Ctrl+X" "Ctrl+0")
                          (line 'capture "Ctrl+C" "C") (line 'insert-link "Ctrl+C" "Ctrl+L")
                          (line 'bold "Alt+O" "B") (line 'italic "Alt+O" "I")
                          (line 'wordprocessor-bold "Alt+O" "B") (line 'wordprocessor-italic "Alt+O" "I") (line 'wordprocessor-underline "Alt+O" "U")
                          (line 'slide-bold "Alt+O" "B") (line 'slide-italic "Alt+O" "I") (line 'slide-underline "Alt+O" "U")))))

(define (preset-lines name)
  (define preset (registry-lookup 'key-preset name))
  (for/list ([l (in-list (if preset (entry-value preset) '()))]) (cons (map key-chord (car l)) (cdr l))))

;; ---- keys as Rally writes them ------------------------------------------------------------------------

;; Shift with a digit or sign is written as that: Rally hears it whatever the keyboard's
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
(define (keys->shortcut keys)
  (define all (map chord->shortcut keys))
  (if (null? (cdr all)) (car all) (cons 'sequence all)))

;; ---- Rally's profile ----------------------------------------------------------------------------------

(define (base-of name)
  (define base (find-key-profile name))
  (and base (not (eq? base system-key-profile)) base))
(define (with-profile? name) (and (base-of name) #t))

;; What the profile has a menu show and hear for a command, by its name: the preset's lines, or the keys that the person gave it, or none.
(define preset-now (setting-signal 'keys.preset))
(define own-now (setting-signal 'keys.own))
(define commands
  (computed (lambda ()
              (signal-ref (registry-signal))
              (signal-ref own-now)
              (define from-preset
                (for/fold ([all (hasheq 'find-in-panel (append (mac-first '(meta #\f)) '((control #\s))) 'cut (append (mac-first '(meta #\x)) '((control #\w))))])
                          ([l (in-list (preset-lines (signal-ref preset-now)))])
                  (hash-update all (invocation-template-command (cdr l)) (lambda (so-far) (append so-far (list (keys->shortcut (car l))))) '())))
              (for/fold ([all from-preset]) ([l (in-list (own-keys-now))]) (hash-set all (car l) (map chord->shortcut (cdr l)))))
            #:equal? equal?))
(set-key-profile!
 (computed (lambda ()
             (define base (base-of (signal-ref preset-now)))
             (if base (key-profile (signal-ref preset-now) "Rackmac" #:from base #:commands (signal-ref commands)) system-key-profile))))

(define (used-by-profile? chord)
  (and (not (eq? (current-key-profile) system-key-profile))
       (null? (action-keys-now (action 'any "Any" #:keys (list (chord->shortcut chord)) #:run void)))))
