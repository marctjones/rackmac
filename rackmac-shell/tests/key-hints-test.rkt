#lang racket/base
;; A command that is run without its shortcut has it said once (rackmac #968).
(require "isolated.rkt" "support.rkt" rackunit racket/list
         (only-in "../../rally/rally/main.rkt" shortcut->string)
         (only-in "../../rally/rally/test.rkt" press!)
         "../../rackmac-kernel/main.rkt" "../files.rkt" "../key-hints.rkt" "../keys.rkt" "../own-keys.rkt" "../settings.rkt" "../window.rkt" "../workspace.rkt")

(start-shell!)
(define shell (open-shell!))
(define mod (if (eq? (system-type) 'macosx) 'meta 'control))
(define (shown s) (shortcut->string (chord->shortcut (key-chord s))))
(define-command (count-one) #:title "Count &One\u2026" #:help "Counts." (void))
(define-command (tell-one) #:title "Tell One" #:help "Says something." (arrange! (message-change (make-message "It is told." #:level 'info))))
(define-command (keyless) #:title "Keyless" #:help "Has no key." (void))
(void (register! 'key-binding (key-chord "Mod+Alt+7") (invocation-template 'count-one '()))
      (register! 'key-binding (key-chord "Mod+Alt+8") (invocation-template 'tell-one '())))
(define note (open-file! (put! "a.md" "words")))
(turns 60)

(define (hints) (filter (lambda (m) (regexp-match? #rx"^The shortcut for" m)) (messages)))
(define (hint title keys) (format "The shortcut for \u201C~a\u201D is ~a." title (shown keys)))
;; Runs it so, and what is said of shortcuts then that was not said before.
(define (new-hints source name)
  (define before (length (hints)))
  (run-from-window! note name #:source source)
  (turns 30)
  (drop (hints) before))

(test-case "from Find a Command and the toolbar the shortcut is said, once for each command"
  (check-equal? (new-hints 'palette 'count-one) (list (hint "Count One" "Mod+Alt+7")))
  (check-equal? (new-hints 'palette 'count-one) '())
  (check-equal? (new-hints 'toolbar 'count-one) '())
  (forget-hints!)
  (check-equal? (new-hints 'toolbar 'count-one) (list (hint "Count One" "Mod+Alt+7"))))

(test-case "from a menu, which shows the keys, or by the keys themselves, nothing is said"
  (forget-hints!)
  (check-equal? (new-hints 'menu 'count-one) '())
  (define before (length (hints)))
  (press! shell (list mod 'alt #\7))
  (press! shell (list mod #\b))      ; has a button in the toolbar too
  (turns 30)
  (check-equal? (text-in note) "**words**" "Bold was run")
  (check-equal? (length (hints)) before))

(test-case "what the command says stays, and one without keys has nothing to say"
  (forget-hints!)
  (check-equal? (new-hints 'palette 'tell-one) '())
  (check-equal? (last (messages)) "It is told.")
  (check-equal? (new-hints 'palette 'keyless) '()))

(test-case "the keys are those that the person gave it"
  (forget-hints!)
  (give-keys! 'count-one (list (key-chord "Mod+Alt+9")))
  (turns)
  (check-equal? (new-hints 'palette 'count-one) (list (hint "Count One" "Mod+Alt+9")))
  (usual-keys! 'count-one))

(test-case "it can be turned off"
  (forget-hints!)
  (set-setting! 'keys.remind #f)
  (check-equal? (new-hints 'palette 'count-one) '())
  (reset-settings! '(keys.remind))
  (check-equal? (length (new-hints 'palette 'count-one)) 1))
