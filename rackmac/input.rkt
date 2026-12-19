#lang racket/base
;; Turns GUI key events into normalized keys and dispatches them through the
;; buffer's keymap layers. Uses only `send` on the event object (no GUI import),
;; so it can be exercised with synthetic key events in tests.
(require racket/class racket/list
         "keymap.rkt" "command.rkt" "hook.rkt" "platform.rkt" "event-key.rkt"
         (only-in "buffer.rkt" call-with-region-key))
(provide event->key dispatch-key-event request-describe-key! pending-keys)

;; `event->key` (a GUI key event as a normalized key) lives in event-key.rkt, below the text engine,
;; and is re-exported here.

;; Keys typed so far in an unfinished chord, most recent first.
(define pending '())
(define (pending-keys) (reverse pending))
(define (set-pending! ks)
  (set! pending ks)
  (run-hook 'echo (if (null? ks) "" (string-append (key-sequence->string (reverse ks)) " …"))))

(define describe-pending? #f)
(define (request-describe-key!)
  (set! describe-pending? #t)
  (run-hook 'echo "Describe key: press a key…"))

(define (without-shift k)
  (key (key-base k) (remq 'shift (key-mods k))))

;; Unbound modified keys must not fall through to the view as typing on Windows, and Cmd combos
;; must not insert stray characters on macOS. Mac Control combos
;; are left alone on purpose: Ctrl+A/E/K/F/B/N/P are native macOS text navigation.
(define (swallow-unbound? k)
  (define mods (key-mods k))
  (cond [(mac?) (and (memq 'cmd mods) #t)]
        [else (and (or (memq 'ctrl mods) (memq 'alt mods))
                   (not (and (memq 'ctrl mods) (memq 'alt mods) (char? (key-base k))))  ; AltGr
                   #t)]))

;; RACKMAC_KEYLOG=1: log to stderr every key event the editor receives ("KEY ...") and every
;; command that ran, however it was started ("CMD <name>": a key, a menu item, the palette, a
;; toolbar button). A driver outside the process (tests/live/) reads these lines to tell
;; "the keystroke arrived and ran its command" from "it was swallowed before the editor saw it".
(define keylog? (and (getenv "RACKMAC_KEYLOG") #t))
(define (keylog fmt . args)
  (when keylog?
    (apply eprintf fmt args)
    (flush-output (current-error-port))))
(when keylog?
  (add-hook! 'after-command (lambda (name) (keylog "CMD ~a\n" name))))

;; Returns #t when the event was consumed.
(define (dispatch-key-event buf ev)
  (define k (event->key ev))
  (keylog "KEY code=~s ctrl=~a alt=~a meta=~a shift=~a other-shift=~s other-alt=~s -> ~a\n"
          (send ev get-key-code) (send ev get-control-down) (send ev get-alt-down) (send ev get-meta-down)
          (send ev get-shift-down) (send ev get-other-shift-key-code) (send ev get-other-altgr-key-code)
          (and k (key->string k)))
  (cond
    [(not k) #f]
    [describe-pending?
     (set! describe-pending? #f)
     (define-values (kind name) (lookup-key (send buf get-keymaps) (list k)))
     (run-hook 'echo
               (case kind
                 [(command) (format "~a runs ~a" (key->string k) name)]
                 [(prefix) (format "~a is a prefix key" (key->string k))]
                 [else (format "~a is not bound" (key->string k))]))
     #t]
    [(and (pair? pending) (eq? (key-base k) 'escape))
     (set-pending! '())
     #t]
    [else
     (define ks (reverse (cons k pending)))
     (define-values (kind name) (lookup-key (send buf get-keymaps) ks))
     (case kind
       [(command)
        (set-pending! '())
        ;; #398: a command whose #:when says it does not apply here is not run by its key
        ;; (menus and the palette already dim it); the key then behaves as unbound.
        (define c (find-command name))
        (cond [(or (not c) (command-enabled? c))
               ;; a region's key: Record Actions and Repeat keep it as the key (buffer.rkt's region-key)
               (call-with-region-key (and (null? (cdr ks))
                                          (object-method-arity-includes? buf 'region-key-for 2)
                                          (send buf region-key-for k name))
                                     (lambda () (run-command/safe name)))
               #t]
              [else (swallow-unbound? k)])]
       [(prefix) (set-pending! (cons k pending)) #t]
       [else
        (cond
          [(pair? pending)
           (define shown (key-sequence->string ks))
           (set-pending! '())
           (run-hook 'echo (string-append shown " is undefined"))
           #t]
          [(and (memq 'shift (key-mods k))
                (let-values ([(kind2 name2) (lookup-key (send buf get-keymaps) (list (without-shift k)))])
                  (and (eq? kind2 'command)
                       (let ([c (find-command name2)]) (and c (memq name2 selection-extenders) name2)))))
           => (lambda (name2)
                (parameterize ([extending-selection? #t]) (run-command/safe name2))
                #t)]
          [else (swallow-unbound? k)])])]))

;; Motion commands that can extend the selection when Shift is added.
(define selection-extenders
  '(word-left word-right line-start line-end doc-start doc-end page-up page-down))
