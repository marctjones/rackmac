#lang racket/base
;; Explain: the editor describes itself (the developers-and-modes plan, A2). Explain a Command and What Does
;; This Key Do? already exist (Base); this adds the rest of what a person or an extension author asks:
;;
;;   Explain a Setting…   what a setting does, its value now and by default, its choices, where it was defined
;;   Explain a Language…  a document Language: its parents, files, keys, local settings, where it was defined
;;   Explain This Spot    the current document at the cursor: its Language and their keymaps, the line and
;;                        column, every mark that covers the cursor, and the local settings in force
;;
;;   What Does This Do?   for a command, a key, a hook or a setting: every extension that defined, changed, bound or
;;                        set it, and where (stage A4, #619; the records are rackmac/describe.rkt's what-does)
;;
;; Each answer is plain text in the Help tab, in office words, the way Explain a Command answers.
;; It reads only rackmac/api (#653): settings, Languages and who-did-what come as data through the door.
;;
;; Its text builders are pure functions of what the registries hold, so tests read them without a window.
(require racket/class racket/list racket/string
         "../api.rkt")

(provide setting-description language-description spot-description what-does-description)

(declare-extension! #:name "Explain" #:version "0.1" #:requires-api 1
                    #:doc "Explain a setting, a document Language, or the spot under the cursor.")

;; ---- text ------------------------------------------------------------------------------------------

(define (value->text v)
  (cond [(string? v) (format "~s" v)]
        [(boolean? v) (if v "on" "off")]
        [(null? v) "none"]
        [else (format "~s" v)]))

(define (defined-in site)
  (if site (format "Defined in ~a\n" (source-label site)) ""))

;; What Explain a Setting shows for the setting named `name`.
(define (setting-description name)
  (define s (setting-info name))
  (define choices (hash-ref s 'choices))
  (string-append
   (format "~a  (~a)\n\n" (hash-ref s 'label) name)
   (if (string=? (hash-ref s 'doc) "") "" (string-append (hash-ref s 'doc) "\n\n"))
   (format "Now: ~a\n" (value->text (hash-ref s 'value)))
   (format "Default: ~a\n" (value->text (hash-ref s 'default)))
   (if choices
       (format "Choices: ~a\n" (string-join (for/list ([c (in-list choices)]) (format "~a (~a)" (cdr c) (value->text (car c)))) ", "))
       "")
   (if (hash-ref s 'category) (format "Shown under: ~a\n" (hash-ref s 'category)) "")
   (defined-in (hash-ref s 'site))
   "\nChange it in Settings\u2026 or, as code, with (setting-set! '" (symbol->string name) " value) in your init.rkt.\n"))

(define (language-label name) (hash-ref (language-info name) 'label))

;; What Explain a Language shows for the Language named `name`.
(define (language-description name)
  (define m (language-info name))
  (define builds-on (hash-ref m 'builds-on))
  (define keys (hash-ref m 'keys))
  (string-append
   (format "~a  (~a)\n\n" (hash-ref m 'label) name)
   (if (string=? (hash-ref m 'doc) "") "" (string-append (hash-ref m 'doc) "\n\n"))
   (if (pair? builds-on)
       (format "Builds on: ~a\n" (string-join (map language-label builds-on) " \u2192 "))
       "")
   (if (pair? (hash-ref m 'files)) (format "Opens: ~a\n" (string-join (hash-ref m 'files) ", ")) "")
   (if (pair? (hash-ref m 'locals))
       (format "Its own settings: ~a\n" (string-join (for/list ([l (in-list (hash-ref m 'locals))])
                                                     (format "~a = ~a" (car l) (value->text (cdr l)))) ", "))
       "")
   (defined-in (hash-ref m 'site))
   (if (null? keys) ""
       (string-append "\nIts keys:\n" (string-join (for/list ([k (in-list keys)]) (format "  ~a  ~a" (car k) (cadr k))) "\n") "\n"))))

;; What Explain This Spot shows for tab b with the cursor at pos.
(define (spot-description b pos)
  (define name (send b get-mode))
  (define line (buffer-position->line pos b))
  (define col (- pos (buffer-line-start line b)))
  (define m (language-info name))
  (define chain (cons name (hash-ref m 'builds-on)))
  (define marks
    (for*/list ([set (in-list (buffer-decoration-names b))]
                [r (in-list (buffer-decorations set b))]
                #:when (and (<= (car r) pos) (< pos (cdr r))))
      (format "  ~a, from ~a to ~a" set (car r) (cdr r))))
  (define locals
    (remove-duplicates
     (for*/list ([n (in-list chain)] [l (in-list (hash-ref (language-info n) 'locals))]) (car l))))
  (string-append
   (format "~a, line ~a, column ~a (position ~a)\n\n" (or (send b get-name) "This document") line (add1 col) pos)
   (format "Language: ~a\n" (string-join (map (lambda (n) (format "~a (~a)" (language-label n) n)) chain) " \u2192 "))
   (format "Keys are looked up in: ~a, then the app's own\n"
           (string-join (map symbol->string (hash-ref m 'keymaps)) ", "))
   (if (null? marks) "Marks here: none\n" (string-append "Marks here:\n" (string-join marks "\n") "\n"))
   (if (null? locals) ""
       (format "Settings of this Language: ~a\n"
               (string-join (for/list ([v (in-list locals)]) (format "~a = ~a" v (value->text (send b local-ref v #f)))) ", ")))))

;; ---- the Help tab ----------------------------------------------------------------------------------------

(define (show-help! text)
  (define b (or (for/first ([x (in-list (all-buffers))] #:when (equal? (send x get-name) "Help")) x)
                (new-buffer! "Help")))
  (set-buffer-text! text b)
  (send b set-shown! #t)
  (set-current-buffer! b))

;; ---- commands --------------------------------------------------------------------------------------------

(define (setting-spec)
  (ask-choice "Setting"
              (lambda () (for/list ([n (in-list (setting-names))])
                           (list (hash-ref (setting-info n) 'label) (symbol->string n) n)))
              #:describe "a setting"))

(define (language-spec)
  (ask-choice "Language"
              (lambda () (for/list ([n (in-list (language-names))])
                           (list (language-label n) (symbol->string n) n)))
              #:describe "a Language"))

(define-command (explain-setting [name (setting-spec)])
  #:title "Explain a Setting\u2026" #:menu "Help" #:menu-order 13 #:icon "settings"
  #:aliases ("describe setting" "describe variable" "what does this setting do" "help setting")
  #:category "Help"
  #:help "Read what a setting does, its value now and by default."
  (when name (show-help! (setting-description name))))

(define-command (explain-language [name (language-spec)])
  #:title "Explain a Language\u2026" #:menu "Help" #:menu-order 14 #:icon "language"
  #:aliases ("describe mode" "explain mode" "describe language" "what keys does this language have")
  #:category "Help"
  #:help "Read what a document Language does: its files, keys and settings."
  (when name (show-help! (language-description name))))

(define-command (explain-this-spot)
  #:title "Explain This Spot" #:menu "Help" #:menu-order 15 #:icon "info"
  #:aliases ("describe char" "what is here" "describe point" "where am i" "explain cursor")
  #:category "Help"
  #:help "Read what is at the cursor: the Language, the line and column, and any marks there."
  #:when (lambda () (let ([b (current-buffer)]) (and b (text-buffer? b))))
  (define b (current-buffer))
  (define-values (s e) (buffer-selection b))
  (show-help! (spot-description b e)))

;; ---- What Does This Do? (A4, #619) ---------------------------------------------------------------------

(define kind-words '((command . "command") (key . "key") (hook . "hook") (setting . "setting")))

;; One line per contribution, in office words: who did what, and where it was written.
(define (contribution-line c)
  ;; #843: a person's extension that uses Rackmac's internal modules is labelled wherever it is named
  (define who (let ([n (contribution-who c)])
                (cond [(not n) "Rackmac"]
                      [(extension-uses-internals? n) (format "~a (uses internals, may break on update)" n)]
                      [else n])))
  (define what (or (contribution-what c) '()))
  (define (field k) (let ([m (memq k what)]) (and m (pair? (cdr m)) (cadr m))))
  (define where (if (contribution-site c) (format " (~a)" (source-label (contribution-site c))) ""))
  (string-append
   "  "
   (case (contribution-role c)
     [(defined) (if (field 'description) (format "Declared by ~a: ~a" who (field 'description)) (format "Defined by ~a" who))]
     [(changed) (format "Changed by ~a, priority ~a" who (field 'priority))]
     [(bound) (if (field 'command)
                  (format "Runs ~a, in the ~a keys" (field 'command) (field 'keymap))
                  (format "Key ~a, in the ~a keys" (field 'key) (field 'keymap)))]
     [(runs) (format "~a runs a function on it, priority ~a" who (field 'priority))]
     [(set) (format "Set to ~a by code" (value->text (field 'value)))]
     [else (format "~a" (contribution-role c))])
   where))

;; What What Does This Do? shows for a command, a key, a hook or a setting.
(define (what-does-description kind name)
  (define cs (what-does kind name))
  (string-append
   (format "~a ~a\n\n" (string-titlecase (cdr (assq kind kind-words))) name)
   (if (null? cs)
       (format "Nothing defines, changes, binds or sets this ~a.\n" (cdr (assq kind kind-words)))
       (string-append (string-join (map contribution-line cs) "\n") "\n"))))

(define (kind-spec)
  (ask-choice "What"
              (lambda () (for/list ([k (in-list kind-words)]) (list (string-titlecase (cdr k)) (cdr k) (car k))))
              #:describe "a kind of thing"))

(define (name-spec)
  (ask-text "Name" #:describe "the command, key (such as Mod-b), hook or setting"))

(define-command (what-does-this-do [kind (kind-spec)] [name (name-spec)])
  #:title "What Does This Do?\u2026" #:menu "Help" #:menu-order 15 #:icon "info"
  #:aliases ("who changed this" "describe function" "what extensions touch this" "who defined this")
  #:category "Help"
  #:help "For a command, a key, a hook or a setting: every extension that defined, changed, bound or set it, and where."
  (when (and kind name (not (string=? (string-trim name) "")))
    (show-help! (what-does-description kind (string-trim name)))))
