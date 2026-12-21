#lang racket/base
;; Explain: the editor describes itself (the developers-and-modes plan, A2). Explain a Command and What Does
;; This Key Do? already exist (Base); this adds the rest of what a person or an extension author asks:
;;
;;   Explain a Setting…   what a setting does, its value now and by default, its choices, where it was defined
;;   Explain a Language…  a document Language: its parents, files, keys, local settings, where it was defined
;;   Explain This Spot    the current document at the cursor: its Language and their keymaps, the line and
;;                        column, every mark that covers the cursor, and the local settings in force
;;
;; Each answer is plain text in the Help tab, in office words, the way Explain a Command answers.
;; Hooks are not explained yet: the hook table is closed (hardening item 2); Explain a Hook follows it.
;;
;; Its text builders are pure functions of what the registries hold, so tests read them without a window.
(require racket/class racket/list racket/string
         "../api.rkt"
         (only-in "../settings.rkt" all-settings find-setting setting-name setting-doc setting-category
                  setting-default setting-choices setting-label)
         (only-in "../mode.rkt" find-mode all-modes mode-name mode-doc mode-files mode-locals mode-keymap
                  mode-display-name mode-chain mode-keymaps)
         (only-in "../keymap.rkt" keymap-bindings key-sequence->string keymap-name)
         (only-in "../definition-site.rkt" definition-site)
         (only-in "../show-definition.rkt" site-label))

(provide setting-description language-description spot-description)

(declare-extension! #:name "Explain" #:version "0.1" #:requires-api 1
                    #:doc "Explain a setting, a document Language, or the spot under the cursor.")

;; ---- text ------------------------------------------------------------------------------------------

(define (value->text v)
  (cond [(string? v) (format "~s" v)]
        [(boolean? v) (if v "on" "off")]
        [(null? v) "none"]
        [else (format "~s" v)]))

(define (defined-in kind name)
  (define loc (definition-site kind name))
  (if loc (format "Defined in ~a\n" (site-label loc)) ""))

(define (setting-title s)
  (or (setting-label s)
      (string-titlecase (string-replace (symbol->string (setting-name s)) "-" " "))))

;; What Explain a Setting shows for the setting named `name`.
(define (setting-description name)
  (define s (find-setting name))
  (define choices (setting-choices s))
  (string-append
   (format "~a  (~a)\n\n" (setting-title s) name)
   (if (string=? (or (setting-doc s) "") "") "" (string-append (setting-doc s) "\n\n"))
   (format "Now: ~a\n" (value->text (setting-ref name)))
   (format "Default: ~a\n" (value->text (setting-default s)))
   (if choices
       (format "Choices: ~a\n" (string-join (for/list ([c (in-list choices)]) (format "~a (~a)" (cdr c) (value->text (car c)))) ", "))
       "")
   (if (setting-category s) (format "Shown under: ~a\n" (setting-category s)) "")
   (defined-in 'setting name)
   "\nChange it in Settings\u2026 or, as code, with (setting-set! '" (symbol->string name) " value) in your init.rkt.\n"))

(define (binding-lines km)
  (sort (for/list ([b (in-list (keymap-bindings km))])
          (format "  ~a  ~a" (key-sequence->string (car b)) (cadr b)))
        string<?))

;; What Explain a Language shows for the Language named `name`.
(define (language-description name)
  (define m (find-mode name))
  (define chain (mode-chain name))
  (define bindings (if (mode-keymap m) (binding-lines (mode-keymap m)) '()))
  (string-append
   (format "~a  (~a)\n\n" (mode-display-name name) name)
   (if (string=? (or (mode-doc m) "") "") "" (string-append (mode-doc m) "\n\n"))
   (if (pair? (cdr chain))
       (format "Builds on: ~a\n" (string-join (map (lambda (p) (mode-display-name (mode-name p))) (cdr chain)) " \u2192 "))
       "")
   (if (pair? (or (mode-files m) '())) (format "Opens: ~a\n" (string-join (mode-files m) ", ")) "")
   (if (pair? (or (mode-locals m) '()))
       (format "Its own settings: ~a\n" (string-join (for/list ([l (in-list (mode-locals m))])
                                                     (format "~a = ~a" (car l) (value->text (cdr l)))) ", "))
       "")
   (defined-in 'mode name)
   (if (null? bindings) "" (string-append "\nIts keys:\n" (string-join bindings "\n") "\n"))))

;; What Explain This Spot shows for tab b with the cursor at pos.
(define (spot-description b pos)
  (define name (send b get-mode))
  (define line (buffer-position->line pos b))
  (define col (- pos (buffer-line-start line b)))
  (define chain (mode-chain name))
  (define marks
    (for*/list ([set (in-list (buffer-decoration-names b))]
                [r (in-list (buffer-decorations set b))]
                #:when (and (<= (car r) pos) (< pos (cdr r))))
      (format "  ~a, from ~a to ~a" set (car r) (cdr r))))
  (define locals
    (remove-duplicates
     (for*/list ([m (in-list chain)] [l (in-list (or (mode-locals m) '()))]) (car l))))
  (string-append
   (format "~a, line ~a, column ~a (position ~a)\n\n" (or (send b get-name) "This document") line (add1 col) pos)
   (format "Language: ~a\n" (string-join (map (lambda (m) (format "~a (~a)" (mode-display-name (mode-name m)) (mode-name m))) chain) " \u2192 "))
   (format "Keys are looked up in: ~a, then the app's own\n"
           (string-join (map (lambda (k) (symbol->string (keymap-name k))) (mode-keymaps name)) ", "))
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
              (lambda () (for/list ([s (in-list (all-settings))])
                           (list (setting-title s) (symbol->string (setting-name s)) (setting-name s))))
              #:describe "a setting"))

(define (language-spec)
  (ask-choice "Language"
              (lambda () (for/list ([m (in-list (all-modes 'major))])
                           (list (mode-display-name (mode-name m)) (symbol->string (mode-name m)) (mode-name m))))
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
