#lang racket/base
;; "What does this do?" (stage A4, #619): for a command, a key, a hook or a setting, every extension that defined,
;; changed, bound or set it, and where in its source. Pure: it reads the registries (commands and their wraps,
;; keymaps, hooks, settings, definition sites) and returns data; the Explain extension turns it into text, and any
;; other surface (a Rally panel, a test) can read the same records.
;;
;; A contribution is one fact about the thing:
;;   role  'defined   it is defined here (a command, a setting, a hook: who declared it)
;;         'changed   a wrap changes what it does (wrap-command!), outermost first, with its priority
;;         'bound     a key runs it (a command), or what a key runs (a key), in a keymap
;;         'runs      a function on it runs (a hook), in the order they run, with its priority
;;         'set       code set its value (setting-set!)
;;   who   the extension's name, or #f for Rackmac's own
;;   what  details for the role: the priority, the key or command, the keymap's name, the value
;;   site  a srcloc where it was written, or #f
(require racket/contract/base racket/list
         (only-in "command.rkt" find-command command-owner-name command-wraps)
         (only-in "hook.rkt" hook-contributors)
         (only-in "hook-names.rkt" hook-owner hook-description)
         (only-in "keymap.rkt" global-keymap keymap-name keymap-keys-for keymap-bindings parse-key-sequence lookup-key
                  key-sequence->string)
         (only-in "mode.rkt" all-modes mode-name mode-keymap mode-user-keymap find-mode mode-doc mode-files mode-locals
                  mode-display-name mode-chain mode-keymaps mode-role)
         (only-in "settings.rkt" find-setting setting-ref all-settings setting-name setting-doc setting-category
                  setting-default setting-choices setting-label)
         (only-in "definition-site.rkt" definition-site))
(provide (contract-out
          [contribution? (-> any/c boolean?)]
          [contribution-role (-> contribution? (or/c 'defined 'changed 'bound 'runs 'set))]
          [contribution-who (-> contribution? (or/c string? #f))]
          [contribution-what (-> contribution? (or/c list? #f))]
          [contribution-site (-> contribution? (or/c srcloc? #f))]
          [what-does (-> (or/c 'command 'key 'hook 'setting) (or/c symbol? string?) (listof contribution?))]
          [setting-names (-> (listof symbol?))]
          [setting-info (-> symbol? (or/c #f (and/c hash? immutable?)))]
          [language-names (-> (listof symbol?))]
          [language-info (-> symbol? (or/c #f (and/c hash? immutable?)))]))

(struct contribution (role who what site) #:transparent)

;; Every keymap a binding can live in: the global one, then each mode's own and the one code binds into.
(define (all-keymaps)
  (cons global-keymap
        (append* (for/list ([m (in-list (all-modes))])
                   (remove-duplicates (filter values (list (mode-user-keymap (mode-name m)) (mode-keymap m))) eq?)))))
(define (keymap-mode km) (and (not (eq? km global-keymap)) (keymap-name km)))

;; Who bound key sequence KS (parsed) in KM: the extension is not recorded per binding, the site is (bind-key!).
(define (binding-site ks km)
  (definition-site 'shortcut (cons ks (keymap-mode km))))

(define (describe-command name)
  (define c (find-command name))
  (append
   (if c (list (contribution 'defined (command-owner-name name) #f (definition-site 'command name))) '())
   (for/list ([w (in-list (command-wraps name))])
     (contribution 'changed (car w) (list 'priority (cadr w)) (caddr w)))
   (for*/list ([km (in-list (all-keymaps))]
               [ks (in-list (keymap-keys-for km name))])
     (contribution 'bound #f (list 'key (key-sequence->string ks) 'keymap (keymap-name km)) (binding-site ks km)))))

(define (describe-key str)
  (define ks (with-handlers ([exn:fail? (lambda (e) #f)]) (parse-key-sequence str)))
  (if ks
      (for*/list ([km (in-list (all-keymaps))]
                  [cmd (in-value (let-values ([(kind c) (lookup-key (list km) ks)]) (and (eq? kind 'command) c)))]
                  #:when cmd)
        (contribution 'bound #f (list 'command cmd 'keymap (keymap-name km)) (binding-site ks km)))
      '()))

(define (describe-hook name)
  (define owner (hook-owner name))   ; who declared it: "the core", an extension's name, or #f (not declared)
  (append
   (if owner
       (list (contribution 'defined (if (equal? owner "the core") #f owner) (list 'description (hook-description name)) #f))
       '())
   (for/list ([c (in-list (hook-contributors name))])
     (contribution 'runs (car c) (list 'priority (cadr c)) #f))))

(define (describe-setting name)
  (if (find-setting name)
      (append (list (contribution 'defined #f #f (definition-site 'setting name)))
              (let ([site (definition-site 'setting-value name)])
                (if site (list (contribution 'set #f (list 'value (setting-ref name)) site)) '())))
      '()))

(define (what-does kind name)
  (define sym (if (string? name) (string->symbol name) name))
  (case kind
    [(command) (describe-command sym)]
    [(key) (describe-key (if (symbol? name) (symbol->string name) name))]
    [(hook) (describe-hook sym)]
    [(setting) (describe-setting sym)]))

;; ---- settings and Languages, as data (#653: what the Explain extension read from settings.rkt, mode.rkt and
;; keymap.rkt directly, now through the door) ------------------------------------------------------------------

(define (setting-names) (map setting-name (all-settings)))

;; name label doc category value default choices ((value . label) ...) or #f, site
(define (setting-info name)
  (define s (find-setting name))
  (and s (hasheq 'name name
                 'label (or (setting-label s)
                            (string-titlecase (regexp-replace* #rx"-" (symbol->string name) " ")))
                 'doc (or (setting-doc s) "")
                 'category (setting-category s)
                 'value (setting-ref name)
                 'default (setting-default s)
                 'choices (setting-choices s)
                 'site (definition-site 'setting name))))

(define (language-names) (map mode-name (all-modes 'major)))

;; name label doc builds-on (names, nearest first) files locals ((name . value) ...) keys ((key-string command) ...)
;; keymaps (names, in lookup order) site
(define (language-info name)
  (define m (find-mode name))
  (and m (hasheq 'name name
                 'label (mode-display-name name)
                 'doc (or (mode-doc m) "")
                 'builds-on (map mode-name (cdr (mode-chain name)))
                 'files (or (mode-files m) '())
                 'locals (or (mode-locals m) '())
                 'keys (if (mode-keymap m)
                           (sort (for/list ([b (in-list (keymap-bindings (mode-keymap m)))])
                                   (list (key-sequence->string (car b)) (cadr b)))
                                 string<? #:key car)
                           '())
                 'keymaps (map keymap-name (mode-keymaps name))
                 'site (definition-site 'mode name))))
