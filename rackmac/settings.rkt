#lang racket/base
;; The one settings system (the old re-plan S6, "settings-core" #270): `define-setting`
;; registers a name with a contract, default, doc, category and scope; `setting-ref` resolves
;; document -> Language -> global, matching the office pattern of "this document" overriding
;; "this file type" overriding "everywhere". Pure (no GUI): it knows nothing about buffer% or
;; current-buffer, only about a `#:document` value it treats as an opaque eq?-comparable key
;; (a buffer instance in practice) and a `#:language` symbol (a mode name) -- callers supply
;; both explicitly, which keeps this module beneath buffer.rkt/editor.rkt so v0.4 can migrate
;; #:locals onto it later without a require cycle.
;;
;; The global value persists to <config>/settings.rkt, a `#lang rackmac/settings` file
;; (#916 (old text-first surfaces design §3.1); the owner's decision of 2026-10-17 reversing the old re-plan §6's
;; put-preferences for settings). It is parsed, never evaluated (rackmac/settings/grammar.rkt), and
;; changed only by patching the value that changed, so a person's comments, blank lines and order
;; survive; an entry for a setting no extension registers now is left exactly as it is. A file that
;; cannot be read whole is never written: the change holds for the session and the Activity log says
;; why. The first time, settings.rktd (the put-preferences file) is migrated: its values become
;; settings.rkt, it is copied to settings.rktd.backup, and it stays where it was, unchanged, so an
;; older Rackmac still reads it. Document overrides are session-only. A Language's value is kept in
;; the file as (name value language) (`tfs-settings-scopes`) when it is set with #:save? (the
;; Settings dialog's way); from code (rackmac/api's setting-set!) it holds for the session.
;;
;; Reading and writing the file go through two parameters, so the Settings dialog's module can
;; patch the open tab instead when settings.rkt is open there (rackmac/ui/settings-dialog.rkt).
(require racket/list racket/file racket/string syntax/location (for-syntax racket/base)
         "owner.rkt" "hook.rkt" "platform.rkt" "store.rkt" "definition-site.rkt" "patch.rkt"
         "settings/grammar.rkt")
(provide define-setting setting-ref setting-set! find-setting all-settings
         setting-name setting-doc setting-category setting-scope setting-default setting-contract
         setting-choices setting-label settings-file-path legacy-settings-file-path
         stored-setting-value settings-text-reader settings-file-writer settings-file-parse
         restore-global-from-file!)

;; contract: a plain predicate (any/c -> boolean?), not a racket/contract value -- consistent
;; with #:when elsewhere in this codebase (command.rkt), and simple enough that a bad value can
;; always be reported instead of raised (below).
;;
;; choices (#291, settings-dialog-min): #f for an open-ended setting, or a list of (value . label)
;; pairs for one with a finite set of values -- the Settings dialog uses it to draw a `choice%`
;; with friendly labels (e.g. editor-theme's System/Light/Dark) instead of a text field.
;;
;; label (#424): the plain-word name the Settings dialog shows, or #f for the name title-cased.
(struct setting (name contract default doc category scope choices label) #:transparent)

(define registry (make-hasheq))            ; name -> setting
(define global-values (make-hasheq))       ; name -> current global value
(define language-overrides (make-hash))    ; (cons name language) -> value
;; A document is any value the caller treats as one (a buffer% instance in practice); a weak
;; hash means a closed document's overrides do not keep it alive or leak.
(define document-overrides (make-weak-hasheq))   ; document -> hasheq(name -> value)

(define (settings-file-path) (build-path (config-dir) "settings.rkt"))
(define (legacy-settings-file-path) (build-path (config-dir) "settings.rktd"))
(define (legacy-backup-path) (build-path (config-dir) "settings.rktd.backup"))

;; ---- the file ----------------------------------------------------------------------------------

;; path -> the file's current text, or #f when there is none.
(define settings-text-reader
  (make-parameter (lambda (path) (and (file-exists? path) (file->string path)))))
;; path old-text new-text edits -> void: puts the patched text where the reader will find it.
(define settings-file-writer
  (make-parameter (lambda (path old-text new-text edits) (write-text-atomically! path new-text))))

(define (write-text-atomically! path text)
  (make-directory* (config-dir))
  (call-with-atomic-output-file path (lambda (out tmp) (write-string text out) (void))))

(define cache #f)                ; (cons text parsed): the last parse, reused while the text is the same
(define reported (make-hash))    ; path -> the text whose problems were last reported

;; The settings file as it is now, parsed (after migrating settings.rktd, the first time); its
;; problems are reported once for each version of the text.
(define (settings-file-parse)
  (migrate-if-needed!)
  (define path (settings-file-path))
  (define text (or (with-handlers ([exn:fail:filesystem? (lambda (e) (report-error! (path->string path) e) #f)])
                     ((settings-text-reader) path))
                   ""))
  (unless (and cache (string=? (car cache) text)) (set! cache (cons text (parse-settings text))))
  (define p (cdr cache))
  (unless (equal? (hash-ref reported path #f) text)
    (hash-set! reported path text)
    (for ([pr (in-list (parsed-problems p))])
      (report-error! 'settings (format "settings.rkt, line ~a: ~a" (line-number text (problem-start pr))
                                       (problem-message pr)))))
  p)

(define (line-number text pos)
  (add1 (for/sum ([c (in-string text 0 (min pos (string-length text)))]) (if (char=? c #\newline) 1 0))))

;; The value the file holds for name, or default.
(define (stored-setting-value name [default #f]) (parsed-ref (settings-file-parse) name default))

;; Writes name's new value into the file as a patch of that value (or a new entry).
(define (store-global! name val)
  (define p (settings-file-parse))
  (cond
    [(not (parsed-ok? p))
     (report-error! 'settings (format "settings.rkt could not be read whole, so ~a = ~s holds for now but is not saved; fix the file and change it again"
                                      name val))]
    [else
     ;; name: a setting's name, or (cons name language) for one Language's value
     (define edits (set-value-edits p name val
                                    #:entry-line (lambda (n v)
                                                   (if (pair? n)
                                                       (format "(~a ~a ~a)" (car n) (render-value v) (cdr n))
                                                       (format "(~a ~a)" n (render-value v))))))
     (unless (null? edits)
       (define new-text (apply-edits (parsed-text p) edits))
       (with-handlers ([exn:fail? (lambda (e) (report-error! (path->string (settings-file-path)) e))])
         ((settings-file-writer) (settings-file-path) (parsed-text p) new-text edits)))]))

;; ---- migration from settings.rktd ------------------------------------------------------------

(define migrated (make-hash))    ; config dirs already looked at in this run

(define (migrate-if-needed!)
  (define dir (path->string (config-dir)))
  (unless (hash-ref migrated dir #f)
    (hash-set! migrated dir #t)
    (define new (settings-file-path))
    (define old (legacy-settings-file-path))
    (when (and (not (file-exists? new)) (file-exists? old) (not (file-exists? (legacy-backup-path))))
      (define values* (legacy-values old))
      (when values*
        (write-text-atomically!
         new
         (string-append settings-file-header
                        ";; Moved here from settings.rktd, which is kept as it was (and copied to\n"
                        ";; settings.rktd.backup).\n\n"
                        (string-append* (for/list ([n+v (in-list (sort values* symbol<? #:key car))])
                                          (format "(~a ~s)\n" (car n+v) (cadr n+v))))))
        (copy-file old (legacy-backup-path) #t)))))

;; The (name value) pairs of a put-preferences file, or #f when it is not one (store.rkt then
;; moves it aside and reports it, as it always has).
(define (legacy-values path)
  (define v (with-handlers ([exn:fail? (lambda (e) #f)]) (call-with-input-file path read)))
  (cond
    [(and (list? v) (andmap (lambda (x) (and (list? x) (= (length x) 2) (symbol? (car x)))) v)) v]
    [else (store-ref path 'any #f) #f]))

;; Distinguishes "no override recorded" from "recorded, value is #f".
(define no-value (gensym 'no-value))
(define (hash-ref/found h k)
  (define v (hash-ref h k no-value))
  (values (not (eq? v no-value)) v))

(define (register-setting! name #:contract pred #:default default #:doc [doc ""]
                           #:category [category "General"] #:scope [scope 'global]
                           #:choices [choices #f]
                           #:label [label #f]
                           #:site [site #f])      ; where it was defined (define-setting records it)
  (unless (and (procedure? pred) (procedure-arity-includes? pred 1))
    (raise-argument-error 'define-setting "(-> any/c boolean?)" pred))
  (unless (memq scope '(global document))
    (raise-argument-error 'define-setting "(or/c 'global 'document)" scope))
  (unless (pred default)
    (raise-argument-error 'define-setting "a #:default satisfying #:contract" default))
  (when choices
    (unless (and (list? choices) (pair? choices)
                (andmap (lambda (c) (and (pair? c) (string? (cdr c)))) choices))
      (raise-argument-error 'define-setting "(listof (cons/c any/c string?))" choices))
    (unless (member default (map car choices))
      (raise-argument-error 'define-setting "a #:default among #:choices" default)))
  (define old (hash-ref registry name #f))
  (hash-set! registry name (setting name pred default doc category scope choices label))
  ;; Seed the global value from disk every time a setting is (re)registered -- global values
  ;; are write-through (setting-set! saves immediately), so the file is always the source of
  ;; truth and reloading (Reload Extensions, or a real restart) picking it back up is exactly
  ;; the same read.
  (define file (settings-file-parse))
  (define en (parsed-entry file name))
  (hash-set! global-values name
             (cond [(not en) default]
                   [(pred (entry-value en)) (entry-value en)]
                   [else (report-error! 'define-setting
                                        (format "settings.rkt, line ~a: ~a: ~v does not satisfy its contract; using the default ~v"
                                                (line-number (parsed-text file) (entry-start en))
                                                name (entry-value en) default))
                         default]))
  ;; and its Language values: (name value language) entries
  (for ([en (in-list (parsed-entries file))]
        #:when (and (pair? (entry-name en)) (eq? (car (entry-name en)) name))
        #:when (eq? en (parsed-entry file (entry-name en))))
    (define where (format "settings.rkt, line ~a" (line-number (parsed-text file) (entry-start en))))
    (cond
      [(not (eq? scope 'document))
       (report-error! 'define-setting (format "~a: ~a is a global setting; it cannot be set for one Language" where name))]
      [(pred (entry-value en)) (hash-set! language-overrides (entry-name en) (entry-value en))]
      [else (report-error! 'define-setting (format "~a: ~a for ~a: ~v does not satisfy its contract; not used"
                                                   where name (cdr (entry-name en)) (entry-value en)))]))
  (define old-site (set-site! 'setting name site))
  (register-undo! 'setting
                  (lambda ()
                    (restore-site! 'setting name old-site)
                    (if old (hash-set! registry name old) (hash-remove! registry name))
                    (hash-remove! global-values name)))
  (run-hook 'setting-registered name))

;; A macro (not a rule) so the use site is in hand for Show Definition.
(define-syntax (define-setting stx)
  (syntax-case stx ()
    [(_ name kw ...) #`(register-setting! 'name kw ... #:site (quote-srcloc #,stx))]))

(define (find-setting name) (hash-ref registry name #f))
(define (all-settings) (sort (hash-values registry) symbol<? #:key setting-name))

;; The value an override table has recorded for `name`, or #f/#f if none (never confused with
;; a stored value that happens to be #f, via hash-ref/found above).
(define (document-override doc name)
  (define h (and doc (hash-ref document-overrides doc #f)))
  (if h (hash-ref/found h name) (values #f #f)))
(define (language-override lang name)
  (if lang (hash-ref/found language-overrides (cons name lang)) (values #f #f)))

;; Resolution order: document -> Language -> global -> #:default. An unknown name is reported
;; (never raised, so a typo in a hook or a stale extension cannot crash a caller) and reads as #f.
(define (setting-ref name #:document [doc #f] #:language [lang #f])
  (define s (hash-ref registry name #f))
  (cond
    [(not s) (report-error! 'setting-ref (format "unknown setting ~a" name)) #f]
    [(not (eq? (setting-scope s) 'document)) (hash-ref global-values name (lambda () (setting-default s)))]
    [else
     (define-values (dfound? dval) (document-override doc name))
     (define-values (lfound? lval) (language-override lang name))
     (cond [dfound? dval]
           [lfound? lval]
           [else (hash-ref global-values name (lambda () (setting-default s)))])]))

;; Sets the value at the most specific level given (document, else Language, else global).
;; A #:document or #:language on a #:scope 'global setting, an unknown name, or a value that
;; fails the contract is reported to the Activity log and leaves the setting unchanged --
;; never raised, so a bad value from a script or a hand-edited init file cannot crash the
;; editor (the old re-plan: "contract violations report to Activity").
;; save?: #f for a value that holds for this session only, which is what code in init.rkt or an
;; extension gets (rackmac/api's setting-set!): code sets it again at every launch, so writing it
;; would only make the dialog's own changes to it revert.
(define (setting-set! name val #:document [doc #f] #:language [lang #f] #:save? [save? #t])
  (define s (hash-ref registry name #f))
  (cond
    [(not s) (report-error! 'setting-set! (format "unknown setting ~a" name))]
    [(and (or doc lang) (not (eq? (setting-scope s) 'document)))
     (report-error! 'setting-set!
                    (format "~a is a global setting; it cannot be set per-document or per-Language" name))]
    [(not ((setting-contract s) val))
     (report-error! 'setting-set! (format "~a: ~v does not satisfy its contract" name val))]
    [doc
     (hash-update! document-overrides doc (lambda (h) (hash-set h name val)) hasheq)
     (run-hook 'setting-changed name)]
    [lang
     (hash-set! language-overrides (cons name lang) val)
     (when save? (store-global! (cons name lang) val))
     (run-hook 'setting-changed name)]
    [else
     (hash-set! global-values name val)
     (when save? (store-global! name val))
     (run-hook 'setting-changed name)]))

;; Puts name's global value back to what the file holds (or the default): what code set for the
;; session ends when the extension that set it unloads.
(define (restore-global-from-file! name)
  (define s (hash-ref registry name #f))
  (when s
    (define en (parsed-entry (settings-file-parse) name))
    (hash-set! global-values name
               (if (and en ((setting-contract s) (entry-value en))) (entry-value en) (setting-default s)))
    (run-hook 'setting-changed name)))
