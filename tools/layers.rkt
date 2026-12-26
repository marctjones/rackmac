#lang racket/base
;; The layers of the code base, and a walker that says what each module requires.
;;
;; Two things live here so that more than one tool can share them (the old 2026-12-18 plan,
;; wave 4: LINT states the layers in a test; BACKLOG counts what a feature takes from the private core):
;;
;;   1. `module-requires`: from a module's file to what it requires directly, read from the COMPILED
;;      module (`module-compiled-imports`), not from the text. So `require`s that a macro expands to
;;      (text-lib.rkt's, for one), `only-in`, `prefix-in` and the like are all seen, and a `require` in
;;      a comment or a string is not. `lazy-require` is NOT seen: it is a run-time `dynamic-require`.
;;   2. The layer table: `layer-of` says which layer a module belongs to, `edge-allowed?` says whether
;;      one module may require another.
;;
;; Layers, lowest first (a layer may require its own layer and any lower one, except where said):
;;
;;   text      rally/rally-text/ and rackmac/text-lib.rkt. No racket/gui, racket/draw, nothing of the app.
;;   models    rackmac-flow/, rackmac-slides/: the shared document models (rackmac#726). Nothing of the app, no GUI, no draw;
;;             tests/format-layering-test.rkt holds each model's and format library's own package rule.
;;   libs      rackmac-markdown/, rackmac-docx/, rackmac-sheets/, rackmac-pptx/, rackmac-odf/, rackmac-rtf/, rackmac-compound/, rackmac-old-office/, rackmac-iwork/, rackmac-docling/, rackmac-mail/, rackmac-pdf/, rackmac-svg/, rackmac-code/, rackmac-llm/, rackmac-lens/ and the shim docx-lib.rkt. Libraries a person
;;             could use without Rackmac: the same GUI rule as `text`. A format library may use its model.
;;             rackmac-kernel/, the new core (docs/KERNEL.md), sits here too: it may use rally-text only, and
;;             the old core, rackmac/, may not use it (no adapter is written, docs/DEVELOPMENT.md).
;;   pure      the pure core: every rackmac/ module whose header comment says "Pure (no GUI)", plus
;;             `pure-support`, the GUI-free modules those depend on that carry no label (listed below).
;;   engine    rackmac/text-engine/ without its format modules, plus ui/tokens.rkt, theme.rkt (the faces and
;;             size), ui/icons.rkt, ui/controls/ (Rackmac's theme over rally's controls), and rally/ (the widget
;;             toolkit and its drawing layer, gfx.rkt: a library that requires nothing of the app), and host.rkt
;;             (Rally's host services, named for the core).
;;             The canvas, layout, marks and structure: may use text, libs, pure; nothing of the app.
;;   shell     the editor's own state and registries that formats and features register into
;;             (editor, buffer, buffer-api, modes, document-kind, status, toolbar, input ...). Not in
;;             the plan's list; the code needs a layer between the engine and the formats because a
;;             format may use `editor.rkt` and the engine may not.
;;   formats   one file format each: Markdown (md-*; the files moved to ext/markdown/), Docling (docling*), Word
;;             (docx-*), tables and CSV (table*, table/csv-structure), code (code/), the document style sheet.
;;   features  everything else in rackmac/: windows, panels, the Library, spelling, search, the Languages
;;             (lang-*), the public API (api.rkt, lang/*) and app.rkt. Default for an unlisted module.
;;   ext       rackmac/ext/: a built-in extension, one file (ext/<name>.rkt) or a folder (ext/<name>/main.rkt
;;             and its other modules). It may require any core module but the private ones (rule 1), its own
;;             folder's modules, and another extension's api.rkt (rule 4).
;;   elements  rackmac-elements/: what a part may draw with. May use the kernel and Rally.
;;   parts     rackmac-parts/: the parts that come with Rackmac. The loader compiles them; `raco make` does not.
;;   window    rackmac-shell/: the window, and what is not a part yet. May use all of the above.
;;
;; A module's layer is decided by `layer-of` from its path relative to the checkout, by patterns with a
;; default, never by a list of every file, so a renamed or deleted module (wave 3's R and U) neither
;; fails the lint nor goes unseen: an unlisted module is a feature.
(require racket/list racket/path racket/string racket/file racket/runtime-path syntax/modcode)

(provide repo-root relative-to-root submodule-rule
         source-files module-requires part-module? part-exports
         (struct-out layer) layers layer-of rank-of
         pure-header? pure-labelled pure-support
         gui-library? checkout-file? public-module? private-module? private-modules extension-of
         edge-allowed? edge-rule misplaced engine-format? gui-chain violations header-text
         lib-roots)

(define-runtime-path repo-root "..")

;; The path relative to the checkout, as a string with `/`.
(define (relative-to-root p)
  (path->string (find-relative-path (simple-form-path repo-root) (simple-form-path p))))

;; ---------------------------------------------------------------------------------------------
;; The walker

;; The trees the lint reads, and the directories under them it skips.
(define lib-roots '("rackmac-llm" "rackmac-flow" "rackmac-slides" "rackmac-markdown" "rackmac-mdslides" "rackmac-docx" "rackmac-sheets" "rackmac-pptx" "rackmac-odf" "rackmac-rtf" "rackmac-compound" "rackmac-old-office" "rackmac-iwork" "rackmac-docling" "rackmac-mail" "rackmac-pdf" "rackmac-svg" "rackmac-code" "rackmac-lens" "rackmac-kernel" "rally"))
;; The window, the parts that come with it, and what a part may draw with (#1034).
(define app-roots '("rackmac-elements" "rackmac-parts" "rackmac-shell"))
(define skipped-dirs '("compiled" "tests" "bench" "rally-tests" "rally-demo" "docs" "native"))

;; Every module of the code base as a complete path, sorted: the format libraries, the kernel, Rally, the elements,
;; the parts and the shell. No tests, benchmarks, compiled files, or info.rkt (a `#lang info` file, not a module of
;; the app). A root that is not a directory is skipped.
(define (source-files)
  (sort
   (for*/list ([d (in-list (append app-roots lib-roots))]
               #:when (directory-exists? (build-path repo-root d))
               [p (in-directory (build-path repo-root d)
                                (lambda (dir) (not (member (path->string (file-name-from-path dir)) skipped-dirs))))]
               #:when (and (file-exists? p)
                           (regexp-match? #rx"[.]rkt$" (path->string p))
                           (not (equal? (path->string (file-name-from-path p)) "info.rkt"))))
     (simple-form-path p))
   string<? #:key path->string))

(define walker-namespace #f)

(define cache (make-hash))   ; complete path -> list of requires

;; A part is `#lang rackmac/part`. The loader compiles it; `raco make` cannot, because that language is not a collection.
(define (part-module? p)
  (and (file-exists? p)
       (call-with-input-file p
         (lambda (in)
           (define line (read-line in 'any))
           (and (string? line) (regexp-match? #rx"^#lang rackmac/part([ \t\r]*)$" line))))))

(define (part-forms p)
  (call-with-input-file p
    (lambda (in)
      (void (read-line in 'any))
      (parameterize ([read-accept-reader #f] [read-accept-lang #f] [read-accept-compiled #f] [read-accept-graph #f]
                     [read-accept-infix-dot #f] [read-case-sensitive #t] [current-readtable #f])
        (for/list ([form (in-port read in)]) form)))))

(define (require-specs spec)
  (cond
    [(or (string? spec) (symbol? spec) (path? spec)) (list spec)]
    [(and (pair? spec) (memq (car spec) '(only-in except-in prefix-in rename-in combine-in for-syntax for-label for-template for-meta just-meta)))
     (require-specs (cadr spec))]
    [(and (pair? spec) (memq (car spec) '(file lib quote submod))) (list spec)]
    [else '()]))

(define (part-exports p)
  (sort
   (remove-duplicates
    (append-map
     (lambda (form)
       (if (and (pair? form) (eq? (car form) 'provide))
           (for/list ([s (in-list (cdr form))] #:when (symbol? s)) s)
           '()))
     (part-forms p)))
   symbol<?))

;; What the module at `p` requires directly (all phases), without repeats, in the order the compiled
;; module lists them. Each item is either a complete path (a file of this checkout or any other file
;; the require names) or a string naming a library as its module path writes it, "racket/gui/base",
;; "racket/list", "#%kernel". Reads the compiled .zo when it is current; compiles in memory when it is not
;; (`raco make` first, so that is quick). Instantiates nothing. A part has no compiled file of raco's: its
;; requires are read from the source.
(define (module-requires p0)
  (define p (simple-form-path p0))
  (hash-ref! cache p
    (lambda ()
      (define dir (let-values ([(d n x) (split-path p)]) d))
      (cond
        [(part-module? p)
         (remove-duplicates
          (for*/list ([form (in-list (part-forms p))]
                      #:when (and (pair? form) (eq? (car form) 'require))
                      [spec (in-list (cdr form))]
                      [name (in-list (require-specs spec))])
            (resolve-require name dir)))]
        [else
         (unless walker-namespace (set! walker-namespace (make-base-namespace)))
         (define code
           (parameterize ([current-namespace walker-namespace]
                          [read-accept-reader #t] [read-accept-lang #t])
             (get-module-code p)))
         (remove-duplicates
          (for*/list ([phase+mpis (in-list (module-compiled-imports code))]
                      [mpi (in-list (cdr phase+mpis))])
            (resolve-require (let-values ([(name base) (module-path-index-split mpi)]) name) dir)))]))))

;; A module path as written (what `module-path-index-split` gives) to a complete path or a library name.
(define (resolve-require name dir)
  (cond
    [(string? name) (simple-form-path (build-path dir name))]
    [(path? name) (simple-form-path name)]
    [(symbol? name) (symbol->string name)]
    [(and (pair? name) (eq? (car name) 'file)) (simple-form-path (build-path dir (cadr name)))]
    [(and (pair? name) (eq? (car name) 'lib))
     (let ([parts (cdr name)])
       (if (null? (cdr parts)) (car parts)
           (string-append (string-join (cdr parts) "/") "/" (regexp-replace #rx"[.]rkt$" (car parts) ""))))]
    [(and (pair? name) (eq? (car name) 'quote)) (format "#%~a" (cadr name))]
    [(and (pair? name) (eq? (car name) 'submod)) (resolve-require (cadr name) dir)]
    [else (format "~s" name)]))

;; ---------------------------------------------------------------------------------------------
;; Libraries and files

;; A GUI or drawing library, by the name it is required under. The code in these needs a display;
;; the three lowest layers must not touch them. (An external library that pulls one in itself, such as
;; `pict`, is not seen: only what a module names is.)
(define (gui-library? r)
  (and (string? r)
       (regexp-match? #rx"^(racket/(gui|draw|snip)|mred|framework)(/|$)" r)))

;; Is the require a file of this checkout's code (rather than a library)?
(define (checkout-file? r)
  (and (path? r)
       (let ([rel (relative-to-root r)])
         (and (not (regexp-match? #rx"^[.][.]" rel))
              (regexp-match? #rx"[.]rkt$" rel)))))

;; ---------------------------------------------------------------------------------------------
;; The pure core

;; "Pure (no GUI)" in a module's header (also "pure (no GUI)" and "Pure (no GUI, no file access)"): the comment block that starts on the line after `#lang`. A
;; phrase wrapped over two lines still counts: the comment marks are dropped and white space squeezed.
(define (header-text p)
  (define lines (file->lines p))
  (define header
    (let loop ([ls (if (pair? lines) (cdr lines) '())] [acc '()])
      (if (and (pair? ls) (regexp-match? #rx"^[ \t]*;" (car ls)))
          (loop (cdr ls) (cons (regexp-replace #rx"^[ \t]*;+[ \t]*" (car ls) "") acc))
          (reverse acc))))
  (regexp-replace* #px"\\s+" (string-join header " ") " "))

;; `exact?`: only the words "Pure (no GUI)", capital P, as the plan counts them.
(define (pure-header? p #:exact? [exact? #f])
  (regexp-match? (if exact? #rx"Pure \\(no GUI\\)" #px"(?i:pure \\(no gui)")
                 (header-text p)))

;; The modules whose header says it, as paths relative to the checkout.
(define (pure-labelled #:exact? [exact? #f])
  (for/list ([p (in-list (source-files))]
             #:when (and (regexp-match? #rx"^rackmac/" (relative-to-root p)) (pure-header? p #:exact? exact?)))
    (relative-to-root p)))

;; GUI-free modules that the labelled ones require but that carry no label themselves. They are the
;; pure core in fact (each requires nothing above it, and the lint checks that), so they sit in this
;; layer; naming them keeps their edges out of the allow-list. A header comment on each would make the
;; list unnecessary. A name here that no longer exists is ignored.
(define pure-support
  '("rackmac/hook.rkt" "rackmac/platform.rkt" "rackmac/definition-site.rkt" "rackmac/version.rkt"
    "rackmac/store.rkt" "rackmac/patch.rkt" "rackmac/settings/grammar.rkt" "rackmac/settings/shape.rkt"
    "rackmac/keymap/shape.rkt" "rackmac/document.rkt" "rackmac/document-view.rkt"
    "rackmac/ui/layout.rkt"
    "rackmac/table/ops.rkt"))

;; ---------------------------------------------------------------------------------------------
;; The table

(struct layer (name rank doc) #:transparent)

(define layers
  (list (layer 'text     0 "rally/rally-text/ and text-lib.rkt: no GUI, no draw, nothing of the app")
        (layer 'models   1 "rackmac-flow/, rackmac-slides/: the shared document models; the same rule as text")
        (layer 'libs     2 "rackmac-markdown/, rackmac-mdslides/, rackmac-docx/, rackmac-sheets/, rackmac-pptx/, rackmac-odf/, rackmac-rtf/, rackmac-compound/, rackmac-old-office/, rackmac-iwork/, rackmac-docling/, rackmac-mail/, rackmac-pdf/, rackmac-svg/, rackmac-code/, rackmac-llm/, rackmac-lens/, rackmac-kernel/ and their shims: same rule, may use text and models")
        (layer 'pure     3 "the modules headed \"Pure (no GUI)\", and the GUI-free ones they require")
        (layer 'engine   4 "text-engine/ without its formats, ui/gfx.rkt, ui/tokens.rkt, theme.rkt, ui/icons.rkt, ui/controls/, rally/, host.rkt")
        (layer 'shell    5 "editor, buffer, registries (menus, toolbar), Comments, headings, the picker, input: what formats and features register into or use")
        (layer 'formats  6 "one file format each: Markdown, Docling, Word, tables and CSV, code, the style sheet")
        (layer 'features 7 "everything else, including api.rkt, lang/*, the Languages and app.rkt")
        (layer 'ext      8 "rackmac/ext/: any core module but the private list, its own folder, another extension's api.rkt")
        (layer 'elements 9 "rackmac-elements/: what a part may draw with; the kernel and Rally")
        (layer 'parts    10 "rackmac-parts/: the parts that come with Rackmac")
        (layer 'window   11 "rackmac-shell/: the window, and what is not a part yet")))

(define (rank-of name)
  (layer-rank (findf (lambda (l) (eq? (layer-name l) name)) layers)))

;; Modules of the shell: the editor's state and the registries a feature adds to. Names only for
;; what the code shows the formats and the engine's callers lean on.
(define shell-modules
  '("rackmac/editor.rkt" "rackmac/buffer.rkt" "rackmac/buffer-caret.rkt" "rackmac/buffer-api.rkt"
    "rackmac/extension-marks.rkt" "rackmac/modes.rkt" "rackmac/document-kind.rkt" "rackmac/status.rkt"
    "rackmac/toolbar.rkt" "rackmac/input.rkt"
    "rackmac/menu-registry.rkt"
    ;; the Comments model and the headings capability: services the formats register into (SEAMS)
    "rackmac/annotations.rkt" "rackmac/headings.rkt"
    ;; the picker, the one modal chooser a format may open (docx-banner's Show Details), and what it is made of:
    ;; it requires nothing above the shell (the controls are engine, editor.rkt is shell)
    "rackmac/picker.rkt" "rackmac/fuzzy.rkt" "rackmac/projection.rkt" "rackmac/ui/projection-copy.rkt"))

;; text-engine/ files that are a file format, not the engine. MOVE (wave 5) took docling-*, csv-structure and
;; code-* out (to rackmac/, rackmac/table/ and rackmac/code/); the pattern keeps them out. The md-engine-*
;; files left with Markdown's move (ext/markdown/).
(define engine-format-rx
  #rx"^rackmac/text-engine/(md-engine-[^/]*|docling-[^/]*|csv-structure|code-[^/]*)[.]rkt$")
(define (engine-format? rel) (regexp-match? engine-format-rx rel))

;; Why a module is in the wrong directory, or #f. A file format's code in text-engine/ is not engine.
;; It keeps the engine's layer for the edge rule (it is where it is) until it moves.
(define (misplaced rel)
  (and (engine-format? rel)
       "file-format code in text-engine/ (the engine holds no format)"))

;; The editor's faces and size (theme.rkt) and the icons the controls draw (ui/icons.rkt) sit in the engine
;; layer with the drawing layer they are made of: each requires nothing above ui/tokens.rkt, rally/gfx.rkt and
;; ui/layout.rkt. The text engine reads the faces and the size, and the own-drawn controls (ui/controls/)
;; read the faces and the icons; a format's banner may use the controls
;; (SEAMS, wave 5).
(define engine-chrome '("rackmac/theme.rkt" "rackmac/ui/icons.rkt"))

;; The text package, and rally/text, its public module, with what that requires.
(define (rally-text? rel) (regexp-match? #rx"^rally/(rally-text/|text[.]rkt$|text-lib[.]rkt$)" rel))

;; The layer a module belongs to, by its path relative to the checkout (a string). The first rule that
;; matches decides; a module nothing matches is a feature.
(define (layer-of rel)
  (cond
    [(rally-text? rel) 'text]   ; before rally/ below
    [(equal? rel "rackmac/text-lib.rkt") 'text]
    [(regexp-match? #rx"^rackmac-(flow|slides)/" rel) 'models]
    [(regexp-match? #rx"^rackmac-(markdown|mdslides|docx|sheets|pptx|odf|rtf|compound|old-office|iwork|docling|mail|pdf|svg|code|lens|kernel)/" rel) 'libs]
    [(regexp-match? #rx"^rackmac-elements/" rel) 'elements]
    [(regexp-match? #rx"^rackmac-parts/" rel) 'parts]
    [(regexp-match? #rx"^rackmac-shell/" rel) 'window]
    [(regexp-match? #rx"^rackmac/text-engine/" rel) 'engine]   ; format files too: see `misplaced`
    [(member rel '("rackmac/ui/tokens.rkt")) 'engine]
    [(member rel engine-chrome) 'engine]
    [(regexp-match? #rx"^rackmac/ui/controls/" rel) 'engine]
    ;; the widget toolkit, a library of its own that requires nothing of the app: drawn controls, with the engine
    [(regexp-match? #rx"^rally/" rel) 'engine]
    ;; Rally's host services (clipboard, timers, the OS's dialogs) as the core names them: it requires
    ;; nothing but rally/, so the engine and everything above may use it
    [(equal? rel "rackmac/host.rkt") 'engine]
    [(or (member rel pure-support) (member rel (labelled-set))) 'pure]
    [(member rel shell-modules) 'shell]
    [(regexp-match? #rx"^rackmac/(md-[^/]*|docling[^/]*|docx-[^/]*|table[^/]*|code|strike|doc-style)([.]rkt|/.*)$" rel) 'formats]
    [(regexp-match? #rx"^rackmac/ext/" rel) 'ext]
    [else 'features]))

(define labelled-cache #f)
(define (labelled-set)
  (unless labelled-cache (set! labelled-cache (pure-labelled)))
  labelled-cache)

;; Rule 1 of the fast path (the old fast-path plan §2), public by default: an extension may require any
;; module of rackmac/ outside ext/ and the sibling libraries, except these, which are private to the app (eval.rkt's
;; `private-modules` is the same list). One entry a line.
(define private-modules
  '("rackmac/main.rkt"
    "rackmac/app.rkt"
    "rackmac/eval.rkt"
    "rackmac/smoke.rkt"
    "rackmac/no-front.rkt"
    "rackmac/builtin-extensions.rkt"))
(define (private-module? rel) (and (member rel private-modules) #t))
(define (public-module? rel)
  (and (regexp-match? #rx"^(rackmac|rackmac-markdown|rackmac-docx|rackmac-lens|rackmac-flow|rally)/" rel)
       (not (regexp-match? #rx"^rackmac/ext/" rel))
       (not (private-module? rel))))
;; The extension a module under rackmac/ext/ belongs to ("tags" for ext/tags.rkt, "text-tools" for
;; ext/text-tools/x.rkt), or #f.
(define (extension-of rel)
  (define m (regexp-match #rx"^rackmac/ext/([^/]+?)(?:[.]rkt)?(?:/|$)" rel))
  (and m (cadr m)))
(define (extension-api? rel) (regexp-match? #rx"^rackmac/ext/[^/]+/api[.]rkt$" rel))


;; ---------------------------------------------------------------------------------------------
;; The rule

;; Why a require from `from` to `to` (both paths relative to the checkout) is out of bounds, or #f when
;; it is fine. A text string says which rule it breaks.
(define (edge-rule from to)
  (define lf (layer-of from))
  (define lt (layer-of to))
  (cond
    [(eq? lf 'ext)
     (cond
       [(regexp-match? #rx"^rackmac-kernel/" to) "an extension of the old core does not use the new kernel (docs/DEVELOPMENT.md)"]
       [(private-module? to) "an extension may not require a module private to the app (main, app, eval, smoke, no-front, builtin-extensions)"]
       [(not (eq? lt 'ext)) #f]                                                   ; rule 1: the rest of the core is public
       [(equal? (extension-of from) (extension-of to)) #f]                         ; its own folder's modules
       [(extension-api? to) #f]                                                    ; rule 4: another extension's api.rkt
       [else "an extension may require another extension only through its api.rkt"])]
    [(eq? lt 'ext) "nothing requires a built-in extension"]
    [(and (regexp-match? #rx"^rackmac-kernel/" from) (not (regexp-match? #rx"^rackmac-kernel/" to)) (not (rally-text? to)))
     "the kernel requires nothing but rally-text"]
    [(and (regexp-match? #rx"^rackmac-kernel/" to) (regexp-match? #rx"^rackmac/" from))
     "the old core does not use the new kernel: no adapter is written (docs/DEVELOPMENT.md)"]
    [(and (eq? lf 'engine) (engine-format? to) (not (engine-format? from)))
     "the engine core requires file-format code that sits in text-engine/"]
    [(> (rank-of lt) (rank-of lf))
     (format "~a (layer ~a) requires ~a (layer ~a), which is higher" from lf to lt)]
    [(and (eq? lf 'text) (not (eq? lt 'text)))
     "rally-text requires nothing of the app, nor of the rest of Rally"]
    [(and (regexp-match? #rx"^rally/" from) (not (regexp-match? #rx"^rally/" to)))
     "rally, the widget toolkit, requires nothing of the app (only itself)"]
    [(and (eq? lf 'models) (not (memq lt '(text models))))
     "a shared model requires nothing but rally-text and other models"]
    [else #f]))

(define (edge-allowed? from to) (not (edge-rule from to)))

;; Why an extension's require of a core module's submodule `sub` is out of bounds, or #f: for-loader and for-tests
;; are the loader's and the tests' seams (eval.rkt's check-require! refuses them at load too).
(define (submodule-rule from to sub)
  (and (eq? (layer-of from) 'ext) (not (eq? (layer-of to) 'ext)) (memq sub '(for-loader for-tests))
       (format "an extension may not require the ~a submodule of a core module" sub)))

;; The submodules of checkout files that the module at `p` names: (list path sub ...).
(define (submodule-requires p0)
  (define p (simple-form-path p0))
  (define code (parameterize ([current-namespace (or walker-namespace (make-base-namespace))]
                              [read-accept-reader #t] [read-accept-lang #t])
                 (get-module-code p)))
  (define dir (let-values ([(d n x) (split-path p)]) d))
  (remove-duplicates
   (for*/list ([phase+mpis (in-list (module-compiled-imports code))]
               [mpi (in-list (cdr phase+mpis))]
               [name (in-value (let-values ([(name base) (module-path-index-split mpi)]) name))]
               #:when (and (pair? name) (eq? (car name) 'submod) (not (member (cadr name) '("." ".."))))
               [to (in-value (resolve-require (cadr name) dir))]
               #:when (path? to)
               [sub (in-list (cddr name))])
     (list to sub))))

;; Every violation of the table today: (list from to reason). `to` is a relative path for a bad require
;; and the symbol 'placement for a module in the wrong directory. Sorted.
(define (violations)
  (define found
    (append
     (for*/list ([p (in-list (source-files))]
                 [from (in-value (relative-to-root p))]
                 [r (in-list (module-requires p))]
                 #:when (checkout-file? r)
                 [to (in-value (relative-to-root r))]
                 [why (in-value (edge-rule from to))]
                 #:when why)
       (list from to why))
     (for*/list ([p (in-list (source-files))]
                 [from (in-value (relative-to-root p))]
                 #:when (eq? (layer-of from) 'ext)
                 [r+sub (in-list (submodule-requires p))]
                 #:when (checkout-file? (car r+sub))
                 [to (in-value (relative-to-root (car r+sub)))]
                 [why (in-value (submodule-rule from to (cadr r+sub)))]
                 #:when why)
       (list from to why))
     (for*/list ([p (in-list (source-files))]
                 [from (in-value (relative-to-root p))]
                 [why (in-value (misplaced from))]
                 #:when why)
       (list from 'placement why))))
  (sort found string<? #:key (lambda (v) (format "~a ~a" (car v) (cadr v)))))

;; ---------------------------------------------------------------------------------------------
;; GUI reach

;; The modules a require chain from `p` goes through to a GUI or drawing library, as relative paths
;; ending with the library's name, or #f when no chain through this checkout's modules reaches one.
;; Shortest chain first (breadth first). A library outside the checkout is not entered.
(define (gui-chain p)
  (define start (simple-form-path p))
  (let loop ([queue (list (list start))] [seen (hash start #t)])
    (cond
      [(null? queue) #f]
      [else
       (define chain (car queue))
       (define reqs (module-requires (car chain)))
       (define hit (findf gui-library? reqs))
       (cond
         [hit (append (map relative-to-root (reverse chain)) (list hit))]
         [else
          (define next (for/list ([r (in-list reqs)]
                                  #:when (and (checkout-file? r) (not (hash-ref seen r #f))))
                         r))
          (loop (append (cdr queue) (for/list ([r (in-list next)]) (cons r chain)))
                (for/fold ([s seen]) ([r (in-list next)]) (hash-set s r #t)))])])))
