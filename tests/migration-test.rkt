#lang racket/base
;; The fast path's checks, F1-F10 (docs/FAST-PATH-PLAN-2026-12-19.md §1; F9 and F10: decisions §10), and rule 6's grep: the migration is done
;; when every number below is at its target. Each is a ratchet: it may only fall. A Feature moves lane lowers its
;; numbers HERE, in `ratchets`, one number a check, in the commit that lowers the count; a conflict between two lanes
;; is two numbers: take the lower, then run this test.
;;
;; Where things are: the extension map and F8's core list are tools/extension-map.rkt (one place, also read by
;; tools/api-backlog.rkt); the F5 and F6 exception lists are below. F4 is smoke.rkt's core-alone check (run by
;; tools/build-mac-app.rkt --smoke and by F5's runs here). F4's target: with no built-in loaded the window still
;; closes and the app quits (decisions §9: the quit sequence becomes a core function, Base's lane); not checked yet.
(require "no-front.rkt")   ; first: GUI tests must never take keyboard focus
(require "isolated-home.rkt")   ; second: before any ../rackmac module reads a setting
(require rackunit compiler/find-exe racket/file racket/list racket/string racket/path racket/port racket/system racket/runtime-path
         "../tools/extension-map.rkt"
         (only-in "../tools/layers.rkt" module-requires checkout-file? relative-to-root violations extension-of)
         "../rackmac/eval.rkt" "../rackmac/owner.rkt" "../rackmac/builtin-extensions.rkt"
         (only-in "../rackmac/hook.rkt" hook-entry-count launch-points)
         (only-in (submod "../rackmac/hook.rkt" for-tests) run-launch-handlers-of)
         (only-in "../rackmac/command.rkt" all-commands)
         (only-in "../rackmac/keymap.rkt" keymap-bindings global-keymap)
         (only-in "../rackmac/mode.rkt" all-modes)
         (only-in "../rackmac/panel.rkt" all-panels)
         (only-in "../rackmac/settings.rkt" all-settings)
         (only-in "../rackmac/status.rkt" status-segments)
         (only-in "../rackmac/toolbar.rkt" toolbar-items)
         (only-in "../rackmac/context-menu.rkt" context-items)
         (only-in "../rackmac/menu-registry.rkt" submenu-specs group-scope-keys))

;; ---- the ratchets: one number a check; they only fall ----------------------------------------------------------
(define ratchets
  (hash 'F1-modules            0  ; modules the map moves that are still outside ext/ (target 0); + md-spell-mask.rkt, Markdown's (Spelling's cut; lead fp3's yes); + md-structure.rkt (Markdown out of the core part 1, the provider leaves the engine; coordinator's yes); both fall at Markdown's move; +1 library/heading-keywords.rkt, the keyword setting out of Markdown, until Library's move, where it falls back (lead fp3's yes, 2026-12-20); Docling's cut: + its nine libraries (docling/*, table/docling.rkt) from F8's list, Word's cut: + docx-lib.rkt, until their moves; Docling moved: -20 (its 11 modules and the nine libraries); - 2, Templates' move (templates.rkt, insert-date.rkt); Find moved: -3; Spelling moved: -6; Word moved: -10 (its 9 modules and docx-lib.rkt); - 23, Library's move (its 23 files, library/heading-keywords.rkt's +1 among them, back down as promised); train e measured 30; + code-languages-api.rkt, Code languages' door made where its files sit (its cut; lead fp3's yes): falls at its move; Code languages moved: -6 (colorers, colors, worker, highlight, lang-code-engine and the door); - 17, Markdown's move (its map row's 17 modules: md-fold, md-format, md-links-open, md-lists, md-tables, md-toolbar, md-view-commands, md-view, outline-structure, lang-markdown-engine, md-spell-mask, md-structure and the five md-engine-*); Base moved: -8 (its eight files, now in ext/base/)
        'F2-requires           0  ; requires from a core module into a feature still in the core, or into ext/ (target 0); Code languages' cut: api.rkt no longer requires code/colorers.rkt: -1
        'F3-requires           0  ; app.rkt's requires of modules the map moves (target 0); + ENGINE-CUT 5c's add-only wiki-ui line (old lead fp's answer (a)); Tables and Comments moved (first merge 2026-12-20): -3; Docling moved: -1 (lang-docling.rkt); Templates' move: -2; Find moved (app.rkt's find-bar line): -1; Spelling moved (app.rkt's spell.rkt line): -1; Word moved: -1 (lang-docx.rkt); Library's move: - 12 (app.rkt's requires of Library's files, the wiki-ui line among them); train e measured 19; Code languages moved: -1 (lang-code-engine.rkt); - 10, Markdown's move (app.rkt's requires of md-view, md-view-commands, md-links-open, md-format, md-lists, md-toolbar, outline-structure, md-fold, md-tables, lang-markdown-engine); Base moved: -8 (app.rkt's requires of Base's files)
        'F3-launch-calls       0  ; app.rkt's direct launch calls, `launch-calls` below (target 0); Spelling's cut: -1; Session and file changes: -5; Library's cut: -3; Base cut 2: -2; Library's move: - 1 (maybe-skip-start-screen! is a function on 'launch-documents-opened); train e measured 1; - 1, Markdown's move (enable-markdown-view-memory! is a function on 'launch-enable)
        'F7-violations         0  ; the layer lint's ext rule and rule 4's load-order check (target 0)
        'F8-modules          118  ; modules outside ext/ named in core-modules (final at Closing: 127, decisions §10); - 9, the controls and the drawing layer moved into canopy/ (2026-12-20: gfx.rkt and ui/controls' control, look, simple, list, text-field, field-model, group, text-block); train 2026-12-19, measured: base v3 (GATE p2 ce94b15) + ENGINE-CUT's six (5 + link-openers), lang-engines gone; + the Library lane's two approved core modules, smoke-registry.rkt and quick-open.rkt (lead fp2); + text-engine/dirty-regions.rkt: generic dirty-range helper shared by spell marks and code colors (Writing tools; lead fp2's yes); + recovery.rkt and recovery-worker.rkt (crash recovery stays core, decisions §10); + inline-format.rkt (Document kinds lane); + loader-info.rkt (Base cut 1) and saving.rkt (quit without commands.rkt): the one F8 raise allowed (coordinator, 2026-12-20), back down at Base's move; - recovery-worker.rkt, a test driver, to tests/ (decisions §7, loader item 4); - Docling's nine libraries and docx-lib.rkt (Parser ruling); - markdown-lib.rkt and the document-headings.rkt forwarder, deleted (Markdown part 2); train e measured 135; - 6, Markdown's move (markdown-api.rkt, md-doc.rkt, md-heading-state.rkt, md-outline.rkt, md-table-model.rkt to ext/markdown/; the md-links.rkt forwarder deleted); table moves: -2 (table/delimited.rkt to Tables, table/markdown.rkt to Markdown)
        'F8-lines          19568  ; - 1,346 net, the controls and the drawing layer moved into canopy/ (2026-12-20), less the core's share of inline input-method composition (text-field.rkt's and view.rkt's drawing of it, +81) and ui/controls/main.rkt's theme; their lines (final at Closing: 20,914, decisions §10); train 2026-12-19 measured (+66 over the lanes' sum: GATE p2's core growth after bfe5f0f — launch re-run, one-shot owner records, the real-home guard); + 20 ENGINE-CUT part 2 (commits 5, 5b, 5c); base v2 with ENGINE-CUT commit 6; + the Library lane's two approved modules (76 lines) and frame.rkt's slot undo, smoke.rkt's registry run; + 25, text-engine/dirty-regions.rkt; + recovery.rkt and recovery-worker.rkt; + inline-format.rkt, measured at the first merge (2026-12-20); - 3, Library's cut moved its three enables out of app.rkt; + loader-info.rkt (Base cut 1) and saving.rkt (quit without commands.rkt): the one F8 raise allowed (coordinator, 2026-12-20), back down at Base's move; - 54, recovery-worker.rkt to tests/; + 11, eval.rkt's test-builtin-root for the three-extension test (inside a net fall); - 245, Markdown out of the core part 1; train c measured 24691 (lead fp3, 2026-12-20); - 2,560, Docling's nine libraries leave the list (its cut); - 19, docx-lib.rkt (Word's cut); - 1, app.rkt's lang-docling.rkt line (Docling moved); - 2, Templates' move (app.rkt's two requires); + 6, eval.rkt's submodule check (Loader (d)); train d measured; - 1, Find's move (app.rkt's find-bar line); - 1, Spelling's move (app.rkt's spell.rkt line); - 1, app.rkt's lang-docx.rkt line (Word moved); - 2, Word's page setting out of doc-style.rkt (a page registry in its place; hardening item 5); Markdown part 2 measured 24655; - 2, eval.rkt's markdown-api pre-attach (Markdown's cut); - 12, Library's move: app.rkt - 13 (its Library requires and the skip call), smoke.rkt + 1 (Getting Started only when Library is wanted; the lead's +2, measured +1); train e measured 22060; + 13, eval.rkt declares an extension's own embedded module on its first run-time load (the spell-mac fix for train e; lead fp3's yes, 2026-12-20, as eval.rkt's owner); - 27, Code languages' cut (api.rkt's colorer wrappers, racket-mode out of modes.rkt); Code languages moved: -1 (app.rkt's lang-code-engine require line); - 568, Markdown's move: the six modules off the list (markdown-api 159, md-doc 38, md-heading-state 83, md-links 5, md-outline 56, md-table-model 216) and app.rkt - 11 (ten requires and the view-memory call); Base's move: -5, back down at Base's move: 21,472 < 24,833 (saving.rkt and loader-info.rkt stay core); + 2, editor.rkt's RACKMAC_TEST guard against an unregistered mode in new-buffer! (lead fp3, coordinator's yes to the guard); guard, known-mode? and recovery's fallback (editor.rkt, recovery.rkt): +8 (21,472 to 21,480); table moves: -566 (delimited.rkt -324, markdown.rkt -189, formats.rkt's three delimited formats and the pipe-table format out -53)
        'F9-requires           0  ; requires from outside ext/ into a format library: rackmac-markdown/, rackmac-docx/, docling/*, table/docling.rkt, the two gateways (markdown-lib.rkt, docx-lib.rkt) or a module the map gives Markdown, Word, Docling or Tables (target 0; decisions §10); train c measured 26: + library/heading-keywords.rkt and library/index.rkt -> rackmac-markdown/ast.rkt (the Library pushes the keyword list into the library; both leave at Library's move); - 2, Docling's cut: table/formats.rkt no longer requires table/docling.rkt or docling/json.rkt; - 1, Docling moved: app.rkt -> lang-docling.rkt; - 1, Word moved: app.rkt -> lang-docx.rkt; Markdown part 2: 26 -> 25 (smoke.rkt's check, the document-headings forwarder; index-facts.rkt takes the library's main.rkt and headings.rkt by path, one line, lead fp3's yes); - 3, Library's move: library/heading-keywords.rkt and library/index.rkt -> rackmac-markdown/ast.rkt, library/index-facts.rkt -> markdown-lib.rkt (all three now ext/library's); train e measured 17; - 17, Markdown's move: app.rkt's ten requires of Markdown's modules, markdown-api.rkt -> rackmac-markdown/main.rkt and links.rkt, md-doc.rkt, md-heading-state.rkt, md-outline.rkt and md-table-model.rkt -> rackmac-markdown/main.rkt, md-links.rkt -> rackmac-markdown/links.rkt
        ;; F10 is no longer a count here: `f10-recorded` below lists each (file, name) with its count and hardening item;
        ;; train c measured 42; Code languages' cut: -1; 41 at 9c41ebe; - 10, Closing: core operation words, not feature
        ;; names (f10-not-feature, with reasons): 31 recorded (decisions §10, hardening items 1, 7 and 11)
        'rule-6                0)) ; test and tool files that require an ext/ module statically and also call the loader (target 0)

;; F5 and F6: extensions that do not pass, each with the reason. Both are empty at Closing, and the check below holds
;; them there: a hardening session that needs an entry adds it with its reason and, with the lead's yes, drops that
;; list's check in the same commit, to put back when the entry goes.
(define f5-exceptions '())
(define f6-exceptions '())
(test-case "F5 and F6: the exception lists are empty"
  (check-equal? f5-exceptions '() "F5 leaves out no built-in: fix it, do not list it")
  (check-equal? f6-exceptions '() "F6 leaves out no built-in: fix it, do not list it"))

;; F3: the direct launch calls app.rkt made; each goes when its feature moves (its handler on a launch point). A name stays
;; here after its call is gone (enable-clipboard-history! now), so a call put back is counted.
(define launch-calls
  '("enable-recent-tracking!" "enable-markdown-view-memory!"
    "enable-clipboard-history!" "enable-spell-checking!" "enable-library-watching!"
    "enable-library-index!" "maybe-skip-start-screen!"))

(define-runtime-path root "..")
(define rackmac-dir (simplify-path (build-path root "rackmac")))
(define (ratchet k) (hash-ref ratchets k))
(define (rel-of p) (path->string (find-relative-path rackmac-dir (simplify-path p))))  ; "md-fold.rkt"

;; Every module under rackmac/ outside ext/, relative to rackmac/.
(define outside-ext
  (sort (for/list ([p (in-directory rackmac-dir (lambda (d) (not (member (path->string (file-name-from-path d))
                                                                         '("compiled" "ext")))))]
                   #:when (regexp-match? #rx"[.]rkt$" (path->string p)))
          (rel-of p))
        string<?))
(define (moving? rel) (let ([d (module-destination rel)]) (and d (not (eq? d 'core)))))
(define (in-ext? p) (regexp-match? #rx"^ext/" (rel-of p)))
(define (inside-rackmac? p) (not (regexp-match? #rx"^[.][.]" (rel-of p))))

(define (report name n) (printf "migration: ~a = ~a (ratchet ~a)\n" name n (ratchet name)))
(define (check-ratchet name n)
  (report name n)
  (check-true (<= n (ratchet name))
              (format "~a is ~a, above its ratchet ~a: a move may not raise it" name n (ratchet name)))
  (when (< n (ratchet name))
    (printf "migration: ~a fell to ~a: lower its ratchet in tests/migration-test.rkt\n" name n)))

;; ---- F8 and the map: every module outside ext/ is in exactly one list --------------------------------------------
(test-case "F8: every module outside ext/ is named, in the core list or in the extension map"
  (define unnamed (filter (lambda (r) (not (module-destination r))) outside-ext))
  (check-equal? unnamed '()
                "a new core module needs a line in tools/extension-map.rkt's core-modules (or a row in extension-map)")
  (define both (filter (lambda (r) (and (member r core-modules) (assoc r (moving-modules)))) outside-ext))
  (check-equal? both '() "a module is in the core list or the map, not both")
  (define gone (filter (lambda (r) (not (member r outside-ext))) core-modules))
  (check-equal? gone '() "a core module that no longer exists has its line deleted"))

(test-case "F8: the core's size"
  (define core (filter (lambda (r) (member r core-modules)) outside-ext))
  (check-ratchet 'F8-modules (length core))
  (check-ratchet 'F8-lines (for/sum ([r (in-list core)]) (length (file->lines (build-path rackmac-dir r))))))

;; ---- F1 -------------------------------------------------------------------------------------------------------------
(test-case "F1: feature modules still outside ext/"
  (check-ratchet 'F1-modules (length (filter moving? outside-ext))))

;; ---- F2, F3: requires into features ---------------------------------------------------------------------------------
(define (requires-of rel)
  (for/list ([r (in-list (module-requires (build-path rackmac-dir rel)))]
             #:when (and (path? r) (checkout-file? r) (inside-rackmac? r)))
    r))
(define (feature-target? p) (or (in-ext? p) (moving? (rel-of p))))

(test-case "F2: requires from the core into a feature (app.rkt is F3's)"
  (define edges
    (for*/list ([rel (in-list outside-ext)]
                #:when (and (member rel core-modules) (not (equal? rel "app.rkt")))
                [to (in-list (requires-of rel))]
                #:when (feature-target? to))
      (list rel (rel-of to))))
  (for ([e (in-list edges)]) (printf "migration: F2 edge ~a -> ~a\n" (car e) (cadr e)))
  (check-ratchet 'F2-requires (length edges)))

(test-case "F3: app.rkt's requires of features and its direct launch calls"
  (check-ratchet 'F3-requires (length (filter feature-target? (requires-of "app.rkt"))))
  (define text (file->string (build-path rackmac-dir "app.rkt")))
  (check-ratchet 'F3-launch-calls
                 (for/sum ([c (in-list launch-calls)])
                   (length (regexp-match-positions* (regexp (string-append "[(]" (regexp-quote c) "[ )]")) text)))))

;; ---- F7: the lint's ext rule, and rule 4's order ---------------------------------------------------------------------
(define builtins-in-order (scan-extensions (build-path rackmac-dir "ext")))   ; (name rel priority essential?)
(define (rank name) (index-where builtins-in-order (lambda (b) (equal? (car b) name))))

;; The built-ins whose modules `b`'s modules require (another extension's api.rkt, rule 4), lowest load order first:
;; F7's order check and F6 both use it. Several owners are one list (Publishing: Library and Code languages); an owner
;; with no load order (F7 reports it) sorts last. One level: no owner has an owner of its own yet.
(define (owners-of b)
  (define os
    (remove-duplicates
     (for*/list ([p (in-directory (path-only (build-path rackmac-dir (cadr b))))]
                 #:when (and (regexp-match? #rx"[.]rkt$" (path->string p))
                             (equal? (extension-of (relative-to-root p)) (car b)))
                 [to (in-list (module-requires p))]
                 #:when (and (path? to) (checkout-file? to))
                 [owner (in-value (extension-of (relative-to-root to)))]
                 #:when (and owner (not (equal? owner (car b)))))
       owner)))
  (sort os < #:key (lambda (o) (or (rank o) +inf.0))))

(test-case "F7: an extension requires public core modules, its own folder, another extension's api.rkt only; and loads after it"
  (define ext-violations
    (filter (lambda (v) (regexp-match? #rx"^rackmac/ext/" (car v))) (violations)))
  (for ([v (in-list ext-violations)]) (printf "migration: F7 ~a -> ~a: ~a\n" (car v) (cadr v) (caddr v)))
  ;; rule 4: a depended-on built-in has the lower load order (essential first, then priority, then name)
  (define order-violations
    (for*/list ([b (in-list builtins-in-order)]
                [owner (in-list (owners-of b))]
                #:unless (and (rank owner) (< (rank owner) (rank (car b)))))
      (list (car b) owner)))
  (for ([v (in-list (remove-duplicates order-violations))])
    (printf "migration: F7 ~a requires ~a's api.rkt but does not load after it (give ~a the lower load-order priority)\n"
            (car v) (cadr v) (cadr v)))
  (check-ratchet 'F7-violations (+ (length ext-violations) (length (remove-duplicates order-violations)))))

;; ---- F9: no module outside ext/ requires a format library --------------------------------------------------------
;; A format's own modules (the targets below) may require each other: F9 counts what reaches a format from the rest.
(define format-extensions '("markdown" "word" "docling" "tables"))
(define (format-target? to)
  (cond
    [(symbol? to) (memq to '(rackmac-markdown rackmac-docx))]
    [(string? to) (regexp-match? #rx"^rackmac-(markdown|docx)(/|$)" to)]
    [(not (checkout-file? to)) #f]
    [(regexp-match? #rx"^rackmac-(markdown|docx)/" (relative-to-root to)) #t]
    [(not (inside-rackmac? to)) #f]
    [else (format-module? (rel-of to))]))
(define (format-module? rel)
  (or (regexp-match? #rx"^docling/" rel)
      (member rel '("table/docling.rkt" "docx-lib.rkt"))
      (member (module-destination rel) format-extensions)))

(test-case "F9: requires from outside ext/ into a format library"
  (define edges
    (for*/list ([rel (in-list outside-ext)]
                #:unless (format-module? rel)
                [to (in-list (module-requires (build-path rackmac-dir rel)))]
                #:when (format-target? to))
      (list rel (if (path? to) (relative-to-root to) to))))
  (for ([e (in-list edges)]) (printf "migration: F9 edge ~a -> ~a\n" (car e) (cadr e)))
  (check-ratchet 'F9-requires (length edges)))

;; ---- F10: the core names no feature ------------------------------------------------------------------------------
;; Counted from the source (what is practical, not proof): the names features declare -- (define-command (name ...)),
;; (define-setting name ...), (define-mode name ...) in a module the map moves or under ext/, and the hooks only
;; features run, (run-hook 'name ...) -- less any a core module declares or runs too; then every place a core module
;; (core-modules) spells one of them as 'name or "name", comments left out. A name built at run time, or passed in a
;; variable, is not seen.
(define (code-of p)   ; the text with ; comments removed (a ; inside a string is rare enough to ignore)
  (regexp-replace* #px"(?m:;[^\n]*$)" (file->string p) ""))
(define (declared text)   ; top-level forms only: an indented one is a macro's template (its `name`, `cmd`)
  (append (regexp-match* #px"(?m:^[(]define-command\\s+[(]?([^\\s()]+))" text #:match-select cadr)
          (regexp-match* #px"(?m:^[(]define-setting\\s+([^\\s()]+))" text #:match-select cadr)
          (regexp-match* #px"(?m:^[(]define-mode\\s+([^\\s()#]+))" text #:match-select cadr)))
;; Read by hand: the symbol is the same word but names no feature (file, name, what it is).
(define f10-not-feature
  '(("buffer-api.rkt" "replace" "a decoration kind") ("text-engine/layout.rkt" "replace" "a decoration kind")
    ("text-engine/caret-stops.rkt" "replace" "a decoration kind") ("text-engine/view.rkt" "replace" "a decoration kind")
    ("text-engine/view.rkt" "paste" "the user event of an edit") ("text-engine/document.rkt" "paste" "the user event of an edit")
    ("ui/controls/text-field.rkt" "paste" "the user event of an edit")
    ("ui/controls/field-model.rkt" "word-left" "a caret move") ("ui/controls/field-model.rkt" "word-right" "a caret move")
    ("ui/controls/text-field.rkt" "word-left" "a caret move") ("ui/controls/text-field.rkt" "word-right" "a caret move")
    ;; Closing (2026-12-20): read by hand, core operations (the core types, undoes and saves with every built-in left
    ;; out, decisions §10) spelled like a feature's command
    ("saving.rkt" "save" "an answer of the Save Changes dialog") ("saving.rkt" "copy" "an answer of the Save a Copy dialog")
    ("text-engine/document.rkt" "undo" "an edit operation (can-do-edit-operation?)")
    ("text-engine/document.rkt" "redo" "an edit operation (can-do-edit-operation?)")
    ("text-engine/document.rkt" "cut" "an edit operation, and the user event of an edit")
    ("text-engine/document.rkt" "copy" "an edit operation (can-do-edit-operation?)")
    ("text-engine/document.rkt" "select-all" "an edit operation (can-do-edit-operation?)")))
;; What is left at Closing (owner, decisions §11: the recorded places, each tied to an item of decisions §10's hardening
;; row; zero belongs to hardening). One entry per (file name count item): the test fails when a core module names a
;; feature in a place not listed, when a listed name's count differs (up: a new use; down: lower it here, on purpose),
;; and when a listed name is gone (take its entry off).
(define f10-recorded
  '(;; hardening 1, a document-kind registry: the core's per-kind questions name the kinds' Languages and settings
    ("document-kind.rkt" "prog-mode" 1 1) ("document-kind.rkt" "docling-mode" 1 1)
    ("document-kind.rkt" "table-mode" 1 1) ("document-kind.rkt" "docx-mode" 1 1)
    ("document-kind.rkt" "docling-show-labels" 2 1)
    ;; hardening 1: doc-style.rkt's heading-1..3 are Markdown's and Docling's role names (Word styles its own headings)
    ("doc-style.rkt" "heading-1" 1 1) ("doc-style.rkt" "heading-2" 1 1) ("doc-style.rkt" "heading-3" 1 1)
    ;; hardening 11: markdown-mode's key pairs, held in the core's modes.rkt; Markdown registers its keys
    ("modes.rkt" "table-enter" 1 11) ("modes.rkt" "table-tab" 1 11) ("modes.rkt" "table-shift-tab" 1 11)
    ("modes.rkt" "promote-heading" 1 11) ("modes.rkt" "demote-heading" 1 11)
    ("modes.rkt" "move-section-up" 1 11) ("modes.rkt" "move-section-down" 1 11)
    ;; hardening 7, the commands split: the core reaches Base's (or Library's) commands by name
    ("app.rkt" "about" 2 7) ("command.rkt" "command-palette" 1 7) ("frame.rkt" "new-note" 2 7)
    ("ui/settings-dialog.rkt" "customize-with-code" 2 7)
    ;; hardening 11: smoke.rkt's checks of features; each owner's smoke-registry check replaces them
    ("smoke.rkt" "open-getting-started" 2 11) ("smoke.rkt" "show-matters" 3 11)
    ("smoke.rkt" "hide-matters" 1 11) ("smoke.rkt" "change-case-upper" 2 11)))
(define (hooks-run text) (regexp-match* #px"[(]run-hook\\s+'([^\\s()]+)" text #:match-select cadr))
(define feature-files
  (append (for/list ([rel (in-list outside-ext)] #:when (moving? rel)) (build-path rackmac-dir rel))
          (for/list ([p (in-directory (build-path rackmac-dir "ext"))]
                     #:when (regexp-match? #rx"[.]rkt$" (path->string p)))
            p)))
(define core-files (for/list ([rel (in-list outside-ext)] #:when (member rel core-modules)) rel))
(define core-texts (for/list ([rel (in-list core-files)]) (cons rel (code-of (build-path rackmac-dir rel)))))
(define feature-names
  (let* ([texts (map code-of feature-files)]
         [core-own (append* (for/list ([t (in-list core-texts)]) (append (declared (cdr t)) (hooks-run (cdr t)))))])
    (remove-duplicates
     (for*/list ([t (in-list texts)] [n (in-list (append (declared t) (hooks-run t)))]
                 #:unless (member n core-own))
       n))))

(test-case "F10: places a core module names a feature's command, setting, Language or hook"
  (define hits
    (for*/list ([t (in-list core-texts)] [n (in-list feature-names)]
                #:unless (member (list (car t) n) (map (lambda (e) (list (car e) (cadr e))) f10-not-feature))
                [m (in-list (regexp-match-positions*
                             (pregexp (string-append "(?:'|\")" (regexp-quote n) "(?=[\\s()\"\\]]|$)")) (cdr t)))])
      (list (car t) n)))
  (for ([h (in-list (remove-duplicates hits))])
    (printf "migration: F10 ~a names ~a (~a)\n" (car h) (cadr h) (count (lambda (x) (equal? x h)) hits)))
  (define counts (for/fold ([h (hash)]) ([x (in-list hits)]) (hash-update h x add1 0)))
  (define recorded (for/hash ([e (in-list f10-recorded)]) (values (list (car e) (cadr e)) (caddr e))))
  (printf "migration: F10 = ~a places (recorded ~a)\n" (length hits) (apply + (hash-values recorded)))
  (for ([(k n) (in-hash counts)])
    (check-not-false (hash-ref recorded k #f)
                     (format "F10: ~a names the feature's ~a (~a), which is not in f10-recorded: name no feature in the core" (car k) (cadr k) n))
    (when (hash-ref recorded k #f)
      (check-equal? n (hash-ref recorded k)
                    (format "F10: ~a names ~a ~a times, f10-recorded says ~a: no new use; if it fell, lower the entry" (car k) (cadr k) n (hash-ref recorded k)))))
  (for ([(k n) (in-hash recorded)] #:unless (hash-ref counts k #f))
    (fail (format "F10: ~a no longer names ~a: take its entry off f10-recorded" (car k) (cadr k)))))

;; ---- rule 6: a test or tool requires an ext/ module statically, or loads it through the loader, never both --------
;; tools/ too (lead fp3, 2026-12-20): tools/window-render.rkt required ext/library/index.rkt and called load-init!, two
;; Library instances that only a render caught.
;; Read as s-expressions, not matched as text (lead fp3, 2026-12-20): a require nested in (only-in (submod ...)) is seen
;; (tests/text-api-test.rkt had one the old regex missed), and a string or comment that spells a require or a loader
;; call is not (WT2's and Library's probes built their require text with `format` to dodge the old regex).
;; The calls that load built-ins (load-extension! of a person's file loads none, so it is not one).
(define loader-calls '(load-builtin-extensions! with-builtin-extensions call-with-builtin-extensions load-init! reload-extension!))
;; The file's forms, as data (its #lang read as a module form). Quoted data is skipped by the walks below.
(define (file-forms p)
  (parameterize ([read-accept-reader #t] [read-accept-lang #t] [port-count-lines-enabled #t])
    (call-with-input-file p (lambda (in) (for/list ([f (in-port read in)]) f)))))
(define (walk-forms forms visit)
  (let loop ([x forms])
    (when (pair? x)
      (unless (memq (car x) '(quote quasiquote))
        (visit x)
        (let each ([y x]) (cond [(pair? y) (loop (car y)) (each (cdr y))]))))))
;; A require form naming ext/ (by path or as rackmac/ext/...), or tests/builtins.rkt, at any depth inside it.
(define (ext-spec? v)
  (cond [(string? v) (or (regexp-match? #rx"rackmac/ext/" v) (regexp-match? #rx"(^|/)builtins[.]rkt$" v))]
        [(symbol? v) (regexp-match? #rx"^rackmac/ext/" (symbol->string v))]
        [(pair? v) (or (ext-spec? (car v)) (ext-spec? (cdr v)))]
        [else #f]))
(define (rule-6-file? p)
  (define forms (file-forms p))
  (define static? #f)
  (define loads? #f)
  (walk-forms forms (lambda (x)
                      (when (and (eq? (car x) 'require) (ext-spec? (cdr x))) (set! static? #t))
                      (when (memq (car x) loader-calls) (set! loads? #t))))
  (and static? loads?))
(test-case "rule 6: no test or tool both requires an ext/ module statically and calls the loader"
  (define both
    (for*/list ([dir (in-list '("tests" "tools"))]
                [p (in-list (directory-list (build-path root dir) #:build? #t))]
                #:when (regexp-match? #rx"[.]rkt$" (path->string p))
                #:unless (member (path->string (file-name-from-path p)) '("migration-test.rkt" "with-builtin-extensions.rkt"))
                #:when (rule-6-file? p))
      (string-append dir "/" (path->string (file-name-from-path p)))))
  (for ([f (in-list both)]) (printf "migration: rule 6 ~a\n" f))
  (check-ratchet 'rule-6 (length both)))

;; ---- F6: unload and reload each built-in ---------------------------------------------------------------------------
;; Every registry an extension adds to, by size. (Not yet counted: view kinds and engine extensions, which have no
;; read-only count; text-engine/view-kinds.rkt and engine-extensions.rkt are ENGINE-CUT's.)
(define (registry-counts)
  (hash 'commands (length (all-commands)) 'keys (length (keymap-bindings global-keymap)) 'modes (length (all-modes))
        'panels (length (all-panels)) 'settings (length (all-settings)) 'status (length (status-segments))
        'toolbar (length (toolbar-items)) 'context-menu (length (context-items)) 'hooks (hook-entry-count)
        'submenus (length (submenu-specs)) 'menu-scopes (length (group-scope-keys))))
(define (named n) (findf (lambda (e) (equal? (extension-name e) n)) (loaded-extensions)))


(define (command-count e) (hash-ref (extension-counts e) 'command 0))

(test-case "F6: each built-in loads, runs its launch functions, unloads to the registries' counts, and loads again"
  (unload-all-extensions!)
  (for ([b (in-list builtins-in-order)] #:unless (assoc (car b) f6-exceptions))
    (define name (car b))
    ;; its owners first (Tags, Matters, Export, Publishing and Templates require Library's api.rkt), kept loaded through
    ;; its cycle: a dependent must unload cleanly from a live dependency
    (define owners (owners-of b))
    (define held (if (null? owners) '() (load-builtin-extensions! #:only owners)))
    (check-equal? (map extension-name held) owners (format "~a's owners load" name))
    (define owner-commands (map command-count held))
    ;; once first, so the core modules it uses for the first time are in (they are the app's, and stay: rule 2)
    (for-each unload-extension! (reverse (load-builtin-extensions! #:only (list name))))
    (define before (registry-counts))
    (define loaded (load-builtin-extensions! #:only (list name)))
    (check-equal? (map extension-name loaded) (list name) (format "~a loads alone" name))
    (for ([point (in-list launch-points)])
      (if (eq? point 'launch-documents-opened)
          (run-launch-handlers-of name point '())
          (run-launch-handlers-of name point)))
    (for-each unload-extension! (reverse loaded))
    (check-equal? (registry-counts) before (format "~a: the registries are back at their counts after unload" name))
    (check-true (andmap extension-loaded? held) (format "~a's owners are still loaded after it unloads" name))
    (check-equal? (map command-count held) owner-commands (format "~a's owners keep their commands" name))
    (define again (load-builtin-extensions! #:only (list name)))
    (check-equal? (map extension-name again) (list name) (format "~a loads again" name))
    (for-each unload-extension! (reverse again))
    (for-each unload-extension! (reverse held))))

;; ---- F5: leave each built-in out, and the app's smoke passes (F4 is the same smoke with none) ----------------------
;; One smoke run of the real app per built-in, in a fresh process (RACKMAC_SMOKE=1, the window never shown).
(define (smoke-with builtins)
  (define home (make-temporary-directory "rackmac-f5~a"))
  (display-to-file "#lang rackmac\n(define-command (f5-probe) (void))\n" (build-path home "init.rkt"))
  (define out (open-output-string))
  (define env (environment-variables-copy (current-environment-variables)))
  (for ([kv (list (cons #"RACKMAC_HOME" (path->bytes home)) (cons #"RACKMAC_SMOKE" #"1")
                  (cons #"RACKMAC_NO_FRONT" #"1") (cons #"RACKMAC_BUILTINS" (string->bytes/utf-8 builtins)))])
    (environment-variables-set! env (car kv) (cdr kv)))
  (define ok?
    (parameterize ([current-environment-variables env] [current-output-port out] [current-error-port out]
                   [current-directory root])
      (system* (find-exe) "-S" (path->string (simplify-path root)) "main.rkt")))
  (delete-directory/files home #:must-exist? #f)
  (define text (get-output-string out))
  (values (and ok? (regexp-match? #rx"(?m:^ok$)" text)) text))

(test-case "F4: the core alone (RACKMAC_BUILTINS=none) passes the smoke"
  (define-values (ok? text) (smoke-with "none"))
  (check-true ok? text))

(test-case "F5: with each built-in left out (and its dependents), the smoke passes"
  (for ([b (in-list builtins-in-order)] #:unless (assoc (car b) f5-exceptions))
    (define-values (ok? text) (smoke-with (string-append "-" (car b))))
    (check-true ok? (format "-~a:\n~a" (car b) text))))
