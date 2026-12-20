#lang racket/base
;; rackmac/text-api (TEXT-API; docs/TEXT-API-DESIGN.md): the text model's public library.
;;  1. Everything the feature modules take from text-lib.rkt is exported (BACKLOG's `uses-of`).
;;  2. An extension builds a decoration set and a state field from the module's names alone, loaded through eval.rkt,
;;     and the APP's state passes the extension's predicates (one instance).
;;  3. The contracts at the door refuse wrong arguments; the layer table calls it public; no clash with rackmac/api.
;;  4. `rackmac-text/` is refused from an extension, naming the door.
;;  5. (part 2) the view a state is shown in: see the end of the file.
;; The sorting of its exports (contract / struct name / value) is tests/api-contract-lint-test.rkt's.
(require "no-front.rkt")   ; first: GUI tests must never take keyboard focus
(require "isolated-home.rkt")
(require rackunit racket/class racket/file racket/list racket/string racket/runtime-path racket/path
         "../rackmac/command.rkt" "../rackmac/eval.rkt" "../rackmac/editor.rkt" "../rackmac/frame.rkt"
         "../rackmac/hook.rkt" "../rackmac/owner.rkt"
         (only-in "../rackmac/buffer-api.rkt" insert-text)
         (only-in "../rackmac/ext/markdown/lang-markdown-engine.rkt")
         (only-in (submod "../rackmac/eval.rkt" for-tests) embedded-prefix core-name library-of)
         (prefix-in t: "../rackmac/text-api.rkt")
         (only-in "../tools/api-backlog.rkt" uses-of use-nominal use-name feature-modules)
         (only-in "../tools/layers.rkt" public-module?)
         (only-in "../rackmac/ext/markdown/md-view.rkt" markdown-view) (only-in "../rackmac/ext/markdown/md-view-commands.rkt")
         (only-in "../rackmac/buffer-api.rkt" call-with-edit-group)
         (only-in "../rackmac/text-engine/engine-extensions.rkt" engine-extensions)
         (only-in "../rackmac/text-engine/note-view.rkt" note-view-transaction)
         (only-in "../rackmac/ext/markdown/md-engine-view.rkt" engine-markdown-view))

(define-runtime-path root "..")
(current-library-collection-paths (cons root (current-library-collection-paths)))

;; ---- 1. what the features take is exported -----------------------------------------------------------------------
(define api-file (build-path root "rackmac" "text-api.rkt"))
(define (exports-of file)
  (let-values ([(vars stxs) (parameterize ([current-namespace (make-base-namespace)]) (module-declared? file #t) (module->exports file))])
    (for*/hasheq ([l (in-list (list vars stxs))] [ph (in-list l)] [e (in-list (cdr ph))]) (values (car e) #t))))
(define exported (exports-of api-file))
(define api-main (build-path root "rackmac" "api.rkt"))
;; rackmac/api already exports these four, under contracts: a module requiring both would clash, so text-api leaves them out
(define left-to-api '(editor-state? editor-state-length transaction? state-field?))
;; Taken from text-lib.rkt directly, not through text-api: since GATE part 2 the feature modules are the extension map's
;; (tools/extension-map.rkt), which adds recovery.rkt and text-engine/spell-marks.rkt. The doors are frozen (plan §5) and
;; rule 1 lets an extension require text-lib.rkt by its own path.
(define taken-directly '(text-byte-length sel-range-empty?))
;; The features: the map's modules still outside ext/ (feature-modules) and the ones already moved into ext/, so a move
;; (Feature moves) does not hide what a feature takes from text-lib.rkt.
(define (moved-modules)
  (define ext (build-path root "rackmac" "ext"))
  (sort (for/list ([p (in-directory ext (lambda (d) (not (equal? (path->string (file-name-from-path d)) "compiled"))))]
                   #:when (regexp-match? #rx"[.]rkt$" (path->string p)))
          (path->string (find-relative-path (simplify-path root) (simplify-path p))))
        string<?))
(define (all-feature-modules) (append (feature-modules) (moved-modules)))

(test-case "every identifier a feature module takes from text-lib.rkt is exported"
  (define taken
    (remove-duplicates
     (for*/list ([m (in-list (all-feature-modules))]
                 [u (in-list (uses-of m))] #:when (equal? (use-nominal u) "rackmac/text-lib.rkt"))
       (use-name u))))
  (check-true (>= (length taken) 74) (format "BACKLOG lists ~a identifiers" (length taken)))
  (define api-names (exports-of api-main))
  (check-equal? (filter (lambda (n) (not (or (hash-ref exported n #f) (memq n left-to-api) (memq n taken-directly)))) taken) '())
  (for ([n (in-list left-to-api)])
    (check-true (hash-ref api-names n #f) (format "~a is on rackmac/api" n))
    (check-false (hash-ref exported n #f) (format "~a is not duplicated here" n))))

(test-case "nothing is exported beyond the list but the predicates of the structs it reads"
  (define predicates '(text? changes? decoration? decoration-set? effect? effect-type?
                       annotation-type? selection? state-note-view state-source-view? buffer-note-view sel-range? history? decoration-provider?
                       transaction-filter? state-note-view state-source-view? buffer-note-view))
  (define taken
    (remove-duplicates
     (for*/list ([m (in-list (all-feature-modules))]
                 [u (in-list (uses-of m))] #:when (equal? (use-nominal u) "rackmac/text-lib.rkt"))
       (use-name u))))
  (check-equal? (sort (for/list ([(n _) (in-hash exported)] #:unless (or (memq n taken) (memq n predicates))) n) symbol<?)
                '()))

;; ---- 2. an extension builds decorations and a field from the module's names alone ------------------------------------
(define dir (make-temporary-file "rackmac-textapi~a" 'directory))
(void (putenv "RACKMAC_HOME" (path->string dir)))
(define (write! path . lines) (make-parent-directory* path) (display-to-file (string-append* lines) path #:exists 'truncate))
(define (write-init! . lines) (apply write! (build-path dir "init.rkt") lines))
(define (clean!)
  (when (file-exists? (build-path dir "init.rkt")) (delete-file (build-path dir "init.rkt")))
  (when (directory-exists? (build-path dir "ext")) (delete-directory/files (build-path dir "ext"))))
(define last-echo #f)
(add-hook! 'echo (lambda (s) (set! last-echo s)))
(define (reload!) (set! last-echo #f) (load-init!) last-echo)
(define f (make-main-frame))

(test-case "an extension builds a state field, decorations and a transaction from rackmac/text-api alone"
  (clean!)
  (write-init! "#lang rackmac\n(require rackmac/text-api)\n"
               ";; a field counting the edits, and a provider decorating every `TODO`\n"
               "(define edits (state-field 'edits #:init 0 #:update (lambda (v tr s) (if (transaction-doc-changed? tr) (add1 v) v))))\n"
               "(define (todos s)\n"
               "  (define str (text->string (editor-state-text s)))\n"
               "  (apply decoration-set\n"
               "         (list (for/list ([m (regexp-match-positions* #rx\"TODO\" str)])\n"
               "                 (decoration-mark (car m) (cdr m) 'todo)))))\n"
               "(define-command (tapi-probe) #:title \"Probe\"\n"
               "  (define s0 (make-editor-state \"a TODO b\\nsecond line\" #:extensions (list (history-extension) edits (decoration-provider 'todos todos))))\n"
               "  (define tr (make-transaction s0 #:changes (list (list 0 0 \"x\")) #:effects '() #:annotations (list (cons user-event-annotation 'typing))))\n"
               "  (define s1 (apply-transaction s0 tr))\n"
               "  (define ds (decorations-in (cdar (state-decorations s1)) 0 (editor-state-length s1)))\n"
               "  (message \"probe len=~a edits=~a deco=~a-~a lines=~a end=~a map=~a undo=~a\"\n"
               "           (editor-state-length s1) (state-field-ref s1 edits) (decoration-from (car ds)) (decoration-to (car ds))\n"
               "           (text-line-count (editor-state-text s1)) (text-line-end (editor-state-text s1) 1)\n"
               "           (changes-map-pos (transaction-changes tr) 2)\n"
               "           (history-can-undo? (state-history s1))))\n")
  (check-regexp-match #rx"Loaded 1" (reload!))
  (run-command 'tapi-probe)
  (check-regexp-match #rx"probe len=21 edits=1 deco=3-7 lines=2 end=9 map=3 undo=#t" (buffer-string (messages-buffer))
                      "the field and the provider ran, the change mapped, the history recorded the edit")
  (clean!) (void (reload!)))

(define (loaded-ref name [file api-file])
  (parameterize ([current-namespace (eval-namespace)]) (dynamic-require file name)))

(test-case "the extension's predicates accept the app's own values: one instance of the door"
  (define b (new-buffer! "probe.md" #:mode 'markdown-mode))
  (insert-text "# Title\n\nSome text.\n" b)
  (define d (send b local-ref 'document #f))
  (check-true (object? d) "the note is in the engine")
  (define s (send d get-state))
  (check-eq? (loaded-ref 'text?) t:text? "the extension namespace holds the app's module")
  (check-true ((loaded-ref 'editor-state? api-main) s) "the app's state passes the extension's `editor-state?` (rackmac/api's)")
  (check-true ((loaded-ref 'text?) (t:editor-state-text s)))
  (check-equal? ((loaded-ref 'text-length) (t:editor-state-text s)) (string-length (t:text->string (t:editor-state-text s))))
  (check-true (andmap (lambda (p) ((loaded-ref 'decoration-set?) (cdr p))) (t:state-decorations s)) "the app's decorations too")
  (check-true ((loaded-ref 'selection?) (t:editor-state-selection s)))
  (kill-buffer! b))

;; ---- 3. contracts, layers, names -----------------------------------------------------------------------------------
(test-case "the contracts at the door refuse a wrong argument, and the readers still work"
  (check-exn exn:fail:contract? (lambda () (t:text-length "not a text")))
  (check-exn exn:fail:contract? (lambda () (t:text-ref-string (t:string->text "abc") 2 -1)))
  (check-exn exn:fail:contract? (lambda () (t:make-transaction 'x)))
  (check-exn exn:fail:contract? (lambda () (t:decoration-mark 3 "a" 'spec)))
  (check-exn exn:fail:contract? (lambda () (t:effect 'not-a-type 1)) "a constructor is under a contract")
  (check-exn exn:fail:contract? (lambda () (t:sel-range -1 0)))
  (define tx (t:string->text "héllo\nworld"))
  (check-equal? (t:text-length tx) 11)
  (check-equal? (t:text-ref-string tx 0 5) "héllo")
  (check-equal? (t:text-offset->line tx 7) 2)
  (check-equal? (t:text-line->offset tx 2) 6)
  (check-equal? (t:text-char-ref tx 1) #\é)
  (define s (t:make-editor-state "abc"))
  (define tr (t:make-transaction s #:changes (list (list 1 1 "XY"))))
  (check-equal? (t:text->string (t:editor-state-text (t:apply-transaction s tr))) "aXYbc")
  (check-equal? (t:changes-map-pos (t:transaction-changes tr) 1 #:side 'after) 3)
  (check-equal? (t:changes-replacements (t:transaction-changes tr)) '((1 1 "XY")))
  (define sel (t:make-selection (list (t:sel-range 4 2) (t:sel-range 0 1)) 0))
  (check-equal? (map t:sel-range-from (t:selection-ranges sel)) '(0 2))
  (define set (t:decoration-set-add t:empty-decoration-set (t:decoration-widget 2 'w #:side 'after) (t:decoration-line 0 'l)))
  (check-equal? (t:decoration-set-count set) 2)
  (check-equal? (map t:decoration-kind (t:decoration-set->list set)) '(line widget)))

(test-case "the layer table calls the module public, and (rule 1) the library and its shim too"
  (check-true (public-module? "rackmac/text-api.rkt"))
  (check-true (public-module? "rackmac/text-lib.rkt"))
  (check-equal? (core-name (build-path root "rackmac" "text-api.rkt")) "text-api.rkt"))

(test-case "a module that requires rackmac/api and rackmac/text-api compiles: no name is in both"
  (define api (path->string (build-path root "rackmac" "api.rkt")))
  (check-not-exn
   (lambda ()
     (parameterize ([current-namespace (make-base-namespace)])
       (expand `(module clash-check racket/base
                  (require racket/list racket/string racket/class (file ,api) (file ,(path->string api-file)))))))))

;; ---- 4. rackmac-text/ is public (rule 1) ---------------------------------------------------------------------------------------
(define library-main (path->string (build-path root "rackmac-text" "main.rkt")))
(define library-rope (path->string (build-path root "rackmac-text" "rope.rkt")))
(define private-lib (path->string (build-path root "rackmac" "text-lib.rkt")))

(test-case "rackmac-text/ and its shim load in an extension (rule 1: public by default)"
  (for ([lib (list library-main library-rope private-lib)])
    (clean!)
    (write-init! "#lang rackmac\n(require (file \"" lib "\"))\n(define-command (tapi-lib) (void))\n")
    (check-regexp-match #rx"Loaded 1" (or (reload!) "") lib)
    (check-not-false (find-command 'tapi-lib)))
  (clean!)
  (write-init! "#lang rackmac\n(require rackmac/text-api)\n(define-command (tapi-ok) (void))\n")
  (check-regexp-match #rx"Loaded 1" (reload!) "the door itself loads, though it requires the library")
  (check-not-false (find-command 'tapi-ok))
  (clean!) (void (reload!)))

(test-case "the bundle's names: the library is a library (checked with the embedded convention)"
  (parameterize ([embedded-prefix "#%embedded:rackmac/"])
    (define (sym s) (string->symbol (string-append "#%embedded:" s ":")))
    (check-equal? (core-name (sym "rackmac/text-api")) "text-api.rkt")
    (check-equal? (library-of (sym "rackmac-text/rope")) "rackmac-text")
    (check-false (library-of (sym "rackmac/text-api")))))

;; ---- 5. part 2: the view a state is shown in ---------------------------------------------------------------------
(test-case "the view is a core state field set by the transaction alone; no character, no undo step"
  (define s0 (t:make-editor-state "# Title\n" #:extensions (engine-extensions 'markdown #:with '(plain-text))))
  (check-eq? (t:state-note-view s0) 'formatted)
  (check-false (t:state-source-view? s0))
  (define s1 (t:apply-transaction s0 (note-view-transaction s0 'source)))
  (check-eq? (t:state-note-view s1) 'source)
  (check-true (t:state-source-view? s1))
  (check-equal? (t:text->string (t:editor-state-text s1)) "# Title\n")
  (check-false (t:history-can-undo? (t:state-history s1)) "switching is not an undo step")
  (define s2 (t:apply-transaction s1 (t:make-transaction s1 #:changes (list (list 0 0 "x")))))
  (check-eq? (t:state-note-view s2) 'source "an edit keeps the view")
  (check-eq? (t:state-note-view (t:apply-transaction s2 (note-view-transaction s2 'formatted))) 'formatted)
  (check-exn exn:fail:contract? (lambda () (note-view-transaction s0 'both)))
  (define plain (t:make-editor-state "abc"))
  (check-false (t:state-note-view plain) "a state without the field")
  (check-false (t:state-source-view? plain))
  (check-exn exn:fail:contract? (lambda () (t:state-note-view "no state"))))

(test-case "a tab's view: buffer-note-view, markdown-view and the engine's own view agree, and a refused switch leaves them"
  (define b (new-buffer! "view.md" #:mode 'markdown-mode))
  (insert-text "# Title\n\nSome **bold** words.\n" b)
  (set-current-buffer! b)
  (define d (send b local-ref 'document #f))
  (check-eq? (t:buffer-note-view b) 'formatted)
  (check-eq? (markdown-view b) 'formatted)
  (check-eq? ((loaded-ref 'buffer-note-view) b) 'formatted "the extension's own read")
  (run-command 'toggle-markdown-view)
  (check-eq? (t:buffer-note-view b) 'source)
  (check-eq? (markdown-view b) 'source "markdown-view answers from the core field")
  (check-eq? (engine-markdown-view d) 'source "and Markdown's own copy follows the same effect")
  (check-true (t:state-source-view? (send d get-state)))
  ;; the tab's own record no longer decides: put it out of step, the state wins
  (send b local-set! 'markdown-view 'formatted)
  (check-eq? (markdown-view b) 'source)
  (call-with-edit-group (lambda () (run-command 'toggle-markdown-view)) b)
  (check-eq? (t:buffer-note-view b) 'source "a switch inside an edit group is refused")
  (run-command 'toggle-markdown-view)
  (check-eq? (t:buffer-note-view b) 'formatted)
  (check-eq? (markdown-view b) 'formatted)
  (kill-buffer! b))

(test-case "a tab with no engine document, and a value that is not a tab, have no view"
  (check-false (t:buffer-note-view 'not-a-tab))
  (check-false (t:buffer-note-view #f))
  (define b (new-buffer! "plain.txt"))
  (check-false (t:buffer-note-view b))
  (kill-buffer! b))

(test-case "one module requires rackmac/api, rackmac/ext/markdown/api and rackmac/text-api: no name is in two of them"
  ;; the Markdown inline-text predicate is `md-text?` so that `text?` is the immutable text's alone
  ;; (rackmac/services-api joins this check in the train that merges it)
  (define (path-of . parts) (path->string (apply build-path root parts)))
  (check-not-exn
   (lambda ()
     (parameterize ([current-namespace (make-base-namespace)])
       (expand `(module clash-check3 racket/base
                  (require (file ,(path-of "rackmac" "api.rkt")) (file ,(path-of "rackmac" "markdown-api.rkt"))
                           (file ,(path-of "rackmac" "text-api.rkt")))))))))
