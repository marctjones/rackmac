#lang racket/base
;; The layers are a test (docs/PLAN-2026-12-18-BEYOND-EMACS.md, wave 4, LINT; ratchet R2).
;;
;; tools/layers.rkt holds the layer table and a walker that reads each module's requires from its compiled
;; form (`module-compiled-imports`), so a require a macro expands to counts and a word in a comment does
;; not. This test applies the table to every module of the code base:
;;
;;   text -> libs -> pure core -> engine -> shell -> formats -> features -> ext
;;
;; and a module may require its own layer and lower ones, an extension only rackmac/api and rackmac/lang/*.
;; Today's violations are on `allowed` below, each with the plan piece that removes it. The list may only
;; shrink: a NEW violation fails here, and so does an entry whose violation is gone ("delete this entry").
;; An entry naming a module that no longer exists is printed and ignored: wave 3's U deletes modules and
;; R renames them, and neither should fail this test. The length of the list is R2; it prints on every run.
;;
;; Run `raco make` on the code first (or this compiles in memory, which is slow). It reads, never runs.
(require rackunit racket/list racket/string racket/file racket/path racket/port
         "../tools/layers.rkt")

;; ---------------------------------------------------------------------------------------------
;; The allow-list: (list from to piece), from and to relative to the checkout. `to` is 'placement for a
;; module that is in the wrong directory. Pieces are those of docs/PLAN-2026-12-18-BEYOND-EMACS.md:
;;   MOVE   wave 5: format code leaves text-engine/ (docling-*, csv-structure, code-*); the engine's
;;          three upward requires of editor.rkt go.
;;   MD-1   wave 7: md-engine-inline.rkt and md-links-open.rkt become an extension.
;;   MD-2   wave 7: md-format.rkt and the other Markdown commands become an extension.
;;   MD-3   wave 7: md-engine-folds, md-engine-styles, md-engine-view, md-view become an extension (and
;;          md-engine-edit, the Formatted view's editing: no wave 7 row names it; HM2 put it here).
;;   NONE   no piece of the plan removes it (a gap in the plan: the lead decides).
(define allowed
  '(;; --- file-format code in text-engine/ ---------------------------------------------------------
    ("rackmac/text-engine/code-colorers.rkt"    placement MOVE)
    ("rackmac/text-engine/code-colors.rkt"      placement MOVE)
    ("rackmac/text-engine/code-worker.rkt"      placement MOVE)
    ("rackmac/text-engine/csv-structure.rkt"    placement MOVE)
    ("rackmac/text-engine/docling-document.rkt" placement MOVE)
    ("rackmac/text-engine/docling-kinds.rkt"    placement MOVE)
    ("rackmac/text-engine/docling-page.rkt"     placement MOVE)
    ("rackmac/text-engine/md-engine-edit.rkt"   placement MD-3)   ; HM2: the Formatted view's editing, beside its styles
    ("rackmac/text-engine/md-engine-folds.rkt"  placement MD-3)
    ("rackmac/text-engine/md-engine-inline.rkt" placement MD-1)
    ("rackmac/text-engine/md-engine-styles.rkt" placement MD-3)
    ("rackmac/text-engine/md-engine-view.rkt"   placement MD-3)
    ;; --- the engine reaches up into the app --------------------------------------------------------
    ("rackmac/text-engine/document.rkt"      "rackmac/editor.rkt"                        MOVE)
    ("rackmac/text-engine/docling-kinds.rkt" "rackmac/editor.rkt"                        MOVE)
    ("rackmac/text-engine/md-engine-inline.rkt" "rackmac/editor.rkt"                     MOVE)
    ("rackmac/text-engine/document.rkt"      "rackmac/theme.rkt"                         NONE)
    ("rackmac/text-engine/document.rkt"      "rackmac/input.rkt"                         NONE)
    ;; --- the engine core requires file-format code that sits beside it ----------------------------
    ("rackmac/text-engine/document.rkt"      "rackmac/text-engine/md-engine-inline.rkt"  MD-1)
    ("rackmac/text-engine/document.rkt"      "rackmac/text-engine/md-engine-edit.rkt"    MD-3)
    ("rackmac/text-engine/document.rkt"      "rackmac/text-engine/md-engine-folds.rkt"   MD-3)
    ("rackmac/text-engine/document.rkt"      "rackmac/text-engine/md-engine-styles.rkt"  MD-3)
    ;; --- format code in text-engine/ requires other formats (gone when it moves) -------------------
    ("rackmac/text-engine/docling-kinds.rkt" "rackmac/docling-table.rkt"                 MOVE)
    ("rackmac/text-engine/docling-kinds.rkt" "rackmac/docling-picture.rkt"               MOVE)
    ("rackmac/text-engine/docling-page.rkt"  "rackmac/doc-style.rkt"                     MOVE)
    ("rackmac/text-engine/md-engine-inline.rkt" "rackmac/md-links.rkt"                   MD-1)
    ("rackmac/text-engine/md-engine-styles.rkt" "rackmac/doc-style.rkt"                  MD-3)
    ("rackmac/text-engine/md-engine-styles.rkt" "rackmac/md-heading-state.rkt"           MD-3)
    ;; --- a format requires a feature ---------------------------------------------------------------
    ("rackmac/md-format.rkt"                 "rackmac/frame.rkt"                         MD-2)
    ("rackmac/md-links-open.rkt"             "rackmac/library/wiki-ui.rkt"               MD-1)
    ("rackmac/md-view.rkt"                   "rackmac/library/recents.rkt"               MD-3)
    ("rackmac/docx-format.rkt"               "rackmac/frame.rkt"                         NONE)
    ("rackmac/docx-review.rkt"               "rackmac/frame.rkt"                         NONE)
    ("rackmac/docx-banner.rkt"               "rackmac/picker.rkt"                        NONE)
    ("rackmac/docx-banner.rkt"               "rackmac/ui/controls/main.rkt"              NONE)
    ("rackmac/docx-comments.rkt"             "rackmac/annotations.rkt"                   NONE)
    ("rackmac/docling-view.rkt"              "rackmac/annotations.rkt"                   NONE)
    ("rackmac/docling-view.rkt"              "rackmac/headings.rkt"                      NONE)
    ;; --- a module that says "pure (no GUI)" requires one that is not -------------------------------
    ("rackmac/library/index-facts.rkt"       "rackmac/headings.rkt"                      NONE)))

;; ---------------------------------------------------------------------------------------------

(define (exists? rel) (file-exists? (build-path repo-root rel)))

(define found (violations))   ; (list from to why)
(define (key from to) (cons from to))

(define allowed-keys (for/list ([e (in-list allowed)]) (key (first e) (second e))))
(define found-keys (for/list ([v (in-list found)]) (key (first v) (second v))))

(define (show-key k) (if (eq? (cdr k) 'placement)
                         (format "~a  (in the wrong directory)" (car k))
                         (format "~a -> ~a" (car k) (cdr k))))

;; The allow-list's entries naming a module that is gone: printed, ignored.
(define (gone? e) (or (not (exists? (first e)))
                      (and (string? (second e)) (not (exists? (second e))))))
(define live-allowed (filter (lambda (e) (not (gone? e))) allowed))
(for ([e (in-list allowed)] #:when (gone? e))
  (printf "layer lint: allow-list entry ignored, a module is gone: ~a\n" (show-key (key (first e) (second e)))))

;; ---------------------------------------------------------------------------------------------

(test-case "no new violation of the layers: every one is on the allow-list"
  (define fresh (filter (lambda (v) (not (member (key (first v) (second v)) allowed-keys))) found))
  (unless (null? fresh)
    (fail (string-append
           "A module requires one that its layer may not (tools/layers.rkt has the table). Remove the require, "
           "or move the module to the layer it belongs to; do not add to `allowed` unless a plan piece will remove it:\n"
           (string-join (for/list ([v (in-list fresh)])
                          (format "  ~a\n      ~a" (show-key (key (first v) (second v))) (third v)))
                        "\n")))))

(test-case "every live allow-list entry is still a violation (the list only shrinks)"
  (define stale (filter (lambda (e) (not (member (key (first e) (second e)) found-keys))) live-allowed))
  (unless (null? stale)
    (fail (string-append
           "These entries on `allowed` are no longer violations (a plan piece landed?). Delete them:\n"
           (string-join (for/list ([e (in-list stale)])
                          (format "  ~a   [~a]" (show-key (key (first e) (second e))) (third e)))
                        "\n")))))

(test-case "no entry is listed twice, and every entry names a plan piece"
  (check-equal? (length allowed-keys) (length (remove-duplicates allowed-keys)) "a repeated entry")
  (for ([e (in-list allowed)])
    (check-not-false (memq (third e) '(MOVE MD-1 MD-2 MD-3 NONE))
                     (format "unknown piece for ~a" (show-key (key (first e) (second e)))))))

(test-case "the bottom layers reach no GUI or drawing library, directly or through the checkout"
  (for ([p (in-list (source-files))]
        #:when (memq (layer-of (relative-to-root p)) '(text pure)))
    (define chain (gui-chain p))
    (check-false chain (format "~a reaches a GUI library: ~a"
                               (relative-to-root p) (and chain (string-join chain " -> "))))))

(test-case "every module that says \"pure (no GUI)\" in its header reaches no GUI library"
  (for ([rel (in-list (pure-labelled))])
    (define chain (gui-chain (build-path repo-root rel)))
    (check-false chain (format "~a says pure (no GUI) but reaches ~a" rel (and chain (string-join chain " -> "))))))

;; ---------------------------------------------------------------------------------------------
;; The walker and the table are what they say

(test-case "the walker reads the compiled module: macro-expanded requires, library names, relative files"
  (define tmp (make-temporary-file "layer-lint-~a" 'directory))
  (dynamic-wind
   void
   (lambda ()
     (display-to-file
      (string-append
       "#lang racket/base\n"
       ";; (require racket/draw) in a comment is not a require\n"
       "(require (for-syntax racket/base) (only-in racket/gui/base frame%) \"sibling.rkt\")\n"
       "(define-syntax (also-require stx) (datum->syntax stx '(require racket/list)))\n"
       "(also-require)\n")
      (build-path tmp "a.rkt"))
     (display-to-file "#lang racket/base\n" (build-path tmp "sibling.rkt"))
     (define reqs (module-requires (build-path tmp "a.rkt")))
     (check-not-false (member "racket/gui/base" reqs) "an only-in require is seen")
     (check-not-false (member "racket/list" reqs) "a require a macro expands to is seen")
     (check-false (member "racket/draw" reqs) "a comment is not a require")
     (check-not-false (member (simple-form-path (build-path tmp "sibling.rkt")) reqs) "a relative file is a path")
     (check-true (ormap gui-library? reqs)))
   (lambda () (delete-directory/files tmp))))

(test-case "the walker finds the checkout's known requires"
  (define (reqs rel) (module-requires (build-path repo-root rel)))
  (check-not-false (member (simple-form-path (build-path repo-root "rackmac" "keymap.rkt")) (reqs "rackmac/command.rkt"))
                   "command.rkt requires keymap.rkt")
  (check-not-false (member (simple-form-path (build-path repo-root "rackmac-text" "main.rkt")) (reqs "rackmac/text-lib.rkt"))
                   "text-lib.rkt's macro-made require of rackmac-text is seen")
  (check-true (> (length (source-files)) 200) "the walk finds the code base")
  (check-true (ormap gui-library? (reqs "rackmac/ui/gfx.rkt")) "the drawing layer does use racket/gui"))

(test-case "the rules say what the table says"
  (check-not-false (edge-rule "rackmac-text/state.rkt" "rackmac/command.rkt") "text may not require the app")
  (check-not-false (edge-rule "rackmac/command.rkt" "rackmac/editor.rkt") "pure may not require the shell")
  (check-not-false (edge-rule "rackmac/text-engine/layout.rkt" "rackmac/editor.rkt") "the engine may not require the shell")
  (check-not-false (edge-rule "rackmac/text-engine/layout.rkt" "rackmac/text-engine/md-engine-inline.rkt")
                   "the engine core may not require format code beside it")
  (check-not-false (edge-rule "rackmac/md-lists.rkt" "rackmac/frame.rkt") "a format may not require a feature")
  (check-not-false (edge-rule "rackmac/ext/tags.rkt" "rackmac/editor.rkt") "an extension requires only the API")
  (check-false (edge-rule "rackmac/ext/tags.rkt" "rackmac/api.rkt"))
  (check-false (edge-rule "rackmac/ext/tags.rkt" "rackmac/lang/rackmac.rkt"))
  (check-false (edge-rule "rackmac/text-engine/view.rkt" "rackmac/text-lib.rkt"))
  (check-false (edge-rule "rackmac/text-engine/view.rkt" "rackmac/ui/gfx.rkt"))
  (check-false (edge-rule "rackmac/md-lists.rkt" "rackmac/editor.rkt") "a format may use the shell")
  (check-false (edge-rule "rackmac/app.rkt" "rackmac/md-lists.rkt") "a feature may use a format"))

(test-case "every layer has modules, and the pure core is as big as the headers say"
  (define by-layer (for/fold ([h (hash)]) ([p (in-list (source-files))])
                     (hash-update h (layer-of (relative-to-root p)) add1 0)))
  (for ([l (in-list layers)])
    (check-true (> (hash-ref by-layer (layer-name l) 0) 0) (format "layer ~a is empty" (layer-name l))))
  ;; A floor, not an equality: U deletes modules. The plan said 15; the exact words are in 14.
  (check-true (>= (length (pure-labelled #:exact? #t)) 12) "the modules that say it have not been lost"))

;; ---------------------------------------------------------------------------------------------
;; R2, and the picture

(let ()
  (define by-layer (for/fold ([h (hash)]) ([p (in-list (source-files))])
                     (hash-update h (layer-of (relative-to-root p)) add1 0)))
  (define by-piece (for/fold ([h (hash)]) ([e (in-list live-allowed)])
                     (hash-update h (third e) add1 0)))
  (printf "layer lint: modules per layer: ~a\n"
          (string-join (for/list ([l (in-list layers)])
                         (format "~a ~a" (layer-name l) (hash-ref by-layer (layer-name l) 0)))
                       ", "))
  (printf "layer lint: modules headed \"Pure (no GUI)\": ~a exactly, ~a counting \"pure (no GUI, ...\" and the like\n"
          (length (pure-labelled #:exact? #t)) (length (pure-labelled)))
  (printf "layer lint: R2 = ~a layer violations on the allow-list (~a)\n"
          (length live-allowed)
          (string-join (for/list ([pc (in-list '(MOVE MD-1 MD-2 MD-3 NONE))])
                         (format "~a ~a" pc (hash-ref by-piece pc 0)))
                       ", ")))
