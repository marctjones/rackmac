#lang racket/base
;; The document style sheet (rackmac/doc-style.rkt, docs/DOCLING-MODE-DESIGN.md §11.7, #519): one place
;; for how headings and the rest look, read by Markdown notes and the Docling view alike.
(require "rally-window.rkt")   ; first: Rally's headless host, the app's window on it and its loop
(require "isolated-home.rkt")   ; second: before any ../rackmac module reads a setting
(require (only-in "../rackmac/ext/markdown/lang-markdown-engine.rkt"))   ; Markdown's Language, so a note opens in it
(require rackunit "docling-page-util.rkt" racket/class  racket/file
         "../rackmac/editor.rkt" "../rackmac/settings.rkt" "../rackmac/modes.rkt" "../rackmac/ext/docling/lang-docling.rkt"
         "../rackmac/doc-style.rkt" "../rackmac/ext/docling/docling-view.rkt"
         "docling-build.rkt"
         "../rackmac/text-engine/document.rkt" "../rackmac/text-engine/structure.rkt" (only-in "../rackmac/ext/markdown/md-structure.rkt" markdown-structure-provider)
         "../rackmac/text-engine/view-kinds.rkt" "../rackmac/text-engine/mark-style.rkt"
         "../rackmac/ext/markdown/md-engine-styles.rkt"
         (only-in "../rackmac/text-engine/view-core.rkt" make-shared-doc shared-doc-state)
         (only-in "../rackmac/document-view.rkt" buffer-document)
         "../rally/rally-text/main.rkt")

(define dir (make-temporary-file "rackmac-doc-style~a" 'directory))
(void (putenv "RACKMAC_HOME" (path->string dir)))

;; A note's sizes are the engine's marks over its text (tests/text-engine-f1-styles-test.rkt reads the same
;; sheet): the size multiple of the text-style mark at a position, 1.0 where there is none. A Docling page
;; is in the engine too: sizes are read from its text styles (tests/docling-page-util.rkt). Each is
;; compared as a multiple of its own body text, the sheet's unit, since the two start from different base sizes.
(define (note-size text pos) (note-size-in (md-state text) pos))
(define (note-size-in s pos)
  (define ds (decoration-set->list (cdr (assq 'md-styles (state-decorations s)))))
  (or (for/last ([d (in-list ds)]
                 #:when (and (eq? (decoration-kind d) 'mark) (text-style? (decoration-spec d))
                             (<= (decoration-from d) pos) (< pos (decoration-to d))
                             (text-style-size (decoration-spec d))))
        (text-style-size (decoration-spec d)))
      1.0))
(define (md-state str)
  (define s (make-engine-state str #:kind 'markdown))
  (apply-transaction s (structure-provider-transaction s markdown-structure-provider)))
(define (size-at b pos) (send (style-at b pos) get-size))   ; a Docling page
(define (note text) text)
(define note-body 25)                                  ; in "The client agrees." of the notes below
(define (docling-body d) (+ 2 (paragraph-start d 1)))   ; in "The client agrees." of `doc`
(define (scale-at b pos body) (if (string? b) (/ (note-size b pos) (note-size b body)) (/ (size-at b pos) (size-at b body))))
(define (docling text)
  (define b (open-file! (write-docling-file dir text)))
  (set-current-buffer! b)
  b)
(define doc (docling-doc->string (list (txt "#/body" "title" "Engagement letter") (txt "#/body" "text" "The client agrees."))
                                 #:body '("#/texts/0" "#/texts/1")))

(test-case "the sheet holds the notes' heading scale and named styles, unchanged"
  (check-equal? (heading-sizes) #(#f 1.6 1.35 1.15 1.0 1.0 1.0))
  (check-equal? (cadr (assoc "Code Block" note-style-names)) 'code-block)
  (check-equal? (document-style-size 'code) 0.93))

(test-case "a note's # heading and a Docling Title are the same size, from the same entry"
  (define n (note "# Engagement letter\n\nThe client agrees.\n"))
  (define d (docling doc))
  (check-= (scale-at n 3 note-body) (scale-at d 1 (docling-body d)) 1e-6)
  (kill-buffer! d))

(define-syntax-rule (gap-test-case name gap body ...)
  (begin (void (lambda () body ...))
         (eprintf "SKIPPED (engine gap: ~a): ~a\n" gap name)))

(define (sizes)
  (define n "# Engagement letter\n\nThe client agrees.\n")
  (define d (docling doc))
  (begin0 (list (scale-at n 3 note-body) (scale-at d 1 (docling-body d)) (size-at d (docling-body d)))
          (kill-buffer! d)))

(test-case "changing one entry changes it on a Docling page"
  (define before (sizes))
  (set-document-style! 'heading-1 #:size 2.0)
  (define after (sizes))
  (set-document-style! 'heading-1 #:size 1.6)
  (check-true (> (cadr after) (cadr before)) "the Docling Title grew")
  (check-equal? (caddr after) (caddr before) "body text did not change")
  (check-equal? (cadr (sizes)) (cadr before) "back as it was"))

;; Was a gap (#575): md-engine-styles.rkt's spec-cache now clears on 'document-styles-changed, and open
;; notes are restyled (the next case).
(test-case "changing one entry changes it in a note, and the note and a Docling page stay the same"
  (define before (sizes))
  (set-document-style! 'heading-1 #:size 2.0)
  (define after (sizes))
  (set-document-style! 'heading-1 #:size 1.6)
  (check-true (> (car after) (car before)) "the note's heading grew")
  (check-= (car after) (cadr after) 1e-6 "and they are still the same")
  (check-equal? (sizes) before "back as it was"))

(test-case "an open Docling page's heading follows the style sheet, with no edit (#579)"
  (define d (docling doc))
  (define (open-size) (size-at d 1))
  (define text-before (page-string d))
  (define before (open-size))
  (set-document-style! 'heading-1 #:size 2.0)
  (define after (open-size))
  (set-document-style! 'heading-1 #:size 1.6)
  (check-true (> after before) "the open page's Title grew")
  (check-equal? (open-size) before "back as it was")
  (check-equal? (page-string d) text-before "restyling is not an edit")
  (kill-buffer! d))

(test-case "an open note's heading follows the style sheet, with no edit"
  (define d (make-shared-doc (md-state "# Engagement letter\n\nThe client agrees.\n")))
  (define (open-size) (note-size-in (shared-doc-state d) 3))
  (define before (open-size))
  (set-document-style! 'heading-1 #:size 2.0)
  (define after (open-size))
  (set-document-style! 'heading-1 #:size 1.6)
  (check-true (> after before) "the open note's heading grew")
  (check-equal? (open-size) before "back as it was")
  (define s (shared-doc-state d))
  (check-equal? (text-ref-string (editor-state-text s) 0 (editor-state-length s))
                "# Engagement letter\n\nThe client agrees.\n" "restyling is not an edit"))

;; ---- the page in Dark Mode (#520) -------------------------------------------------------------------

(require (only-in "../rackmac/appearance.rkt" appearance-detector refresh-appearance!)
         (only-in "../rackmac/command.rkt" run-command)
         (only-in "../rackmac/theme.rkt" current-theme-name canvas-background)
         (only-in "../rackmac/ui/tokens.rkt" token-hex color->hex))

(require (only-in "../rackmac/owner.rkt" make-extension current-extension unload-extension!) racket/runtime-path)
(define-runtime-path word-theme "../rackmac/ext/word/docx-theme.rkt")

;; Word's page rule (white unless Dark Word Pages is on) is Word's: ext/word/docx-theme.rkt registers it, and
;; docx-theme-test and surface-themes-test check it with Word loaded. This file loads no Word module.
(test-case "rule C with Word left out: every page follows the appearance, a .docx kind included, and nothing raises"
  (check-false (module-declared? word-theme #f)
               "no Word module is loaded in this file")
  (for ([app '(light dark)])
    (check-eq? (page-paper 'markdown app) 'appearance)
    (check-eq? (page-paper 'docling app) 'appearance)
    (check-eq? (page-paper 'docx app) 'appearance "the plain default: no kind registered a rule")))

(test-case "a page rule registered while an extension loads leaves on its unload"
  (define ext (make-extension "page-test"))
  (parameterize ([current-extension ext])
    (register-page-paper! 'page-test (lambda (app) 'white)))
  (check-eq? (page-paper 'page-test 'dark) 'white)
  (unload-extension! ext)
  (check-eq? (page-paper 'page-test 'dark) 'appearance "back to the plain default"))

(test-case "Always Use a Light Page keeps a Docling page light in Dark Mode; switching keeps its text and undo"
  (parameterize ([appearance-detector (lambda () 'dark)])
    (setting-set! 'editor-theme 'system)
    (refresh-appearance! #:forced #f)
    (check-eq? (current-theme-name) 'dark)
    (define d (docling doc))
    (send (pg d) insert "Dear " (add1 (paragraph-start d 1)))
    (define text (page-string d))
    (check-equal? (color->hex (canvas-background)) (token-hex 'surface 'dark) "dark paper")
    (run-command 'always-light-page)
    (refresh-appearance! #:forced #f)
    (check-eq? (current-theme-name) 'light "the page is light though macOS is dark")
    (check-equal? (color->hex (canvas-background)) (token-hex 'surface 'light))
    (check-equal? (page-string d) text)
    (run-command 'always-light-page)
    (refresh-appearance! #:forced #f)
    (check-eq? (current-theme-name) 'dark "and back to following the system")
    (send (pg d) undo)
    (check-false (regexp-match? #rx"Dear" (page-string d)) "undo survived")
    (kill-buffer! d))
  (setting-set! 'editor-theme 'system))

;; A style-sheet change while a note is inside an edit group waits for the group to end (live-docs.rkt's runner,
;; text-engine/document.rkt): a restyle dispatched mid-group would come between the group's start and its one
;; transaction, and the changes watchers (the comment anchors) would hear the group's edits again, then undone.
(test-case "a style-sheet change inside a note's edit group waits for the group; the watchers hear the edit once"
  (define b (new-buffer! "grouped.md" #:mode 'markdown-mode #:text "# Engagement letter\n\nThe client agrees.\n"))
  (set-current-buffer! b)
  (for ([i 5]) (pump-for! 0.01))
  (define d (buffer-document b))
  (define heard '())
  (send d add-changes-watcher! (lambda (cs) (set! heard (cons cs heard))))
  (define (heading-size) (note-size-in (send d get-state) 3))
  (define before (heading-size))
  (send d begin-edit-sequence)
  (send d text-replace! 39 39 "X")
  (set-document-style! 'heading-1 #:size 2.0)
  (send d end-edit-sequence)
  (check-equal? (length heard) 1 "one change heard: the group's edit, not again nor undone")
  (check-equal? (send d document-text) "# Engagement letter\n\nThe client agrees.X\n")
  (check-true (> (heading-size) before) "and the note was restyled once the group ended")
  (set-document-style! 'heading-1 #:size 1.6)
  (kill-buffer! b))
