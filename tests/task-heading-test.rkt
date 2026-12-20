#lang racket/base
;; Heading keyword states (#294 task-heading-states, docs/REPLAN.md E17.M1): a heading line
;; starting with a configured keyword and a space is colored by its state (bold in error/warning/
;; success by the word's position in the list) and cycled by Mark Done (⇧⌘U), the heading-level
;; sibling of the task checkbox (#293). Covers keyword recognition and
;; coloring, cycling through states (including an unknown/stale word and an empty configured
;; list), the per-Library keyword-list setting, and that save/export round-trips the word intact.
(require "no-front.rkt")   ; first: GUI tests must never take keyboard focus
(require "isolated-home.rkt")   ; second: before any ../rackmac module reads a setting
(require rackunit racket/class racket/gui/base racket/file racket/string
         "ui-harness.rkt"
         "../rackmac/ext/base/commands.rkt" "../rackmac/command.rkt" "../rackmac/frame.rkt"
         "../rackmac/editor.rkt" "../rackmac/settings.rkt" "../rackmac/ext/markdown/md-view.rkt" "../rackmac/ext/markdown/md-format.rkt"
         "../rackmac/ext/markdown/md-heading-state.rkt"
         (only-in "../rackmac-markdown/main.rkt" set-heading-keywords! heading-keywords)
         "../rackmac/ui/tokens.rkt"
         (only-in "../rackmac/ext/markdown/lang-markdown-engine.rkt")
         (only-in "../rackmac/buffer-api.rkt" buffer-length buffer-substring set-buffer-selection!)
         (only-in "../rackmac/document-view.rkt" buffer-document)
         "../rackmac/text-engine/view.rkt" "../rackmac/text-engine/document.rkt"
         (only-in "../rackmac/text-engine/structure.rkt" structure-provider-transaction)
         (only-in "../rackmac/ext/markdown/md-structure.rkt" markdown-structure-provider)
         "../rackmac-text/main.rkt")

;; Isolated config dir (like settings-test.rkt/settings-dialog-test.rkt): setting-set! below
;; never touches the real settings.rktd.
(void (putenv "RACKMAC_HOME" (path->string (make-temporary-file "rackmac-task-heading~a" 'directory))))

(define f (make-main-frame))                ; hidden: show is never called

;; A note holding text, in the engine: the cycling, saving and copying below run through the editor-neutral
;; API and the tab's document.
(define (note text)
  (define b (new-buffer! "headings.md" #:mode 'markdown-mode #:text text))
  (set-current-buffer! b)
  (for ([i 5]) (sleep/yield 0.01))
  b)
(define (text b) (buffer-substring 0 (buffer-length b) b))
(define (pos! b s [e s]) (set-buffer-selection! s e b))
(define (undo! b) (send (buffer-document b) undo))

;; The coloring is read from a decorated view of a Markdown state, drawn at a fixed size (a tab's own view is
;; never shown here, so it has none).
(define hidden (new frame% [label "task-heading"]))
(define (md-state str)
  (define s0 (make-engine-state str #:kind 'markdown))
  (apply-transaction s0 (structure-provider-transaction s0 markdown-structure-provider)))
(define (md-doc str) (make-shared-doc (md-state str)))
(define (render-doc d #:width [w 520] #:height [h 260])
  (define v (new text-view% [parent hidden] [doc d] [font (engine-view-font)] [decorated? #t]
                 [fixed-size (cons w h)]))
  (begin0 (send v render-frame w h 1.0) (send v detach!)))
(define (render-text str #:width [w 520] #:height [h 260])
  (render-doc (md-doc str) #:width w #:height h))
;; The list is the Markdown library's (the Library's setting pushes it in with the same setter, so
;; this is what a change of the setting does to Markdown). Reset around a test that changes it.
(define (keywords! str) (set-heading-keywords! (string-split str)))
(define (with-keywords str thunk)
  (dynamic-wind (lambda () (keywords! str)) thunk (lambda () (keywords! "TODO WAITING DONE"))))

;; ---- recognition and coloring (pure: no buffer, no setting change) ------------------------------

(test-case "the default list is TODO WAITING DONE, first = open, last = done"
  (check-equal? (heading-keywords) '("TODO" "WAITING" "DONE")))

(define (color-count bm hex) (hash-ref (bitmap-colors bm) hex 0))

(test-case "keyword coloring renders in the state's color (bold error/warning/success)"
  (for ([app '(light dark)])
    (with-appearance app
      (lambda ()
        (define bm (render-text (string-append "# TODO Buy milk\n\n# WAITING Call back\n\n# DONE Ship it\n\n# Plain heading\n")))
        (write-tour-png! (format "heading-state-~a" app) bm)
        (check-true (> (color-count bm (token-hex 'error)) 0) (format "~a: TODO in error" app))
        (check-true (> (color-count bm (token-hex 'warning)) 0) (format "~a: WAITING in warning" app))
        (check-true (> (color-count bm (token-hex 'success)) 0) (format "~a: DONE in success" app))))))

;; ---- cycling: TODO -> WAITING -> DONE -> none -> TODO, via Mark Done ----------------------------

(test-case "Mark Done cycles a heading's keyword forward, then removes it, one undo step each"
  (define b (note "# Buy milk\n\nBody text.\n"))
  (pos! b 5)                                    ; inside "Buy milk"
  (run-command 'mark-done)
  (check-equal? (text b) "# TODO Buy milk\n\nBody text.\n")
  (run-command 'mark-done)
  (check-equal? (text b) "# WAITING Buy milk\n\nBody text.\n")
  (run-command 'mark-done)
  (check-equal? (text b) "# DONE Buy milk\n\nBody text.\n")
  (run-command 'mark-done)
  (check-equal? (text b) "# Buy milk\n\nBody text.\n" "DONE -> no keyword, wrapping around")
  (run-command 'mark-done)
  (check-equal? (text b) "# TODO Buy milk\n\nBody text.\n" "and back to the first word")
  (for ([i (in-range 5)]) (undo! b))
  (check-equal? (text b) "# Buy milk\n\nBody text.\n" "five undos, five toggles"))

(test-case "Mark Done never touches a non-heading line's Mark Done meaning (the checkbox)"
  (define b (note "- [ ] Call the vendor\n"))
  (pos! b 3)
  (run-command 'mark-done)
  (check-equal? (text b) "- [x] Call the vendor\n" "still a checkbox toggle, not a heading cycle"))

(test-case "cycling adds the keyword before the heading's own text, not before other markup"
  (define b (note "## **Renewal**\n"))
  (pos! b 4)
  (run-command 'mark-done)
  (check-equal? (text b) "## TODO **Renewal**\n"))

;; ---- the per-Library keyword-list setting --------------------------------------------------

(test-case "changing the setting changes which words are recognized and how they cycle"
  (with-keywords "NEXT DONE"
    (lambda ()
      (check-equal? (heading-keywords) '("NEXT" "DONE"))
      (define b (note "# Ship it\n"))
      (pos! b 3)
      (run-command 'mark-done)
      (check-equal? (text b) "# NEXT Ship it\n" "the old word TODO is no longer offered")
      (run-command 'mark-done)
      (check-equal? (text b) "# DONE Ship it\n")
      (run-command 'mark-done)
      (check-equal? (text b) "# Ship it\n"))))

(test-case "a word the current list no longer recognizes reads as plain heading text"
  (with-keywords "TODO WAITING DONE"
    (lambda ()
      (define b (note "# TODO Ship it\n"))
      (keywords! "NEXT LATER")     ; rehighlights; TODO is no longer a keyword
      (check-equal? (text b) "# TODO Ship it\n" "the word itself is untouched by the setting change")
      ;; b keeps the parse it was made with (the engine gap below: an open note is not reparsed when
      ;; the list changes), so cycling is checked on a note opened under the new list
      (define c (note "# TODO Ship it\n"))
      (pos! c 3)
      (run-command 'mark-done)
      (check-equal? (text c) "# NEXT TODO Ship it\n"
                    "TODO is ordinary text now; cycling adds the new first word before it, like any other heading")
      (keywords! "TODO WAITING DONE"))))

(test-case "an empty keyword list makes cycling a no-op on a heading"
  (with-keywords ""
    (lambda ()
      (check-equal? (heading-keywords) '())
      (define b (note "# Ship it\n"))
      (pos! b 3)
      (run-command 'mark-done)
      (check-equal? (text b) "# Ship it\n" "nothing to cycle to"))))

(test-case "cycling an empty heading inserts the keyword with a separating space"
  (define b (note "#\nBody\n"))
  (pos! b 1)
  (run-command 'mark-done)
  (check-equal? (text b) "# TODO\nBody\n"))

;; This is the regression that motivates rehighlighting on the setting-changed hook at all: an
;; already-open note is *reparsed* against the new list, not just recolored, so a word that was
;; not a keyword before becomes one (or stops being one) with no edit and no reopen. Coloring a
;; word already recognized as a keyword always reads the live setting directly and would pass
;; here even with the parser left stale (heading-keyword-style-role calls setting-ref, not the
;; rackmac-markdown parameter) -- the parser's *recognition* is the part that depends on
;; the list having changed before the rehighlight, so this test uses a word that is not
;; in the starting list at all, and would stay plain text if the parser reparsed too early.
;; hook.rkt runs same-priority 'setting-changed hooks most-recently-added first, so this only
;; passes if md-format.rkt's rehighlight hook resyncs the rackmac-markdown parameter itself
;; before rehighlighting, rather than trusting md-heading-state.rkt's own hook to have gone first
;; (confirmed by temporarily removing that resync call: this test then fails, 0 pixels of error).
(define-syntax-rule (gap-test-case name gap body ...)
  (begin (void (lambda () body ...))
         (eprintf "SKIPPED (engine gap: ~a): ~a\n" gap name)))

;; Was an engine gap: md-engine-styles.rkt's 'setting-changed hook reparses every open note (view.rkt's
;; live-shared-docs) with a fresh parse memo, which snapshots the new list.
(test-case "an already-open note is reparsed against the new list immediately, no edit or reopen"
  (define d (md-doc "# STARTED Ship it\n"))
  (check-equal? (color-count (render-doc d) (token-hex 'error)) 0
                "STARTED is not a keyword under the default list: no color")
  (with-keywords "STARTED TODO"
    (lambda ()
      (check-true (> (color-count (render-doc d) (token-hex 'error)) 0)
                  "STARTED is now the first word: the parser recognizes it and colors it error,\n purely from the setting change")))
  (check-equal? (color-count (render-doc d) (token-hex 'error)) 0
                "plain text again once the list is restored"))

;; ---- export/save: the word round-trips unchanged -------------------------------------------

(define source "# TODO Renew the lease\n\nCall the landlord.\n")

(test-case "round trip: a note with a heading keyword saves byte for byte"
  (define b (note source))
  (define p (make-temporary-file "rackmac-task-heading-~a.md"))
  (send b save-to! p)                          ; the tab writes the file (wave 3, K)
  (check-equal? (file->bytes p) (string->bytes/utf-8 source))
  (check-equal? (send (buffer-document b) document-text) source "the snip-aware document text every export path reads")
  (delete-file p))

(test-case "cycling the keyword away and undoing it restores the exact source bytes"
  (define b (note source))
  (pos! b 10)
  (run-command 'mark-done)          ; TODO -> WAITING
  (run-command 'mark-done)          ; WAITING -> DONE
  (run-command 'mark-done)          ; DONE -> none
  (check-equal? (send (buffer-document b) document-text) "# Renew the lease\n\nCall the landlord.\n")
  (for ([i (in-range 3)]) (undo! b))
  (check-equal? (send (buffer-document b) document-text) source "back to the original word, unchanged"))

(test-case "the keyword is never a snip: it is plain colored text, so copy yields the word too (what shows: Formatted hides the `# `)"
  (define saved (send the-clipboard get-clipboard-string 0))
  (define b (note source))
  (pos! b 0 (string-length "# TODO Renew the lease"))
  (run-command 'copy)
  (check-equal? (send the-clipboard get-clipboard-string 0) "TODO Renew the lease")
  (send the-clipboard set-clipboard-string saved 0))
