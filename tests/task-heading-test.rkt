#lang racket/base
;; Heading keyword states (#294 task-heading-states, docs/REPLAN.md E17.M1): a heading line
;; starting with a keyword of the note's workflow and a space is colored by its state (bold in
;; error/warning/success by the word's group: open, in progress, done) and cycled by Mark Done (⇧⌘U),
;; the heading-level sibling of the task checkbox (#293). The words are the note's own (#762): its
;; front matter `workflow:`, else the built-in TODO | DOING | DONE | CANCELLED; there is no setting.
;; Covers recognition and coloring, cycling (including a word the workflow lacks), a note's own
;; workflow, an open note following an edit of its workflow line, and that save/export round-trips
;; the word intact.
(require "rally-window.rkt")   ; first: Rally's headless host, the app's window on it and its loop
(require "isolated-home.rkt")   ; second: before any ../rackmac module reads a setting
(require rackunit racket/class  racket/file racket/string
         "ui-harness.rkt"
         "../rackmac/ext/base/commands.rkt" "../rackmac/command.rkt"
         "../rackmac/editor.rkt" "../rackmac/settings.rkt" "../rackmac/ext/markdown/md-view.rkt" "../rackmac/ext/markdown/md-format.rkt"
         "../rackmac/ext/markdown/md-heading-state.rkt"
         (only-in "../rackmac-markdown/main.rkt" heading-keywords)
         "../rackmac/ui/tokens.rkt"
         (only-in "../rackmac/ext/markdown/lang-markdown-engine.rkt")
         (only-in "../rackmac/buffer-api.rkt" buffer-length buffer-substring set-buffer-selection! replace-range!)
         (only-in "../rackmac/document-view.rkt" buffer-document)
         "../rackmac/text-engine/view-core.rkt" "../rackmac/text-engine/view-rally.rkt" "../rackmac/text-engine/document.rkt"
         (only-in "../rackmac/text-engine/structure.rkt" structure-provider-transaction)
         (only-in "../rackmac/ext/markdown/md-structure.rkt" markdown-structure-provider)
         "../rackmac-text/main.rkt")

;; Isolated config dir (like settings-test.rkt/settings-dialog-test.rkt): setting-set! below
;; never touches the real settings.rktd.
(void (putenv "RACKMAC_HOME" (path->string (make-temporary-file "rackmac-task-heading~a" 'directory))))

(define f (open-test-window!))                ; hidden: show is never called

;; A note holding text, in the engine: the cycling, saving and copying below run through the editor-neutral
;; API and the tab's document.
(define (note text)
  (define b (new-buffer! "headings.md" #:mode 'markdown-mode #:text text))
  (set-current-buffer! b)
  (for ([i 5]) (pump-for! 0.01))
  b)
(define (text b) (buffer-substring 0 (buffer-length b) b))
(define (pos! b s [e s]) (set-buffer-selection! s e b))
(define (undo! b) (send (buffer-document b) undo))

;; The coloring is read from a decorated view of a Markdown state, drawn at a fixed size (a tab's own view is
;; never shown here, so it has none).
(define hidden #f)
(define (md-state str)
  (define s0 (make-engine-state str #:kind 'markdown))
  (apply-transaction s0 (structure-provider-transaction s0 markdown-structure-provider)))
(define (md-doc str) (make-shared-doc (md-state str)))
(define (render-doc d #:width [w 520] #:height [h 260])
  (define v (new text-view-rally% [parent hidden] [doc d] [font (engine-view-font)] [decorated? #t]
                 [fixed-size (cons w h)]))
  (begin0 (send v render-frame w h 1.0) (send v detach!)))
(define (render-text str #:width [w 520] #:height [h 260])
  (render-doc (md-doc str) #:width w #:height h))
;; A note's own workflow: front matter before `body`.
(define (with-workflow wf body) (string-append "---\nworkflow: " wf "\n---\n" body))

;; ---- recognition and coloring (pure: no buffer, no setting change) ------------------------------

(test-case "no list is configured: each note's own workflow, else the built-in one"
  (check-false (heading-keywords))
  (check-false (find-setting 'heading-state-keywords) "the old Library setting is gone"))

(define (color-count bm hex) (hash-ref (bitmap-colors bm) hex 0))

(test-case "keyword coloring renders in the state's color (bold error/warning/success)"
  (for ([app '(light dark)])
    (with-appearance app
      (lambda ()
        (define bm (render-text (string-append "# TODO Buy milk\n\n# DOING Call back\n\n# DONE Ship it\n\n# Plain heading\n")))
        (write-tour-png! (format "heading-state-~a" app) bm)
        (check-true (> (color-count bm (token-hex 'error)) 0) (format "~a: TODO in error" app))
        (check-true (> (color-count bm (token-hex 'warning)) 0) (format "~a: DOING in warning" app))
        (check-true (> (color-count bm (token-hex 'success)) 0) (format "~a: DONE in success" app))))))

;; ---- cycling: TODO -> DOING -> DONE -> none -> TODO, via Mark Done ------------------------------

(test-case "Mark Done cycles a heading's keyword forward, then removes it, one undo step each"
  (define b (note "# Buy milk\n\nBody text.\n"))
  (pos! b 5)                                    ; inside "Buy milk"
  (run-command 'mark-done)
  (check-equal? (text b) "# TODO Buy milk\n\nBody text.\n")
  (run-command 'mark-done)
  (check-equal? (text b) "# DOING Buy milk\n\nBody text.\n")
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

;; ---- a note's own workflow ---------------------------------------------------------------------

(test-case "a note's workflow decides which words are recognized and how they cycle"
  (define b (note (with-workflow "NEXT | | DONE |" "# Ship it\n")))
  (define at (- (string-length (text b)) 5))
  (pos! b at)
  (run-command 'mark-done)
  (check-equal? (text b) (with-workflow "NEXT | | DONE |" "# NEXT Ship it\n") "TODO is not this note's word")
  (run-command 'mark-done)
  (check-equal? (text b) (with-workflow "NEXT | | DONE |" "# DONE Ship it\n"))
  (run-command 'mark-done)
  (check-equal? (text b) (with-workflow "NEXT | | DONE |" "# Ship it\n")))

(test-case "a word the note's workflow lacks reads as plain heading text"
  (define c (note (with-workflow "NEXT | | LATER |" "# TODO Ship it\n")))
  (pos! c (- (string-length (text c)) 3))
  (run-command 'mark-done)
  (check-equal? (text c) (with-workflow "NEXT | | LATER |" "# NEXT TODO Ship it\n")
                "TODO is ordinary text; cycling adds the note's first word before it"))

(test-case "a cancelled word cycles to no keyword"
  (define b (note "# CANCELLED Ship it\n"))
  (pos! b 14)
  (run-command 'mark-done)
  (check-equal? (text b) "# Ship it\n"))

(test-case "cycling an empty heading inserts the keyword with a separating space"
  (define b (note "#\nBody\n"))
  (pos! b 1)
  (run-command 'mark-done)
  (check-equal? (text b) "# TODO\nBody\n"))

;; An open note follows an edit of its own `workflow:` line: the parser reads the keywords on every
;; parse (rackmac-markdown's memo starts over when they change), so a word becomes a state with no reopen.
(test-case "an open note re-reads its states when its workflow line is edited"
  (define b (note "# STARTED Ship it\n"))
  (replace-range! 0 0 "---\nworkflow: STARTED | | DONE |\n---\n" b)
  (define body-at (- (string-length (text b)) 4))
  (pos! b body-at)
  (run-command 'mark-done)
  (check-equal? (text b) "---\nworkflow: STARTED | | DONE |\n---\n# DONE Ship it\n"
                "STARTED was recognized as the open word: Mark Done moved it on"))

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
  (run-command 'mark-done)          ; TODO -> DOING
  (run-command 'mark-done)          ; DOING -> DONE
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
