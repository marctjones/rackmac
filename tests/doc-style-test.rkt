#lang racket/base
;; The document style sheet (rackmac/doc-style.rkt, docs/DOCLING-MODE-DESIGN.md §11.7, #519): one place
;; for how headings and the rest look, read by Markdown notes and the Docling view alike.
(require "no-front.rkt")   ; first: GUI tests must never take keyboard focus
(require rackunit "docling-page-util.rkt" racket/class racket/gui/base racket/file
         "../rackmac/editor.rkt" "../rackmac/settings.rkt" "../rackmac/modes.rkt" "../rackmac/lang-docling.rkt"
         "../rackmac/md-style.rkt" "../rackmac/doc-style.rkt" "../rackmac/docling-view.rkt"
         "docling-build.rkt")

(define dir (make-temporary-file "rackmac-doc-style~a" 'directory))
(void (putenv "RACKMAC_HOME" (path->string dir)))

(define (size-at b pos) (send (send (send (send b find-snip pos 'after) get-style) get-font) get-point-size))
;; A text% note: sizes are read from its snips' styles (the engine reads the same sheet:
;; tests/text-engine-f1-styles-test.rkt).
(define (note text)
  (define b (new-text%-tab! "style" #:mode 'markdown-mode))
  (send (pg b) insert text)
  b)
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
  (check-equal? (size-at n 3) (size-at d 1))
  (kill-buffer! d) (kill-buffer! n))

(test-case "changing one entry changes it in a note and on a Docling page"
  (define (sizes)
    (define n (note "# Engagement letter\n\nThe client agrees.\n"))
    (define d (docling doc))
    (begin0 (list (size-at n 3) (size-at d 1) (size-at d (+ 2 (send d paragraph-start-position 1))))
            (kill-buffer! d) (kill-buffer! n)))
  (define before (sizes))
  (set-document-style! 'heading-1 #:size 2.0)
  (define after (sizes))
  (set-document-style! 'heading-1 #:size 1.6)
  (check-true (> (car after) (car before)) "the note's heading grew")
  (check-true (> (cadr after) (cadr before)) "the Docling Title grew")
  (check-equal? (car after) (cadr after) "and they are still the same")
  (check-equal? (caddr after) (caddr before) "body text did not change")
  (check-equal? (sizes) before "back as it was"))

;; ---- the page in Dark Mode (#520) -------------------------------------------------------------------

(require (only-in "../rackmac/appearance.rkt" appearance-detector refresh-appearance!)
         (only-in "../rackmac/command.rkt" run-command)
         (only-in "../rackmac/theme.rkt" current-theme-name canvas-background)
         (only-in "../rackmac/ui/tokens.rkt" token-hex color->hex))

(test-case "rule C: notes and Docling pages follow the appearance; a .docx page is white unless Dark Word Pages is on"
  (for ([app '(light dark)] [docx? '(#f #t)])
    (check-eq? (page-paper 'markdown app docx?) 'appearance)
    (check-eq? (page-paper 'docling app docx?) 'appearance))
  (for ([app '(light dark)])
    (check-eq? (page-paper 'docx app #f) 'white (format "default: white in ~a" app)))
  (check-eq? (page-paper 'docx 'light #t) 'white "on, but a light appearance is light")
  (check-eq? (page-paper 'docx 'dark #t) 'appearance "on, in dark: the surface")
  (check-eq? (docx-page-appearance 'dark #f) 'light)
  (check-eq? (docx-page-appearance 'dark #t) 'dark))

(test-case "Always Use a Light Page keeps a Docling page light in Dark Mode; switching keeps its text and undo"
  (parameterize ([appearance-detector (lambda () 'dark)])
    (setting-set! 'editor-theme 'system)
    (refresh-appearance! #:forced #f)
    (check-eq? (current-theme-name) 'dark)
    (define d (docling doc))
    (send d insert "Dear " (add1 (send d paragraph-start-position 1)))
    (define text (send d document-text))
    (check-equal? (color->hex (canvas-background)) (token-hex 'surface 'dark) "dark paper")
    (run-command 'always-light-page)
    (refresh-appearance! #:forced #f)
    (check-eq? (current-theme-name) 'light "the page is light though macOS is dark")
    (check-equal? (color->hex (canvas-background)) (token-hex 'surface 'light))
    (check-equal? (send d document-text) text)
    (run-command 'always-light-page)
    (refresh-appearance! #:forced #f)
    (check-eq? (current-theme-name) 'dark "and back to following the system")
    (send d undo)
    (check-false (regexp-match? #rx"Dear" (send d document-text)) "undo survived")
    (kill-buffer! d))
  (setting-set! 'editor-theme 'system))
