#lang racket/base
;; Drop a file into a note to link to it (#411): a Library note becomes [[Title]], a PDF or .docx a
;; relative link, an image is left to #354, anything not a Markdown note falls through to opening,
;; and the insert is one undo step. Driven through the drop handler with a temporary Library.
(require "headless-host.rkt")   ; first: Rally's host is the headless one; no racket/gui
(require "isolated-home.rkt")   ; second: before any ../rackmac module reads a setting
(require (only-in "../rackmac/ext/markdown/lang-markdown-engine.rkt"))   ; Markdown's Language, so a note opens in it
(require (only-in "../rackmac/buffer-api.rkt" insert-text text-engine-buffer? set-buffer-selection!)
         (only-in "../rackmac/buffer-caret.rkt" buffer-text)
         (only-in "../rackmac/text-engine/document.rkt" engine-document-of))
(require rackunit racket/class racket/file
         "../rackmac/ext/library/index.rkt" "../rackmac/ext/library/drop-link.rkt"
         "../rackmac/editor.rkt" "../rackmac/settings.rkt")

(define dir (make-temporary-file "rackmac-droplink~a" 'directory))
(define (write! rel s)
  (define p (build-path dir rel))
  (make-directory* (let-values ([(b n d) (split-path p)]) b))
  (display-to-file s p #:exists 'truncate))
(write! "Smith Matter.md" "# Smith matter\n")
(write! "Notes/Today.md" "Today\n")
(write! "Files/Contract v2.pdf" "x")
(write! "Files/Letter.docx" "x")
(write! "pic.png" "x")
(void (putenv "RACKMAC_HOME" (path->string (make-temporary-file "rackmac-home~a" 'directory))))
(setting-set! 'library-folders (list (path->string dir)))
(enable-library-index! #:file 'memory)
(check-true (library-index-wait!))

(define note-path (build-path dir "Notes" "Today.md"))
(define (open-note) (open-file! note-path))

(test-case "a Library note becomes [[Title]]"
  (check-equal? (drop-link-text note-path (build-path dir "Smith Matter.md")) "[[Smith matter]]"))

(test-case "a PDF or .docx becomes a relative Markdown link, spaces encoded"
  (check-equal? (drop-link-text note-path (build-path dir "Files" "Contract v2.pdf")) "[Contract v2.pdf](../Files/Contract%20v2.pdf)")
  (check-equal? (drop-link-text note-path (build-path dir "Files" "Letter.docx")) "[Letter.docx](../Files/Letter.docx)"))

(test-case "an image is left to #354"
  (check-false (drop-link-text note-path (build-path dir "pic.png"))))

(test-case "the handler inserts at the drop point, as one undo step; images and non-notes are declined"
  (define b (open-note))
  (insert-text "Hello world" b)
  (check-true (insert-dropped-link! b (build-path dir "Smith Matter.md") 5))
  (check-equal? (buffer-text b) "Hello[[Smith matter]] worldToday\n" "inserted at 5")
  (send (engine-document-of b) undo)
  (check-false (regexp-match? #rx"\\[\\[" (buffer-text b)) "one undo removes the whole link")
  (check-false (insert-dropped-link! b (build-path dir "pic.png") 0) "an image is not linked here")
  (define t (new-buffer! "plain.txt"))
  (check-false (insert-dropped-link! t (build-path dir "Smith Matter.md") 0) "a non-Markdown document opens it instead"))

;; The drop itself (the pointer's view and position, the pane and window it lands on, nothing on the
;; start screen) was racket/gui's frame; on Rally it waits for file drops (rally#16), rackmac#799,
;; which brings those cases back through Rally's host.
