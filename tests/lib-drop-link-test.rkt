#lang racket/base
;; Drop a file into a note to link to it (#411): a Library note becomes [[Title]], a PDF or .docx a
;; relative link, an image is left to #354, anything not a Markdown note falls through to opening,
;; and the insert is one undo step. Driven through the drop handler with a temporary Library.
(require "no-front.rkt")   ; first: GUI tests must never take keyboard focus
(require (only-in "../rackmac/lang-engines.rkt"))   ; the engine Languages, so a file opens in the engine
(require (only-in "../rackmac/buffer-api.rkt" insert-text text-engine-buffer? set-buffer-selection!)
         (only-in "../rackmac/buffer-caret.rkt" buffer-text)
         (only-in "../rackmac/text-engine/document.rkt" engine-document-of))
(require rackunit racket/class racket/gui/base racket/file
         "../rackmac/library/index.rkt" "../rackmac/library/drop-link.rkt"
         "../rackmac/frame.rkt" "../rackmac/editor.rkt" "../rackmac/settings.rkt")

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

;; Through the main window, as the system delivers a drop: the frame asks where the pointer is (a
;; stand-in here, set-drop-pointer!), finds the engine view under it and the position there, and the
;; handler links the file at that position; a drop anywhere else opens the file.
(test-case "a file dropped on an engine note's view becomes a link where it lands; elsewhere it opens"
  (define f (make-main-frame))                       ; hidden: show is never called
  (send f reflow-container)
  (define b (open-note))
  (set-current-buffer! b)
  (check-true (text-engine-buffer? b) "the note is in the engine")
  (set-buffer-selection! 0 (string-length (buffer-text b)) b)
  (insert-text "Hello world\nSecond line\n" b)
  (define v (main-document-view))
  (check-not-false v "the note shows its view")
  (send f reflow-container)
  (define-values (w h) (send v get-client-size))
  (check-true (and (> w 200) (> h 40)) (format "the view has a size: ~a x ~a" w h))
  ;; the pointer at the far right of the first row: the end of "Hello world"
  (define-values (sx sy) (send v client->screen (- w 2) 1))
  (set-drop-pointer! (lambda () (values sx sy)))
  (send f on-drop-file (build-path dir "Smith Matter.md"))
  (check-eq? (current-buffer) b "the note stays the current tab")
  (check-equal? (buffer-text b) "Hello world[[Smith matter]]\nSecond line\n")
  ;; outside the view (left of the window): the file opens
  (define-values (ox oy) (send v client->screen -50 1))
  (set-drop-pointer! (lambda () (values ox oy)))
  (send f on-drop-file (build-path dir "Smith Matter.md"))
  (check-not-eq? (current-buffer) b "dropped outside the note, the file opens in its own tab")
  (check-equal? (buffer-text b) "Hello world[[Smith matter]]\nSecond line\n")
  ;; an image dropped on the note opens too
  (set-current-buffer! b)
  (set-drop-pointer! (lambda () (values sx sy)))
  (send f on-drop-file (build-path dir "pic.png"))
  (check-not-eq? (current-buffer) b "an image is not linked, so it opens")
  (check-equal? (buffer-text b) "Hello world[[Smith matter]]\nSecond line\n"))
