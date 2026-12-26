#lang racket/base
;; Pictures in a note (rackmac #963), in the window without one on the screen: they are looked for beside the note, show in the place of their words, and
;; the file keeps its Markdown. Nothing is asked of the web or of another computer.
(require "isolated.rkt" "support.rkt" rackunit racket/file racket/list racket/path
         (only-in "../../rally/rally/main.rkt" [document-save! save!] document-path document-save-as! signal-peek window-content window-root)
         (only-in "../../rally/rally/draw.rkt" fill-rect! render-picture size-h size-w write-picture)
         (only-in "../../rally/rally/editor.rkt" selection-cursor selection-main sel-range-from text-view?)
         (only-in "../../rally/rally/element.rkt" element-absolute-bounds element-children element-descendants element-size)
         (only-in "../../rally/rally/draw.rkt" rect-h rect-w rect-x rect-y)
         (only-in "../../rally/rally/test.rkt" find-all press! root-pointer! window-run-frame!)
         "../../rackmac-kernel/main.rkt" "../files.rkt" "../text-picture.rkt" "../window.rkt" "../workspace.rkt")

(start-shell!)
(define shell (open-shell!))
(define (picture-file name w h)
  (define bytes (write-picture (render-picture w h (lambda (g) (fill-rect! g "#ff0000" 0 0 w h))) 'png))
  (call-with-output-file (file name) #:exists 'truncate (lambda (out) (void (write-bytes bytes out)))))
(define (open-note! text [name "note.md"]) (open-file! (put! name text)))
(define (frame!) (turns) (window-run-frame! shell))
(define (pictures) (filter picture-in-text? (element-descendants (window-content shell))))
;; The pictures that show, once each has been looked for.
(define (shown count)
  (until "the pictures" (lambda ()
                          (window-run-frame! shell)
                          (define all (pictures))
                          (and (= (length all) count) (not (memq 'waiting (map picture-in-text-state all))) all))))
(define (states count) (map picture-in-text-state (shown count)))
(define (caret view) (sel-range-from (selection-main (view-state-selection (view-of (current-workspace) view)))))

(picture-file "red.png" 200 100)
(make-directory* (file "assets"))
(picture-file "assets/tall one.png" 100 2000)

(test-case "a picture beside the note shows in the place of its words, and the note is not changed"
  (define text "# Plan\n\nBefore ![the plan](red.png) after\n\n![](assets/tall%20one.png)\n")
  (define view (open-note! text))
  (check-equal? (states 2) '((200 . 100) (100 . 2000)))
  (frame!)
  (define sizes (map element-size (pictures)))
  (check-equal? (map size-w sizes) '(200.0 32.0) "its own size, and no higher than leaves room for the text")
  (check-equal? (map size-h sizes) '(100.0 640.0))
  (check-true (pair? (find-all shell #:role 'image #:name "the plan")) "a screen reader is told what it is")
  (check-equal? (text-in view) text)
  (check-false (unsaved? view))
  (close-all!))

(test-case "what cannot be shown says so, and what is on the web is words"
  (put! "words.png" "no picture at all")
  (void (open-note! "![a](gone.png) ![b](words.png) ![c](//server/share/x.png) ![d](/dev/zero) ![e](https://example.com/e.png) ![f](data:image/png;base64,AAAA)\n"))
  (define all (states 4))
  (check-true (andmap string? all))
  (check-regexp-match #rx"not there" (first all))
  (check-regexp-match #rx"network" (third all))
  (check-equal? (length (find-all shell #:name #rx"^Picture not shown: [abcd]$")) 4)
  (close-all!))

(test-case "a picture is found once the note is saved beside it"
  (define view (new-file! 'markdown))
  (type! view "![x](red.png)")
  (check-regexp-match #rx"Save this document first" (first (states 1)))
  (choosing (file "saved.md") (document-save-as! (file-of view)))
  (until "the picture" (lambda () (window-run-frame! shell) (equal? (map picture-in-text-state (pictures)) '((200 . 100)))))
  (close-all!))

(test-case "typing before a picture keeps it, a click puts the caret after it, and Backspace there takes it away in one step"
  (define view (open-note! "![x](red.png) end\n"))
  (define its (first (shown 1)))
  (check-equal? (run! view 'replace-text '((0 0 "One "))) 'done)   ; not typed, which the Backspace would join
  (frame!)
  (check-eq? (first (shown 1)) its)
  (define at (element-absolute-bounds its))
  (define (click! clicks)
    (for ([type '(pointer-move pointer-down pointer-up)])
      (root-pointer! (window-root shell) type (+ (rect-x at) (/ (rect-w at) 2)) (+ (rect-y at) (/ (rect-h at) 2)) #:clicks clicks))
    (turns))
  (click! 1)
  (check-equal? (caret view) 17)
  (press! shell 'backspace)
  (turns)
  (check-equal? (text-in view) "One  end\n")
  (check-equal? (run! view 'undo) 'done)
  (check-equal? (text-in view) "One ![x](red.png) end\n")
  (void (shown 1))
  (click! 2)
  (check-true (and (view-of-file (simple-form-path (file "red.png"))) #t) "two clicks open it")
  (close-all!))

(test-case "in the source the words show"
  (define view (open-note! "![x](red.png)\n"))
  (void (shown 1))
  (run! view 'show-markdown-source)
  (frame!)
  (check-equal? (pictures) '())
  (close-all!))
