#lang racket/base
;; The start screen, files dropped on the window, and the keyboard from pane to pane (rackmac #964).
(require "isolated.rkt" "support.rkt" rackunit racket/list
         (only-in "../../rally/rally/main.rkt" dock-apply dock-find dock-panes dock-split-edit drag-data window-root
                  window-content)
         (only-in "../../rally/rally/element.rkt" element-absolute-bounds rect-h rect-w rect-x rect-y)
         (only-in "../../rally/rally/test.rkt" click! find find-all press! root-drop! window-run-frame!)
         "../../rackmac-kernel/main.rkt" "../files.rkt" "../panel.rkt" "../session.rkt" "../window.rkt" "../workspace.rkt")

(start-shell!)
(define shell (open-shell!))
(define (frame!) (turns) (window-run-frame! shell))
(define (shows? name) (frame!) (pair? (find-all shell #:role 'button #:name name)))
(define (start?) (shows? #rx"^New Markdown Note"))
(define (front) (workspace-focus (current-workspace)))
(define (kept-panes) (dock-panes (shown-layout (current-workspace))))

(test-case "it shows while no document is open, and is in nothing that is kept"
  (until "the start screen" start?)
  (check-true (shows? #rx"^Open"))
  (check-true (shows? #rx"^Add Folder"))
  (check-equal? (kept-panes) '())
  (define view (open-file! (put! "last.txt" "words")))
  (until "it to go" (lambda () (not (start?))))
  (check-equal? (kept-panes) (list view))
  (close-all!)
  (until "it to be back" start?)
  (check-equal? (kept-panes) '()))

(test-case "a panel beside it leaves it there"
  (run-from-window! #f 'show-panel 'folders)
  (until "the panel" (lambda () (memq 'folders (kept-panes))))
  (check-true (start?))
  (check-equal? (kept-panes) '(folders))
  (run-from-window! #f 'show-panel 'folders)
  (until "the panel to go" (lambda () (not (memq 'folders (kept-panes))))))

(test-case "a file that was open is opened again from it, and New makes a note"
  (check-true (shows? "last.txt"))
  (click! (find shell #:role 'button #:name "last.txt"))
  (until "the file" (lambda () (pair? (open-views))))
  (check-equal? (text-in (first (open-views))) "words")
  (close-all!)
  (until "the start screen" start?)
  (click! (find shell #:role 'button #:name #rx"^New Markdown Note"))
  (until "the note" (lambda () (pair? (open-views))))
  (close-all!))

(test-case "files dropped on the window open, also on a plain text"
  (define files (list (put! "one.txt" "1") (put! "two.md" "2")))
  (define (drop-on-window! files)
    (define b (element-absolute-bounds (window-content shell)))
    (root-drop! (window-root shell) (+ (rect-x b) (/ (rect-w b) 2)) (+ (rect-y b) (/ (rect-h b) 2)) (drag-data #:files files)))
  (frame!)
  (drop-on-window! files)
  (until "both" (lambda () (= 2 (length (open-views)))))
  (check-equal? (sort (map text-in (open-views)) string<?) '("1" "2"))
  (close-all!)
  (define plain (open-file! (put! "plain.txt" "stays")))
  (frame!)
  (drop-on-window! (list (put! "three.txt" "3")))
  (until "the third" (lambda () (= 2 (length (open-views)))))
  (check-equal? (text-in plain) "stays")
  (close-all!))

(test-case "F6 goes from pane to pane and round, and Shift+F6 back"
  (define a (open-file! (put! "a.txt" "a")))
  (define b (open-file! (put! "b.txt" "b")))
  (define layout (shown-layout (current-workspace)))
  (change-workspace! (layout-change (dock-apply layout (dock-split-edit b (dock-find layout b) 'end))) (focus-change a))
  (frame!)
  (press! shell 'f6)
  (until "the second" (lambda () (frame!) (eqv? (front) b)))
  (press! shell 'f6)
  (until "the first" (lambda () (frame!) (eqv? (front) a)))
  (press! shell '(shift f6))
  (until "the second again" (lambda () (frame!) (eqv? (front) b)))
  (close-all!))
