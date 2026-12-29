#lang racket/base
;; In the window, without one on the screen: Stop ends a part's command from the keyboard (rackmac #947), and no text is lost when
;; the part that shows it is ended, fails or is another (#948).
(require "isolated.rkt" "support.rkt" rackunit racket/list racket/runtime-path
         (only-in "../../rally/rally/main.rkt" window-resize!)
         (only-in "../../rally/rally/dock.rkt" dock-panes)
         (only-in "../../rally/rally/private/mechanisms/menu-bar.rkt" bar-menu*-items menu-bar*-menus menu-command*-action menu-command*-label menu-command*?
                  menu-label-text submenu*-items submenu*?)
         (only-in "../../rally/rally/element.rkt" element-absolute-bounds property rect-h rect-w rect-x rect-y)
         (only-in "../../rally/rally/test.rkt" window-menu-strip find find-all handle-element headless-window-key! headless-window-type! window-run-frame!)
         "../../rackmac-kernel/main.rkt" (only-in "../../rackmac-kernel/owner.rkt" loaded-owners unload-owner!)
         "../files.rkt" "../parts-window.rkt" "../settings.rkt" "../window.rkt" "../workspace.rkt")

(start-shell!)
(define shell (open-shell!))
(turns)
(define mod (if (eq? (system-type) 'macosx) '(meta) '(control)))
;; Types in the window, where the focus is, until the document has it: an editor that was just made takes the focus a turn later.
(define (type-in-window! view s)
  (define before (text-in view))
  (turns)
  (headless-window-type! shell s)
  (until (format "~s to be typed" s) (lambda () (not (equal? (text-in view) before)))))

;; ---- Stop -------------------------------------------------------------------------------------------

;; A part whose command types, and then never ends whatever it is sent. Its own time is long, so that what ends it is Stop.
(define (load-endless!)
  (define at
    (part-folder 'endless '((needs (call (service documents)) (documents read) (documents change))) '(require rackmac/documents rackmac/text rackmac/shell) '(provide start)
                 '(define (hang ctx)
                    (define d (context-document ctx))
                    (define s (call-service 'documents 'read d))
                    (call-service 'documents 'commit-one d (snapshot-version s) (text-change (snapshot-value s) '((0 0 "half "))) (hasheq 'label "Half"))
                    (let loop () (with-handlers ([(lambda (_) #t) void]) (let again () (again))) (loop)))
                 '(define (start grants)
                    (register! 'command 'hang (make-command 'hang hang #:title "Hang" #:help "Never ends."))
                    (register! 'menu-item 'hang (menu-item 'hang 'tools 90 90))
                    ;; Its own key, and the one that stops it.
                    (register! 'key-binding (key-chord "Mod+Alt+8") (invocation-template 'hang '()))
                    (register! 'key-binding (key-chord "Mod+.") (invocation-template 'hang '())))))
  (define-values (manifest hash) (read-part-manifest at))
  (load-part! at #:limits (limits (* 64 1024 1024) 60000 600000 60000) #:approval (make-approval hash 'endless (part-manifest-needs manifest))))

(define endless (load-endless!))
(for ([key '(#\. escape #\.)] [mods (list mod '() mod)] [name '("Command and the full stop, or Control," "Escape" "Stop's key in the Parts window")]
      [in (list (lambda () shell) (lambda () shell) open-parts-window!)])
  (test-case (format "~a ends a part's command that never ends, and the note is as it was" name)
    (define view (open-file! (put! "stop.txt" "whole")))
    (turns)
    (run-from-window! view 'hang)
    (until "the part to type" (lambda () (equal? (text-in view) "half whole")))
    (headless-window-key! (in) key #:mods mods)
    (until "the note to be as it was" (lambda () (equal? (text-in view) "whole")))
    (turns)
    (check-false (unsaved? view))
    ;; and the person goes on
    (check-equal? (run! view 'edit-text '((5 5 " again"))) 'done)
    (check-equal? (text-in view) "whole again")
    (check-equal? (run! view 'undo) 'done)
    (check-equal? (text-in view) "whole")
    (close-all!)))
(define (from-the-menu!)
  (define (items is) (append-map (lambda (i) (cond [(menu-command*? i) (list i)] [(submenu*? i) (items (submenu*-items i))] [else '()])) is))
  ((menu-command*-action (for*/first ([m (in-list (menu-bar*-menus (property (window-menu-strip shell) 'bar)))] [c (in-list (items (bar-menu*-items m)))]
                                      #:when (equal? (menu-label-text (menu-command*-label c)) "Hang")) c))))
(define (from-find-a-command!)
  (headless-window-key! shell #\p #:mods (append mod '(shift)))
  (until "Find a Command" (lambda () (pair? (find-all shell #:role 'dialog))))
  (headless-window-type! shell "Hang")
  (headless-window-key! shell 'enter))
(for ([begin! (list from-the-menu! from-find-a-command! (lambda () (headless-window-key! shell #\8 #:mods (append mod '(alt)))))]
      [where '("a menu" "Find a Command" "its key")])
  (test-case (format "one begun by ~a is stopped too, though its part wanted Stop's key for itself" where)
    (define view (open-file! (put! "begun.txt" "whole")))
    (turns)
    (begin!)
    (until "the part to type" (lambda () (equal? (text-in view) "half whole")))
    (headless-window-key! shell #\. #:mods mod)
    (until "the note to be as it was" (lambda () (equal? (text-in view) "whole")))
    (turns)
    (check-equal? (text-in view) "whole" "Stop's key began nothing")
    (check-false (unsaved? view))
    (type-in-window! view "more ")
    (check-equal? (string-length (text-in view)) 10)
    (close-all!)))
(end-part! endless)

;; ---- the editor ---------------------------------------------------------------------------------------

(define-runtime-path shipped-editor "../../rackmac-parts/editor")
(define (end-shipped-editor!) (unload-owner! (findf (lambda (o) (eq? (owner-id o) 'editor)) (loaded-owners))))

(test-case "the editor's part ends and comes back: no text is lost, and typing and Undo go on"
  (define view (open-file! (put! "editor.txt" "text")))
  (type-in-window! view "one ")
  (define typed (text-in view))
  (end-shipped-editor!)
  (turns)
  (check-equal? (text-in view) typed)
  (check-true (unsaved? view))
  (load-part! shipped-editor)
  (type-in-window! view "two ")
  (check-equal? (string-length (text-in view)) (+ (string-length typed) 4))
  (for ([_ 5] #:unless (equal? (text-in view) "text")) (run! view 'undo))
  (check-equal? (text-in view) "text")
  (close-all!))

(test-case "another's editor that shows nothing is passed over, and Rackmac's own shows the note"
  (define view (open-file! (put! "other.txt" "text")))
  (type-in-window! view "one ")
  (define typed (text-in view))
  (define p
    (load-approved!
     (part-folder 'broken-editor '((provides (service editor)) (needs (view elements) (documents read) (documents change)))
                  '(require rackmac/elements) '(provide start)
                  '(define (start grants) (provide-service! 'editor (lambda (p) (element-view "Broken" (lambda () (error "it shows nothing")))))))))
  (set-setting! 'services.editor 'broken-editor)
  (until "it to be set aside"
         (lambda () (for/or ([r (in-list (recent-reports 50))]) (regexp-match? #rx"set aside until the next start" (report-message r)))))
  (check-equal? (text-in view) typed)
  (type-in-window! view "two ")
  (check-equal? (string-length (text-in view)) (+ (string-length typed) 4))
  (reset-settings! '(services.editor))
  (end-part! p)
  (close-all!))

(test-case "the Find bar fits the smallest window with the folder panel beside the note (#954)"
  (define view (open-file! (put! "narrow.txt" "text and text")))
  (run-from-window! view 'show-panel 'folders)
  (run-from-window! view 'find-in-text)
  (window-resize! shell 420 340)
  (turns)
  (window-run-frame! shell)
  (check-not-false (memq 'folders (dock-panes (shown-layout (current-workspace)))))
  (for ([name '("Find" "Previous" "Next" "Match case" "Close Find" "Replace with" "Replace" "Replace All")])
    (define r (element-absolute-bounds (handle-element (find shell #:name name))))
    (check-true (> (rect-w r) 10) name)
    (check-true (<= 0 (rect-x r) (+ (rect-x r) (rect-w r)) 420) name)
    (check-true (<= 0 (rect-y r) (+ (rect-y r) (rect-h r)) 340) name))
  (close-all!))
