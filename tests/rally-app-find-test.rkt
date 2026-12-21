#lang racket/base
;; The find bar and the file-changed banner in the app on Rally (rackmac/rally-app.rkt), on Rally's
;; headless host (#783, #791): Edit > Find opens the bar below the document with the keyboard in
;; its field, typing searches, Return and Shift-Return step, Escape closes it and gives the document
;; the keyboard back; Find and Replace replaces; a file changed on disk behind an edited document
;; shows the banner when the window comes back to the front, and its buttons answer it.
(require "no-front.rkt")
(require "isolated-home.rkt")
(void (putenv "RALLY_HOST" "headless"))
(require rackunit racket/class racket/file racket/list racket/string racket/runtime-path)

;; required after RALLY_HOST is set: the host is chosen when rally/host/window.rkt is instantiated
(define-runtime-path rally-app-module "../rackmac/rally-app.rkt")
(define-runtime-path host-module "../rally/host/window.rkt")
(define-runtime-path root-module "../rally/root.rkt")
(define-runtime-path element-module "../rally/element.rkt")
(define-runtime-path signal-module "../rally/signal.rkt")
(define-runtime-path field-module "../rally/elements/text-field.rkt")
(define-runtime-path menu-module "../rally/menu-bar.rkt")
(define-runtime-path eval-module "../rackmac/eval.rkt")
(define-runtime-path editor-module "../rackmac/editor.rkt")
(define-runtime-path engine-module "../rackmac/text-engine/document.rkt")
(define-runtime-path geom-module "../rally/geom.rkt")
(define-runtime-path saving-module "../rackmac/saving.rkt")
(define-runtime-path bars-module "../rackmac/window-bars.rkt")
(define (from m) (lambda (name) (dynamic-require m name)))
(define app (from rally-app-module))
(define geom (from geom-module))
(define host (from host-module))
(define rally (from root-module))
(define el (from element-module))
(define sig (from signal-module))
(define field (from field-module))
(define mb (from menu-module))
(define editor (from editor-module))
;; the extensions' own instances, as the loader loaded them
(define (find-ref sym) ((dynamic-require eval-module 'extension-ref) "find" sym))
(define (change-ref sym) ((dynamic-require eval-module 'extension-ref) "session-and-file-changes" sym))

(define dir (make-temporary-file "rally-app-find~a" 'directory))
(define file (build-path dir "note.txt"))
(call-with-output-file file (lambda (out) (void (write-string "cat dog cat bird\n" out))))

;; 1200 wide: the Library's sidebar takes the left pane, and at the default width the bar does not fit
;; the rest (its field is 0 wide and Close is past the window's edge, #823)
(define win ((app 'open-rally-app) file #:width 1200))
(define (root) ((host 'window-root) win))
(define (step!) ((host 'run-host-step!) #:timeout 0) ((host 'window-run-frame!) win))
(define (key! k #:mods [mods '()]) ((rally 'root-key!) (root) 'key-down k #:mods mods) (step!))
(define (type! s) (for ([c (in-string s)]) (key! c)))
(define (focused) ((rally 'root-focused) (root)))

(define (menu-item menu-title label)
  (define m (for/first ([m (in-list ((mb 'menu-bar*-menus) ((app 'rally-app-menu-bar))))]
                        #:when (equal? ((mb 'bar-menu*-label) m) menu-title))
              m))
  (for/first ([i (in-list ((mb 'bar-menu*-items) m))]
              #:when (and ((mb 'menu-command*?) i) (equal? ((mb 'menu-command*-label) i) label)))
    i))
(define (choose! menu-title label) (((mb 'menu-command*-action) (menu-item menu-title label))) (step!))

(define (bar) ((find-ref 'main-find-bar)))
(define (session) ((find-ref 'find-bar-session) (bar)))
(define (part name) (hash-ref ((find-ref 'find-bar-view-parts) ((find-ref 'find-bar-element) (bar))) name))
(define (count-text) ((sig 'signal-ref) ((find-ref 'find-session-count) (session))))
(define (count-role) ((sig 'signal-ref) ((find-ref 'find-session-count-role) (session))))
(define (in-window? e) (eq? ((el 'element-root) e) ((rally 'root-element) (root))))
;; in the window and shown there: a control the keyboard can reach
(define (showing? e) (and (in-window? e) ((el 'element-focusable?) e)))
(define (doc) ((editor 'current-buffer)))
(define (text) ((editor 'buffer-string) (doc)))
(define (selection) (let ([b ((editor 'current-document))]) (list (send b get-start-position) (send b get-end-position))))
(define (engine-document-of b) ((dynamic-require engine-module 'engine-document-of) b))
;; a click in the middle of an element, as the person makes it
(define (click! e)
  (define b ((el 'element-absolute-bounds) e))
  (define-values (x y) (values (+ ((geom 'rect-x) b) (/ ((geom 'rect-w) b) 2)) (+ ((geom 'rect-y) b) (/ ((geom 'rect-h) b) 2))))
  ((rally 'root-pointer!) (root) 'pointer-down x y)
  ((rally 'root-pointer!) (root) 'pointer-up x y)
  (step!))

(test-case "Edit > Find opens the bar below the document, the keyboard in its field"
  (step!)
  (check-false (in-window? (part 'find-field)) "the bar starts hidden")
  (choose! "Edit" "Find…")
  (check-true (in-window? (part 'find-field)))
  (check-eq? (focused) (part 'find-field)))

(test-case "typing searches; the count says how many, in the accent colour"
  (type! "cat")
  (check-equal? ((field 'text-field-value) (part 'find-field)) "cat")
  (check-equal? (count-text) "2 matches")
  (check-eq? (count-role) 'accent)
  (type! "x")
  (check-equal? (count-text) "No matches")
  (check-eq? (count-role) 'error)
  (key! 'backspace)
  (check-equal? (count-text) "2 matches"))

(test-case "Return steps forward, Shift-Return back, and the match is selected"
  (key! 'enter)
  (check-equal? (count-text) "2 of 2")
  (check-equal? (selection) '(8 11))
  (key! 'enter)
  (check-equal? (count-text) "Wrapped · 1 of 2")
  (check-equal? (selection) '(0 3))
  (key! 'enter #:mods '(shift))
  (check-equal? (count-text) "Wrapped · 2 of 2")
  (check-eq? (focused) (part 'find-field) "stepping leaves the keyboard in the field"))

(test-case "Find again from the field keeps the query and selects it"
  (choose! "Edit" "Find…")
  (check-equal? ((field 'text-field-value) (part 'find-field)) "cat")
  (type! "dog")
  (check-equal? ((field 'text-field-value) (part 'find-field)) "dog" "typing replaced the selected query")
  (check-equal? (count-text) "1 match"))

(test-case "Escape closes the bar and gives the document the keyboard"
  (key! 'escape)
  (check-false (in-window? (part 'find-field)))
  (check-not-eq? (focused) (part 'find-field))
  (check-not-false (focused) "the document has it"))

(test-case "Find and Replace: Replace All changes every match in one step"
  (choose! "Edit" "Find and Replace…")
  (check-true (showing? (part 'replace-field)))
  (check-eq? (focused) (part 'find-field))
  (type! "cat")
  (key! 'tab)
  (check-not-eq? (focused) (part 'find-field) "Tab leaves the find field")
  ((rally 'root-focus!) (root) (part 'replace-field))
  (type! "cow")
  (click! (part 'replace-all))
  (check-equal? (text) "cow dog cow bird\n")
  (check-equal? (count-text) "No matches")
  (choose! "Edit" "Undo")
  (check-equal? (text) "cat dog cat bird\n" "one undo step")
  (choose! "Edit" "Redo")
  (check-equal? (text) "cow dog cow bird\n")
  ((field 'set-text-field-value!) (part 'find-field) "")
  (step!))

(test-case "Advanced shows the regular expression option; a bad pattern says so in the error colour"
  (check-false (showing? (part 'regex)))
  (click! (part 'advanced))
  (check-true (showing? (part 'regex)))
  (click! (part 'regex))
  ((rally 'root-focus!) (root) (part 'find-field))
  (type! "c(o")
  (check-eq? (count-role) 'error)
  (key! 'backspace) (key! 'backspace)
  (type! "|b")   ; c|b: cow, cow, bird
  (check-equal? (count-text) "3 matches"))

(test-case "the close button hides the bar and clears the highlights"
  (click! (part 'close))
  (check-false (in-window? (part 'find-field)))
  (check-equal? (send (engine-document-of (doc)) kind-mark-ranges 'match) '()))

;; ---- the file-changed banner ---------------------------------------------------------------------

(define (banner) ((change-ref 'main-change-banner)))
(define (banner-text) ((change-ref 'change-banner-current-text) (banner)))
(define (banner-labels) ((change-ref 'change-banner-current-labels) (banner)))
(define (write-file! s)
  (sleep 0.01)   ; a different modify time, in nanoseconds
  (call-with-output-file file #:exists 'truncate (lambda (out) (void (write-string s out)))))
(define (activate!) ((host 'headless-activate!) win #t) (step!) (step!))

(test-case "an unedited document whose file changed is reloaded when the window comes to the front"
  ((dynamic-require saving-module 'save-buffer!) (doc))
  (write-file! "changed outside\n")
  (activate!)
  (check-equal? (text) "changed outside\n")
  (check-equal? (banner-text) "" "no question to ask"))

(test-case "an edited one gets the banner, above the document, and Keep Mine answers it"
  ;; an edit straight to the document: after a reload the window still shows the old one (rackmac#807)
  (send ((editor 'current-document)) insert "Z" 0 0)
  (check-equal? (text) "Zchanged outside\n")
  (write-file! "changed again\n")
  (activate!)
  (check-true (string-contains? (banner-text) "was changed by another program"))
  (check-equal? (banner-labels) '("Reload" "Keep Mine" "Compare…"))
  ((change-ref 'change-banner-do-action!) (banner) 'keep-mine)
  (step!)
  (check-equal? (banner-text) "")
  (check-equal? (text) "Zchanged outside\n" "the edits stay"))

(test-case "a deleted file: the banner offers Save, and the status line says so"
  (delete-file file)
  (activate!)
  (check-true (string-contains? (banner-text) "was deleted or moved"))
  (check-equal? (banner-labels) '("Save" "Save As…" "Dismiss"))
  (check-equal? ((dynamic-require bars-module 'tab-note) (doc)) "deleted" "the status line's note"))

(test-case "the app ran without loading racket/gui"
  (check-false (module-declared? 'racket/gui/base #f)))
