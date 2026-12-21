#lang racket/base
;; <config>/toolbar.rkt, in `#lang rackmac/toolbar` (the old text-first surfaces design §11 (git history),
;; `tfs-toolbar-layout`): the buttons a person added to the toolbar and the ones they took off.
;;
;;   #lang rackmac/toolbar
;;   (insert-date add)                  ; Insert Date, in a group of its own
;;   (redo hide)                        ; Undo is enough
;;   (toggle-bold add markdown-mode)    ; only in notes
;;
;; The text is the truth, as with settings and shortcuts: parsed (rackmac/settings/grammar.rkt with
;; rackmac/toolbar/shape.rkt), never run; Add to Toolbar… and Remove from Toolbar patch one entry,
;; so comments and order survive. The layout is an overlay the toolbar applies
;; (set-toolbar-layout!), so it never disturbs the buttons extensions add. app.rkt loads the file
;; at launch; saving its tab, or a change from Rackmac, loads it again.
(require racket/class racket/file racket/list racket/string
         "../../settings/grammar.rkt" "../../toolbar/shape.rkt" "../../toolbar.rkt" "../../command.rkt" "../../hook.rkt"
         "../../platform.rkt" "../../editor.rkt" "../../text-first.rkt" "../../patch.rkt" "../../picker.rkt")
(provide toolbar-file-path toolbar-file-header load-toolbar-layout! parse-toolbar-layout
         toolbar-layout-set! toolbar-layout-forget!)

(define (toolbar-file-path) (build-path (config-dir) "../../toolbar.rkt"))

(define toolbar-file-header
  (string-append toolbar-lang-line "\n"
                 ";; Your toolbar: (command add) adds a button, (command hide) takes one off; a Language after\n"
                 ";; it limits that to one Language. Rackmac changes entries here in place and keeps your comments.\n"))

(define (parse-toolbar-layout text) (parse-settings text #:lang-line toolbar-lang-line #:shape layout-shape))

(define (line-of text pos) (add1 (for/sum ([c (in-string text 0 (min pos (string-length text)))]) (if (char=? c #\newline) 1 0))))

;; Reads the file (its open tab first) and sets the layout; a line that is not an entry is said in
;; the Activity log and skipped. Returns the problems' messages.
(define (load-toolbar-layout!)
  (define text (text-first-read (toolbar-file-path)))
  (define p (parse-toolbar-layout (or text "")))
  (define counted (for/list ([en (in-list (parsed-entries p))] #:when (eq? en (parsed-entry p (entry-name en)))) en))
  (set-toolbar-layout! (for/list ([en counted] #:when (eq? (entry-value en) 'add)) (entry-name en))
                       (for/list ([en counted] #:when (eq? (entry-value en) 'hide)) (entry-name en)))
  (for/list ([pr (in-list (if text (parsed-problems p) '()))])
    (define msg (format "toolbar.rkt, line ~a: ~a" (line-of text (problem-start pr)) (problem-message pr)))
    (log-message "~a" msg)
    msg))

;; what: 'add or 'hide. Patches that one entry (or adds it) and loads the layout again. #t, or why not.
(define (toolbar-layout-set! command what #:mode [language #f])
  (patch-file! (lambda (p) (set-value-edits p (cons command language) what
                                            #:header toolbar-file-header
                                            #:entry-line (lambda (n v) (toolbar-entry-line command v language))))))

;; Removes the command's entry, so the toolbar is as Rackmac and extensions make it. #t, or why not.
(define (toolbar-layout-forget! command #:mode [language #f])
  (patch-file! (lambda (p) (remove-entry-edits p (cons command language)))))

(define (patch-file! edits-for)
  (define path (toolbar-file-path))
  (define text (or (text-first-read path) ""))
  (define p (parse-toolbar-layout text))
  (cond
    [(not (parsed-ok? p)) "toolbar.rkt could not be read, so it was left as it is"]
    [else
     (define es (edits-for p))
     (unless (null? es)
       (make-directory* (config-dir))
       (text-first-write! path (apply-edits text es) es))
     (load-toolbar-layout!)
     #t]))

;; ---- commands -------------------------------------------------------------------------------

;; Which command to add: a choice over the commands with a title, each with its menu beside it. The
;; list is made when the command asks, since commands come and go (extensions).
(define (toolbar-command-rows)
  (for/list ([c (in-list (sort (filter command-title (all-commands)) string<? #:key command-title))])
    (list (command-title c) (or (command-menu c) "") (command-name c))))

(define-command (add-to-toolbar [name (ask-choice "Command" toolbar-command-rows #:describe "a command")])
  #:aliases ("customize toolbar" "toolbar button" "add button")
  #:help "Put a button for a command on the toolbar."
  #:title "Add to Toolbar…" #:menu #f
  (when (memq name (map car (toolbar-layout-hidden))) (toolbar-layout-forget! name))
  (unless (for/or ([g (toolbar-items-for (send (current-buffer) get-mode))])
            (memq name (map toolbar-item-command g)))
    (toolbar-layout-set! name 'add)))

;; Remove from Toolbar, on a button's right-click (rackmac/ui/toolbar-panel.rkt): a button the
;; person added is forgotten; any other is hidden.
(define (remove-from-toolbar! name)
  (if (memq name (map car (toolbar-layout-added)))
      (toolbar-layout-forget! name)
      (toolbar-layout-set! name 'hide)))
(provide remove-from-toolbar!)
(toolbar-remove-handler remove-from-toolbar!)

;; At launch, before the person's init.rkt and ext/ load (hook.rkt's launch-before-extensions).
(add-hook! 'launch-before-extensions (lambda () (load-toolbar-layout!) (void)))

;; A toolbar.rkt tab, saved: its layout takes effect.
(add-hook! 'after-save
           (lambda (b)
             (define p (send b get-path))
             (when (and p (equal? (simplify-path (path->complete-path p))
                                  (simplify-path (path->complete-path (toolbar-file-path)))))
               (load-toolbar-layout!))))
