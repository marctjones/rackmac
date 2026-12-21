#lang racket/base
;; <config>/shortcuts.rkt, in `#lang rackmac/keymap` (#916 (old text-first surfaces design §3.2),
;; `tfs-keymap-lang`): the shortcuts a person sets, as a file they can read, comment and keep.
;;
;;   #lang rackmac/keymap
;;   ;; Dates go in every memo.
;;   ("Mod-Shift-d" insert-date)
;;   ("Mod-Shift-b" toggle-bold markdown-mode)     ; only in notes
;;
;; The text is the truth, as with settings: Rackmac parses it (rackmac/settings/grammar.rkt, with
;; rackmac/keymap/shape.rkt's entry shape) and never runs it; a change from Rackmac is a patch to
;; one entry (save-shortcut!), so comments and order survive. Precedence: the built-in keys, then
;; this file, then init.rkt's bind-key!, which is code and wins; a shortcut init.rkt sets cannot be
;; changed here, and says so with its line ("Set by init.rkt, line 12").
;;
;; The file's bindings are made under an extension of their own, so a reload undoes exactly them.
;; app.rkt loads the file before init.rkt; saving its tab, or save-shortcut!, loads it again.
(require racket/class racket/file racket/list racket/string
         "../../settings/grammar.rkt" "../../keymap/shape.rkt" "../../keymap.rkt" "../../mode.rkt" "../../owner.rkt" "../../hook.rkt"
         "../../platform.rkt" "../../definition-site.rkt" "../../editor.rkt" "../../text-first.rkt" "../../show-definition.rkt" "../../patch.rkt")
(provide shortcuts-file-path shortcuts-file-header load-shortcuts-file! shortcut-file-entries
         shortcut-code-site shortcut-locked-reason save-shortcut! remove-shortcut!
         parse-shortcuts)

(define (shortcuts-file-path) (build-path (config-dir) "shortcuts.rkt"))

(define shortcuts-file-header
  (string-append keymap-lang-line "\n"
                 ";; Your keyboard shortcuts: (\"keys\" command), or (\"keys\" command language) for one\n"
                 ";; Language. Rackmac changes entries here in place and keeps your comments.\n"))

(define (parse-shortcuts text) (parse-settings text #:lang-line keymap-lang-line #:shape binding-shape))

(define (shortcut-name keys language) (cons (parse-key-sequence keys) language))

(define loaded #f)   ; the extension the file's bindings were made under, or #f

;; The entries now in effect: (list keys-list command language line), in file order.
(define current-entries '())
(define (shortcut-file-entries) current-entries)

(define (line-of text pos) (add1 (for/sum ([c (in-string text 0 (min pos (string-length text)))]) (if (char=? c #\newline) 1 0))))

;; Reads the file (its open tab first) and makes its bindings, undoing the previous load's. A
;; problem (a line that is not a shortcut) is said in the Activity log with its line; the rest of
;; the file still applies. Returns the problems' messages.
(define (load-shortcuts-file!)
  (when loaded (unload-extension! loaded) (set! loaded #f))
  (define path (shortcuts-file-path))
  (define text (text-first-read path))
  (set! current-entries '())
  (cond
    [(not text) '()]
    [else
     (define p (parse-shortcuts text))
     (define e (make-extension "shortcuts.rkt" path))
     (parameterize ([current-extension e])
       (for ([en (in-list (parsed-entries p))]
             #:when (eq? en (parsed-entry p (entry-name en))))     ; the last of a repeated shortcut counts
         (define keys (car (entry-name en)))
         (define language (cdr (entry-name en)))
         ;; the keys as the file writes them: the entry's first datum
         (define written (car (read (open-input-string (substring text (entry-start en) (entry-end en))))))
         (keymap-bind! (if language (mode-user-keymap language) global-keymap) written (entry-value en))
         (set! current-entries (append current-entries
                                       (list (list keys (entry-value en) language (line-of text (entry-start en))))))))
     (set! loaded e)
     (for/list ([pr (in-list (parsed-problems p))])
       (define msg (format "shortcuts.rkt, line ~a: ~a" (line-of text (problem-start pr)) (problem-message pr)))
       (log-message "~a" msg)
       msg)]))

;; Where code (init.rkt's bind-key!) set this shortcut, or #f.
(define (shortcut-code-site keys #:mode [language #f])
  (definition-site 'shortcut (shortcut-name keys language)))

;; Why the shortcut cannot be changed in the file ("Set by init.rkt, line 12"), or #f.
(define (shortcut-locked-reason keys #:mode [language #f])
  (define loc (shortcut-code-site keys #:mode language))
  (and loc (format "Set by ~a" (site-label loc))))

;; Writes ("keys" command) to the file, patching that one entry (or adding it), then loads the file
;; again. Returns #t, or the reason it was refused (code set the shortcut).
(define (save-shortcut! keys command #:mode [language #f])
  (or (shortcut-locked-reason keys #:mode language)
      (patch-file! (lambda (p)
                     (set-value-edits p (shortcut-name keys language) command
                                      #:header shortcuts-file-header
                                      #:entry-line (lambda (name v) (keymap-entry-line keys v language)))))))

;; Removes the shortcut's entry, with the comments that belong to it. #t, or the refusal's reason.
(define (remove-shortcut! keys #:mode [language #f])
  (or (shortcut-locked-reason keys #:mode language)
      (patch-file! (lambda (p) (remove-entry-edits p (shortcut-name keys language))))))

(define (patch-file! edits-for)
  (define path (shortcuts-file-path))
  (define text (or (text-first-read path) ""))
  (define p (parse-shortcuts text))
  (cond
    [(not (parsed-ok? p)) "shortcuts.rkt could not be read, so it was left as it is"]
    [else
     (define es (edits-for p))
     (unless (null? es)
       (make-directory* (config-dir))
       (text-first-write! path (apply-edits text es) es))
     (load-shortcuts-file!)
     #t]))

;; At launch, before the person's init.rkt and ext/ load, so a bind-key! there wins over this file (hook.rkt's
;; launch-before-extensions; app.rkt's launch-documents!).
(add-hook! 'launch-before-extensions (lambda () (load-shortcuts-file!) (void)))

;; A shortcuts.rkt tab, saved: its shortcuts take effect.
(add-hook! 'after-save
           (lambda (b)
             (define p (send b get-path))
             (when (and p (equal? (simplify-path (path->complete-path p))
                                  (simplify-path (path->complete-path (shortcuts-file-path)))))
               (load-shortcuts-file!))))
