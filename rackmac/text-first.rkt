#lang racket/base
;; Reading and patching a text-first file (docs/TEXT-FIRST-SURFACES-DESIGN.md §2): the file is the
;; truth, but when it is open in a tab, the tab is the text a change is computed from and the place
;; the patch goes, as one undo step, so a change from a dialog or a panel never fights an edit the
;; person is making there. A tab with no unsaved changes is saved at once, so the change applies
;; immediately and the tab does not suddenly show as unsaved; one with unsaved edits waits for the
;; person's Save. Used by the settings file (rackmac/ui/settings-dialog.rkt) and by panels' document
;; views once the window draws them (rackmac#774).
(require racket/class racket/file "editor.rkt" "patch.rkt" (only-in "buffer-caret.rkt" buffer-text))
(provide text-first-read text-first-write! text-first-tab)

(define (text-first-tab path) (find-buffer-by-path (simplify-path (path->complete-path path))))

;; The text now: the tab's if the file is open, else the file's, else #f.
(define (text-first-read path)
  (define b (text-first-tab path))
  (cond [b (buffer-text b)]
        [(file-exists? path) (file->string path)]
        [else #f]))

;; Puts the patch where text-first-read will find it: into the tab, else the file, atomically.
(define (text-first-write! path new-text edits)
  (define b (text-first-tab path))
  (cond
    [b (define clean? (not (send b is-modified?)))
       ;; into whichever engine the tab is in (patch.rkt goes to an engine tab's document)
       (unless (apply-edits! b edits)
         (error 'text-first-write! "~a is open and cannot be edited: ~a"
                (send b get-name) (or (send b read-only-reason) "it is locked")))
       (when clean? (send b save-to! (send b get-path)))]
    [else
     (define-values (dir name d?) (split-path (path->complete-path path)))
     (make-directory* dir)
     (call-with-atomic-output-file path (lambda (out tmp) (write-string new-text out) (void)))]))
