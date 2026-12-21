#lang racket/base
;; Saving a tab and leaving the app: what every document needs whatever its format, so it is core and Base's commands
;; (Save, Save As, Close, Quit) call it. The window's last close and Cmd+Q call `quit-app!` themselves, so the app
;; still quits, asking about unsaved changes and running `before-quit` (Safety's session save), with Base left out.
(require racket/class
         "editor.rkt" "hook.rkt" "mode.rkt" "host.rkt"
         (only-in "buffer.rkt" claimed-engine-language)
         (only-in "document-view.rkt" buffer-document))
(provide confirm-save-changes ask-save choose-save-path save-buffer-as! confirm-save-a-copy save-buffer! ask-close
         confirm-close-buffer? confirm-quit? quit-app!)

;; "Save changes to X?" -> 'save, 'discard or 'cancel: the OS's alert, through Rally's host
;; (host.rkt). A parameter so tests and scripts can answer without it.
(define confirm-save-changes
  (make-parameter
   (lambda (b)
     (case (ask-choice/modal (format "Save changes to ~a?" (send b get-name)) '("Save" "Don't Save" "Cancel")
                             #:title "Rackmac" #:default 0)
       [(0) 'save] [(1) 'discard] [else 'cancel]))))
(define (ask-save b) ((confirm-save-changes) b))

;; The name to save under, or #f: the OS's save dialog, through Rally's host. A parameter so tests and
;; scripts can answer without it.
(define choose-save-path
  (make-parameter
   (lambda (b dir)
     (define r (choose-file/modal 'save #:title "Save as" #:directory dir #:name (send b get-name)))
     (and r (car r)))))

(define (save-buffer-as! b)
  (define dir (and (send b get-path) (let-values ([(base n d?) (split-path (send b get-path))]) base)))
  (define p ((choose-save-path) b dir))
  (and p
       (begin (send b save-to! p)
              (send b set-mode! (save-as-mode b p))
              (message "Saved ~a" p)
              #t)))

;; The Language a tab takes on after Save As to p: the one for p's name, as a file of it would open. In
;; the new engine, a code Language is a child of its text% one (lang-code-engine.rkt), which `mode-for-path`
;; names: a tab already in that child, or one that the claimers send there, goes to the child, which
;; brings its document along; any other Language as before (Markdown's engine Language, a sibling, does
;; not take over a plain-text document on a mode change, so it is not asked here).
(define (save-as-mode b p)
  (define cur (send b get-mode))
  (define m (mode-for-path p))
  (define (child-of-m? n) (and n (memq m (map mode-name (mode-chain n))) #t))
  (cond [(not m) cur]
        [(child-of-m? cur) cur]
        [else (let ([claimed (claimed-engine-language p m)]) (if (child-of-m? claimed) claimed m))]))

;; rd-save (docs/RICH-DOCUMENTS-DESIGN.md §0): a document that owns its state (a .docx) may refuse to write
;; its file: read-only, open in Word, or changed on disk since it was read. "Save a Copy" then asks for
;; another name and moves the tab to it, so the person keeps working and the original is untouched.
;; -> 'copy or 'cancel. A parameter so tests and scripts can answer without the native dialog.
(define confirm-save-a-copy
  (make-parameter
   (lambda (b reason)
     (case (ask-choice/modal (format "~a was not saved: ~a" (send b get-name) reason) '("Save a Copy…" "Cancel")
                             #:title "Rackmac" #:default 0)
       [(0) 'copy] [else 'cancel]))))

;; The reason the document behind tab `b` refuses to write its file, or #f (every note, text or code file).
(define (save-refusal b)
  (define doc (buffer-document b))
  (and (not (eq? doc b))
       (object-method-arity-includes? doc 'save-refusal 0)
       (send doc save-refusal)))

(define (save-buffer! b)
  (cond [(send b get-path)
         (define why (save-refusal b))
         (cond
           [why
            (message "~a was not saved: ~a" (send b get-name) why)
            (and (eq? ((confirm-save-a-copy) b why) 'copy) (save-buffer-as! b))]
           [else
            (send b save-to! (send b get-path))
            (message "Saved ~a" (path->string (send b get-path)))
            #t])]
        [else (save-buffer-as! b)]))

;; 'ok (nothing to lose, or saved), 'discard (Don't Save) or #f (Cancel, or the save failed).
(define (ask-close b)
  (cond [(not (send b is-modified?)) 'ok]
        [else (case (ask-save b)
                [(save) (and (save-buffer! b) 'ok)]
                [(discard) 'discard]
                [else #f])]))

;; #t when it is fine to discard/close `b` (saving first if the user asks).
;; Don't Save means discard, as in Word and Pages: recovery drops its snapshot too
;; (recovery.rkt); only a crash or a kill leaves one behind.
(define (confirm-close-buffer? b)
  (case (ask-close b)
    [(ok) #t]
    [(discard) (run-hook 'changes-discarded b) #t]
    [else #f]))

;; Don't Save answers are only acted on once the whole quit is confirmed: a Cancel on a later
;; document keeps every document open, and those must keep their recovery snapshots (#76).
(define (confirm-quit?)
  (define discarded '())
  (define ok?
    (for/and ([b (in-list (unsaved-buffers))])
      (set-current-buffer! b)
      (case (ask-close b)
        [(ok) #t]
        [(discard) (set! discarded (cons b discarded)) #t]
        [else #f])))
  (when ok? (for ([b (in-list (reverse discarded))]) (run-hook 'changes-discarded b)))
  ok?)


;; Quit: ask about every unsaved tab, run `before-quit`, exit. False when the person cancels.
(define (quit-app!)
  (when (confirm-quit?) (run-hook 'before-quit) (exit 0)))
