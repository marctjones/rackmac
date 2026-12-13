#lang racket/base
;; Global editor state: the buffer list, the current buffer, the echo area and the
;; Activity log (Emacs: *Messages*), plus small text helpers that user code can call.
(require racket/class racket/list racket/string racket/path
         "buffer.rkt" "hook.rkt" "mode.rkt" "modes.rkt" "document-view.rkt"
         (only-in "buffer-caret.rkt" text-model-document buffer-text buffer-selection-or-false))
(provide current-buffer set-current-buffer! current-document all-buffers visible-buffers messages-buffer?
         no-document-open? placeholder-buffer?
         reopen-closed-tab! closed-tab-paths reload-buffer! set-tab-order!
         new-buffer! open-file! kill-buffer! find-buffer-by-path unique-name
         message log-message messages-buffer show-messages!
         ui-parent set-ui-parent!
         buffer-string selection-string buffer-modified?
         unsaved-buffers)

(define buffers '())
(define current #f)
(define parent-window #f)
(define (ui-parent) parent-window)
(define (set-ui-parent! w) (set! parent-window w))

(define (all-buffers) buffers)
(define (visible-buffers) (filter (lambda (b) (send b is-shown?)) buffers))

(define (unique-name base)
  (let loop ([n 1])
    (define candidate (if (= n 1) base (format "~a<~a>" base n)))
    (if (for/or ([b buffers]) (equal? (send b get-name) candidate)) (loop (add1 n)) candidate)))

(define (new-buffer! [name "untitled"] #:mode [mode 'text-mode] #:shown? [shown? #t])
  (define b (new buffer% [name (unique-name name)]))
  ;; Register first: hooks fired by set-mode! (e.g. the status bar) call `current-buffer`,
  ;; which must find this buffer instead of creating another scratch buffer forever.
  (set! buffers (append buffers (list b)))
  (send b set-mode! mode)
  (send b set-shown! shown?)
  (run-hook 'buffers-changed)
  b)

;; #277 start-view: nothing is auto-created and shown any more when the last document closes
;; (that used to be a Scratch Pad, which made every empty window a Racket document -- #288).
;; `current-buffer` still always returns *something*, so every `(t)`-style caller keeps
;; working, but the fallback is a hidden, unnamed placeholder; the frame shows the start
;; screen instead of this placeholder whenever there is no real document (no-document-open?).
(define placeholders (make-weak-hasheq))       ; buffer -> #t: never a real document
(define (placeholder-buffer? b) (hash-ref placeholders b #f))
(define (no-document-open?) (null? (visible-buffers)))

(define (current-buffer)
  (unless current
    (set! current (or (let ([vs (visible-buffers)]) (and (pair? vs) (car vs)))
                      (let ([b (new-buffer! "untitled" #:shown? #f)])
                        (hash-set! placeholders b #t)
                        b))))
  current)

;; What commands edit (document.rkt's document<%>, REPLAN §6): the current tab's document. That
;; is the buffer itself, unless its Language attached a document a model owns (document-view.rkt).
(define (current-document) (buffer-document (current-buffer)))

(define (set-current-buffer! b)
  (set! current b)
  (run-hook 'current-buffer-changed b))

(define (find-buffer-by-path p)
  (for/first ([b buffers] #:when (and (send b get-path) (equal? (send b get-path) p))) b))

(define (open-file! path)
  (define p (simplify-path (path->complete-path path)))
  (or (find-buffer-by-path p)
      (let ([b (new-buffer! (let-values ([(base name dir?) (split-path p)]) (path->string name)))])
        (cond [(file-exists? p)
               (send b load-path! p)
               ;; a read-only file's note is its read-only reason, which the status bar's Read-only
               ;; indicator shows (read-only-status.rkt); said here too, it would be said twice
               (define note (send b local-ref 'file-note #f))
               (when (and note (not (send b read-only-reason))) (message "~a: ~a" (send b get-name) note))
               (when (send b large?)
                 (message "~a is a large file, so syntax coloring is off for it." (send b get-name)))]
              [else (send b set-mode! (or (mode-for-path p) 'text-mode))])   ; a new file still gets its Language
        (send b set-path! p)
        (run-hook 'after-open-file b)          ; recents.rkt (#274) records path/time/cursor here
        b)))

;; Re-read a document from its file, keeping the cursor near where it was. Returns #f
;; (and changes nothing) if the document has no file or the file is gone.
(define (reload-buffer! b)
  (define p (send b get-path))
  (cond
    [(not (and p (file-exists? p))) #f]
    [else
     (define pos (send b get-start-position))
     (send b load-path! p)
     (send b set-position (min pos (send b last-position)))
     (run-hook 'after-reload b)             ; external-change.rkt (#79) notes the file's new state
     (run-hook 'buffers-changed)
     #t]))

;; Reorder the visible buffers (tabs) to `order`; hidden buffers keep their places after them.
(define (set-tab-order! order)
  (unless (equal? (sort (map eq-hash-code order) <) (sort (map eq-hash-code (visible-buffers)) <))
    (raise-argument-error 'set-tab-order! "a permutation of the visible buffers" order))
  (set! buffers (append order (filter (lambda (b) (not (memq b order))) buffers)))
  (run-hook 'buffers-changed))

;; Paths of closed tabs, most recent first, for Reopen Closed Tab (as in Chrome).
(define closed '())
(define (closed-tab-paths) closed)
(define (reopen-closed-tab!)
  (let loop ()
    (cond [(null? closed) #f]
          [else (define p (car closed))
                (set! closed (cdr closed))
                (if (file-exists? p) (let ([b (open-file! p)]) (set-current-buffer! b) b) (loop))])))

;; Closing picks the nearest visible neighbour, never a hidden buffer. The Activity log is
;; only hidden, never destroyed, so messages keep going somewhere.
(define (kill-buffer! b)
  (cond
    [(messages-buffer? b)
     (send b set-shown! #f)
     (when (eq? b current) (set! current #f) (set-current-buffer! (current-buffer)))]
    [else
     (run-hook 'before-close-buffer b)         ; recents.rkt (#274) records the final cursor here
     (when (send b get-path) (set! closed (cons (send b get-path) (remove (send b get-path) closed))))
     (define vs (visible-buffers))
     (define i (or (index-of vs b) 0))
     (define rest (remq b vs))
     (set! buffers (remq b buffers))
     (when (eq? b current)
       (set! current (and (pair? rest) (list-ref rest (min i (sub1 (length rest))))))
       (set-current-buffer! (current-buffer)))])       ; falls back to the hidden placeholder if none are left
  (run-hook 'buffers-changed))

(define (unsaved-buffers)
  (filter (lambda (b) (and (send b is-modified?) (send b is-shown?))) buffers))

;; ---- messages ------------------------------------------------------------

(define messages #f)
(define (messages-buffer? b) (and messages (eq? b messages)))
(define (messages-buffer)
  (unless messages
    (set! messages (new-buffer! "Activity" #:shown? #f)))
  messages)

(define (message fmt . args)
  (define s (apply log-message* fmt args))
  (run-hook 'echo (let ([lines (string-split s "\n")])
                    (cond [(null? lines) ""]
                          [(null? (cdr lines)) (car lines)]
                          [else (string-append (car lines) " …")]))))

;; Record in the Activity log only, without interrupting the user in the status bar.
(define (log-message fmt . args) (void (apply log-message* fmt args)))
(define (log-message* fmt . args)
  (define s (apply format fmt args))
  (define mb (messages-buffer))
  (send mb insert (string-append s "\n") (send mb last-position))
  (send mb set-modified #f)
  s)

(define (show-messages!)
  (define mb (messages-buffer))
  (send mb set-shown! #t)
  (set-current-buffer! mb))

;; Errors from hooks, commands and the init file land in the Activity log and the echo area.
(error-reporter
 (lambda (who e)
   (message "~a: ~a" who (if (exn? e) (exn-message e) e))))

;; ---- helpers for scripts --------------------------------------------------

;; buffer-string is position-aligned (find reports offsets into it); selection-string is the
;; selection as the file holds it (#292). A tab in the new engine holds no text% copy: both read its
;; document (buffer-caret.rkt).
(define (buffer-string [b (current-buffer)])
  (if (text-model-document b) (buffer-text b) (send b document-text #:keep-positions? #t)))
(define (selection-string [b (current-buffer)])
  (cond
    [(text-model-document b) (define sel (buffer-selection-or-false b)) (buffer-text b (car sel) (cdr sel))]
    [else (send b document-text (send b get-start-position) (send b get-end-position))]))
(define (buffer-modified? [b (current-buffer)]) (send b is-modified?))
