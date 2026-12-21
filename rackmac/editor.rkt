#lang racket/base
;; Global editor state: the buffer list, the current buffer, the echo area and the
;; Activity log (Emacs: *Messages*), plus small text helpers that user code can call.
(require racket/class racket/list racket/string racket/path racket/runtime-path
         "buffer.rkt" "hook.rkt" "mode.rkt" "modes.rkt" "document-view.rkt"
         (only-in "command.rkt" set-command-context-capturer! current-command-context command-contexts
                  call-with-command-context)
         (only-in "document.rkt" text-model<%>)
         (only-in "owner.rkt" register-undo! current-extension)
         (only-in "buffer-caret.rkt" text-model-document buffer-text buffer-selection-or-false))
(provide prepare-open! current-buffer set-current-buffer! call-with-current-buffer current-document current-view all-buffers visible-buffers messages-buffer?
         no-document-open? placeholder-buffer? focused-buffer
         reopen-closed-tab! closed-tab-paths reload-buffer! set-tab-order!
         new-buffer! known-mode? register-tab-engine! tab-engine-for generated-tab-mode open-file! kill-buffer! find-buffer-by-path unique-name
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

;; A tab with an empty plain-text document in it; registered first: hooks fired by set-mode! (e.g. the
;; status bar) call `current-buffer`, which must find this buffer instead of creating another
;; placeholder forever. Every tab has a document from here on (wave 3, K): a Language's codec or
;; set-mode! replaces this one.
(define (make-tab! name)
  (define b (new buffer% [name (unique-name name)]))
  (set! buffers (append buffers (list b)))
  (define plain (tab-engine-for 'text-mode))
  ((cdr plain) b "")
  (send b set-mode! (car plain))
  b)

;; The tabs the app makes itself (Compare, notes, Messages, Open as Document, a backup with no file,
;; an extension's) are tabs of the new text engine (TEXT-ENGINE-DESIGN §8, Wave G, G2; the owner's
;; decision of 2026-12-16: no text% fallback, no setting). The engine's Languages register here how
;; a tab of a Language becomes theirs, since this module cannot require the engine (the engine's
;; document requires it): mode -> (cons engine-mode (tab text -> any)), the procedure attaching a
;; document holding text, unmodified, the caret at the start. Plain text's tabs are always the
;; engine's ('text-mode is registered). Every other Language's tabs go where its files go: the same
;; choice, claimed-engine-language (buffer.rkt), with no path; so Markdown's move to the engine with
;; Markdown's MVP, and the code Languages' (Scratch Pad, Pollen, Scribble) with E1, with no change
;; here (the lead's call, 2026-12-16). An engine mode registers itself, for a tab made in it directly.
;; lang-plain-text.rkt (the root Language, plain text's) is loaded on the first tab made, so no process makes
;; a tab with no engine. The other engine Languages (Markdown's, the code Languages') are loaded by whoever
;; wants them (app.rkt, a test): until then their tabs open as plain text's.
;; A registration made while an extension loads is undone when it unloads; text-mode's, the root's, stays.
(define tab-engines (make-hasheq))
(define (register-tab-engine! mode engine-mode attach)
  (define before (hash-ref tab-engines mode #f))
  (hash-set! tab-engines mode (cons engine-mode attach))
  (unless (eq? mode 'text-mode)
    (register-undo! 'tab-engine
                    (lambda ()
                      (if before (hash-set! tab-engines mode before) (hash-remove! tab-engines mode))))))
(define-runtime-module-path-index tab-engines-module "lang-plain-text.rkt")
(define tab-engines-loaded? #f)
;; The Language a tab new-buffer! makes for mode ends up in: its engine's, or mode itself.
(define (generated-tab-mode mode) (let ([e (tab-engine-for mode)]) (if e (car e) mode)))
;; How a tab of Language mode is made: (cons engine-mode attach). A Language neither registered nor
;; claimed (an extension's child of text-mode or markdown-mode) opens as its nearest ancestor does, so
;; every Language has one: text-mode, the root, is plain text's (entry point 8, wave 3).
(define (tab-engine-for mode)
  (case tab-engines-loaded?
    [(#f) (set! tab-engines-loaded? 'loading)
          ;; the root Language is the app's, even when its first tab is made while an extension loads
          (parameterize ([current-extension #f]) (dynamic-require tab-engines-module #f))
          (set! tab-engines-loaded? #t)
          ;; plain text is every tab's last resort: a registration gone missing is an error, not a blank tab
          (unless (hash-ref tab-engines 'text-mode #f)
            (error 'new-buffer! "the text engine's Languages did not register (lang-plain-text.rkt)"))]
    [(loading) (error 'new-buffer! "a tab was made while the text engine was loading")]
    [else (void)])
  (let loop ([mode mode])
    (or (hash-ref tab-engines mode #f)
        (let ([claimed (claimed-engine-language #f mode)])
          (and claimed
               (or (hash-ref tab-engines claimed #f)
                   (error 'new-buffer! "~a claims ~a's files but registered no way to make its tabs"
                          claimed mode))))
        (let ([m (find-mode mode)])
          (and m (mode-parent m) (loop (mode-parent m))))
        (and (not (eq? mode 'text-mode)) (loop 'text-mode)))))

;; A Language with no codec of its own (an old name, markdown-mode or racket-mode, or an extension's
;; Language that registered no engine) is never a tab's: the tab takes the engine Language it resolves
;; to, as new-buffer! and Save As do (wave 3, K, item 5). Runs LAST of the 'mode-changed listeners:
;; hook.rkt runs listeners of one priority newest first, and this module loads before the Languages'.
;; So the others first see the old name, then see the engine Language in the round this set-mode!
;; starts; a listener that acts on a Language skips old names (lang-plain-text.rkt's kind hook does).
(add-hook! 'mode-changed
           (lambda (b)
             (define mode (send b get-mode))
             ;; a Language registered as its own tab engine stays itself though a claimer also claims
             ;; it (the code engine makes a twin for every child of prog-mode): the registration wins,
             ;; as in tab-engine-for, and setting the same Language again would start this round again
             ;; for ever (K2: run-code-only-test's hang)
             (when (old-name? mode)
               (define target (car (tab-engine-for mode)))
               (unless (eq? target mode) (send b set-mode! target)))))

;; A mode some Language registered (or the plain-text root): what a tab can open in. The test guard below and recovery's
;; fallback to plain text both ask it.
(define (known-mode? mode)
  (and (or (eq? mode 'text-mode) (find-mode mode) (hash-ref tab-engines mode #f)) #t))

;; text: what the tab holds when it opens, unmodified, the caret at the start (no undo step).
(define (new-buffer! [name "untitled"] #:mode [mode 'text-mode] #:shown? [shown? #t] #:text [text ""])
  ;; RACKMAC_TEST: an unregistered mode raises (a test would pass on a plain-text tab); the app keeps the fallback.
  (when (and (getenv "RACKMAC_TEST") (not (known-mode? mode)))
    (error 'new-buffer! "unknown mode ~a: no Language registered it" mode))
  (define b (make-tab! name))
  (define engine (tab-engine-for mode))
  ;; an old name becomes its engine Language; another (an extension's) keeps itself on its parent's engine
  (send b set-mode! (if (or (old-name? mode) (not (tab-codec mode))) (car engine) mode))
  ((cdr engine) b text)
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

;; While a command runs, the tab it started in (CONTEXT, docs/COMMAND-CONTEXT-DESIGN.md): command.rkt
;; binds a box around the command, filled from `current` when it starts (the capturer below) and by
;; set-current-buffer! in it, so a focus moved meanwhile by the person (the event loop steps out of
;; the command, frame.rkt) does not move it. Otherwise, and once the box is empty, the focused tab.
(define (current-buffer)
  (define c (current-command-context))
  (or (and c (unbox c)) (focused-buffer)))

(define (focused-buffer)
  (unless current
    (set! current (or (let ([vs (visible-buffers)]) (and (pair? vs) (car vs)))
                      (let ([b (new-buffer! "untitled" #:shown? #f)])
                        (hash-set! placeholders b #t)
                        b))))
  current)

;; The focused tab as it is, #f when none was chosen yet: capturing must not make the placeholder.
(set-command-context-capturer! (lambda () current))

;; Runs thunk with b as the tab commands in it act on (current-buffer), whatever is focused, and
;; leaves focus where it is. For tests, and for running a command against a tab.
(define (call-with-current-buffer b thunk) (call-with-command-context b thunk))

;; What commands edit (document.rkt's document<%>, the old re-plan §6): the current tab's document
;; (document-view.rkt): the engine's, or one a model owns.
(define (current-document) (buffer-document (current-buffer)))

;; The focused view (E2, TEXT-ENGINE-DESIGN §5.1): the current document's active view, the one of
;; its views last clicked, typed in or focused, or #f for a document with no view of its own. The
;; window shows one tab at a time, so the focused pane is always a view of the current buffer: a
;; split's two panes are one tab and one document, and what reads "the current buffer" (its text,
;; and through the seam its selection, which is the active view's) reads the focused pane's.
(define (current-view)
  (define d (current-document))
  (and (object? d) (object-method-arity-includes? d 'current-view 0) (send d current-view)))

;; b #f: open-file! made no tab (a binary file), so the current tab stays.
;; Inside a command it moves the command's tab too: a command's own switch (New Note, Open) carries
;; it. The person's focus moves come through the event loop, which steps out of any command first.
(define (set-current-buffer! b)
  (when b
    (define c (current-command-context))
    (when c (set-box! c b))
    (set! current b)
    (run-hook 'current-buffer-changed b)))

;; Run before a file opens, with its path: the loader's, which loads a deferred built-in for that kind of file
;; (eval.rkt, #618). Set once, by the loader; in for-loader, so no extension sees it.
(define open-preparer void)
(define open-preparer-set? #f)
(define (set-open-preparer! f)
  (when open-preparer-set? (raise-arguments-error 'set-open-preparer! "the preparer is already set"))
  (set! open-preparer-set? #t)
  (set! open-preparer f))
(module+ for-loader (provide set-open-preparer!))
;; For a caller that needs a file's Language before it opens the file (recovery.rkt looks up a backup's restorer).
(define (prepare-open! p) (open-preparer p) (void))

(define (find-buffer-by-path p)
  (for/first ([b buffers] #:when (and (send b get-path) (equal? (send b get-path) p))) b))

;; A file Rackmac cannot show (a binary file: buffer.rkt's exn:fail:cannot-open) opens no tab: the
;; tab made for it goes, the Activity log and the status bar say so, and #f is returned (the owner's
;; answer, wave 3). A caller that uses the tab checks for #f; (set-current-buffer! (open-file! p))
;; needs no check, as set-current-buffer! takes #f as "no tab, nothing changes".
(define (open-file! path)
  (define p (simplify-path (path->complete-path path)))
  (or (find-buffer-by-path p)
      (begin (open-preparer p) #f)        ; a built-in that waits for this kind of file loads now (#618)
      ;; a file's tab: load-path! (or the Language of a new file) decides its engine
      (let/ec return
        (define b (make-tab! (let-values ([(base name dir?) (split-path p)]) (path->string name))))
        (send b set-shown! #t)
        (run-hook 'buffers-changed)
        (cond [(file-exists? p)
               (with-handlers ([exn:fail:cannot-open?
                                (lambda (e)
                                  (set! buffers (remq b buffers))
                                  (when (eq? current b) (set! current #f))
                                  (run-hook 'buffers-changed)
                                  (message "~a" (exn-message e))
                                  (return #f))])
                 (send b load-path! p))
               ;; a read-only file's note is its read-only reason, which the status bar's Read-only
               ;; indicator shows (read-only-status.rkt); said here too, it would be said twice
               (define note (send b local-ref 'file-note #f))
               (when (and note (not (send b read-only-reason))) (message "~a: ~a" (send b get-name) note))
               (when (send b large?)
                 (message "~a is a large file, so syntax coloring is off for it." (send b get-name)))]
              [else
               ;; a new file still gets its Language, in the engine when a file of it would open there
               (define mode0 (or (mode-for-path p) 'text-mode))
               (define engine (tab-engine-for (or (claimed-engine-language p mode0) mode0)))
               (send b set-mode! (car engine))
               ((cdr engine) b "")])
        (send b set-path! p)
        (run-hook 'after-open-file b)          ; recents.rkt (#274) records path/time/cursor here
        b)))

;; Re-read a document from its file, keeping the cursor near where it was. Returns #t once
;; reloaded; #f (and changes nothing) if the document has no file or the file is gone; 'cannot-open
;; when the file is no longer one Rackmac can show (it became binary): that is said once, the tab
;; keeps its text, marked modified as a deleted file's is, and 'reload-refused lets external-change.rkt note the file's state, so the same
;; file is not tried again on every activation (K2 review, finding 3). load-path! raises before it
;; changes anything of the tab's.
(define (reload-buffer! b)
  (define p (send b get-path))
  (cond
    [(not (and p (file-exists? p))) #f]
    [else
     (let/ec return
       ;; the caret of whichever engine the tab is in, before and after (load-path! may change it)
       (define pos (let ([sel (buffer-selection-or-false b)]) (if sel (car sel) 0)))
       (with-handlers ([exn:fail:cannot-open?
                        (lambda (e)
                          (message "~a Your text is still here." (exn-message e))
                          (send b set-modified #t)   ; its text is not the file's: closing asks first
                          (run-hook 'reload-refused b)
                          (return 'cannot-open))])
         (send b load-path! p))
       (define d (text-model-document b))
       (when d (send d set-position (min pos (send d text-length))))
       (run-hook 'after-reload b)             ; external-change.rkt (#79) notes the file's new state
       (run-hook 'buffers-changed)
       #t)]))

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
                (define b (and (file-exists? p) (open-file! p)))   ; #f: gone, or Rackmac can't open it
                (if b (begin (set-current-buffer! b) b) (loop))])))

;; Closing picks the nearest visible neighbour, never a hidden buffer. The Activity log is
;; only hidden, never destroyed, so messages keep going somewhere.
(define (kill-buffer! b)
  (cond
    [(messages-buffer? b)
     (send b set-shown! #f)
     (off-closed-tab! b (eq? b current) #f)]
    [else
     (run-hook 'before-close-buffer b)         ; recents.rkt (#274) records the final cursor here
     (when (send b get-path) (set! closed (cons (send b get-path) (remove (send b get-path) closed))))
     (define vs (visible-buffers))
     (define i (or (index-of vs b) 0))
     (define rest (remq b vs))
     (set! buffers (remq b buffers))
     ;; focus goes to the nearest neighbour; the hidden placeholder if none are left
     (off-closed-tab! b (eq? b current) (and (pair? rest) (list-ref rest (min i (sub1 (length rest))))))])
  (run-hook 'buffers-changed))

;; Tab b has closed (or the Activity log was hidden). When it had focus, focus goes to next (#f: the
;; first visible tab, else the placeholder). A command whose tab it was (Close Tab, or the close box
;; while it waits) goes on in the tab focus went to, never in the closed one; every bound context is
;; seen, not only this one's, as the close box steps out of the command it closes the tab of. Both
;; happen before 'current-buffer-changed runs, so no handler reads the closed tab.
(define (off-closed-tab! b focused? next)
  (when focused? (set! current next))
  (define held (for/list ([c (in-list (command-contexts))] #:when (eq? (unbox c) b)) c))
  (when (or focused? (pair? held))
    (define now (focused-buffer))
    (for ([c (in-list held)]) (set-box! c now))
    (when focused? (run-hook 'current-buffer-changed now))))

(define (unsaved-buffers)
  (filter (lambda (b) (and (send b is-modified?) (send b is-shown?))) buffers))

;; ---- messages ------------------------------------------------------------

(define messages #f)
(define (messages-buffer? b) (and messages (eq? b messages)))
;; The Activity log is a page the app writes (an engine tab, locked: G2). Lines logged while it is
;; being made (loading the engine may log one) wait and go in after it.
(define making-messages? #f)
(define pending-lines '())
(define (messages-buffer)
  (unless (or messages making-messages?)
    (set! making-messages? #t)
    (define mb (new-buffer! "Activity" #:shown? #f))
    (define d (text-model-document mb))
    (when d (send d set-text! ""))
    (set! messages mb)
    (set! making-messages? #f)
    (for ([line (in-list (reverse pending-lines))]) (append-line! mb line))
    (set! pending-lines '()))
  messages)

(define (append-line! mb line)
  (send (text-model-document mb) append-text! line))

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
  (define line (string-append s "\n"))
  (if mb (append-line! mb line) (set! pending-lines (cons line pending-lines)))
  s)

(define (show-messages!)
  (define mb (messages-buffer))
  (send mb set-shown! #t)
  (set-current-buffer! mb))

;; Errors from hooks, commands and the init file land in the Activity log and the echo area. Writing
;; the log is an edit, which runs hooks; an error raised by one of those goes to stderr, not back into
;; the log (else a listener that fails on every edit logs forever).
(define reporting? (make-parameter #f))
(error-reporter
 (lambda (who e)
   (define s (if (exn? e) (exn-message e) e))
   (if (reporting?)
       (eprintf "~a: ~a\n" who s)
       (parameterize ([reporting? #t]) (message "~a: ~a" who s)))))

;; ---- helpers for scripts --------------------------------------------------

;; buffer-string is position-aligned (find reports offsets into it); selection-string is the
;; selection as the file holds it (#292). Each takes a tab or a document (Find passes
;; current-document) and reads the document.
(define (document-of x) (if (is-a? x buffer%) (buffer-document x) x))
(define (buffer-string [b (current-buffer)]) (send (document-of b) document-text))
(define (selection-string [b (current-buffer)])
  (define d (document-of b))
  (if (is-a? d text-model<%>)
      (let ([sel (send d text-selection)]) (send d document-text (car sel) (cdr sel)))
      (send d document-text (send d get-start-position) (send d get-end-position))))
(define (buffer-modified? [b (current-buffer)]) (send b is-modified?))
