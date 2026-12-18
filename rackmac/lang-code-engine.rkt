#lang racket/base
;; Code files in the new text engine (E1; docs/PLAN-2026-12-13-MERGE-AND-ARCHITECTURE.md "Finishing the
;; engine"; TEXT-ENGINE-DESIGN §8): a file of a code Language (prog-mode and its children: Racket,
;; Scribble, Pollen, an extension's) opens in an engine document of kind 'code, shown in the code face,
;; unwrapped and scrolled sideways (or wrapped at the view's width, for Scribble and Pollen, which are
;; mostly prose), with its syntax colored by the Language's colorer off the GUI thread.
;;
;; The engine Languages are CHILDREN of the text% ones: racket-engine-mode under racket-mode, and so on.
;; Each is made here for every code Language as it is registered (an extension's too, and Pollen's, made
;; and taken away with Pollen), so everything that asks a tab's Language chain keeps working with
;; nothing renamed: the code keymap (Run, ⌘Return), Toggle Comment and the line commands (gated on
;; prog-mode), the Run button and menu items (#:mode 'racket-mode), a person's own shortcuts and toolbar
;; entries for racket-mode, and the locals (comment-start, indent-string, runs-in-app, wrap-lines). What
;; the child does NOT take from its parent: the text% highlighter (it would style the tab's empty text%;
;; the child's does nothing) and the label, which is the parent's without " (old editor)". An
;; extension's code Language colors in the engine by registering a colorer through rackmac/api (#584,
;; text-engine/code-colorers.rkt); one with only a #:highlighter opens here uncolored, and says so.
;;
;; The document, saving, a backup restored and leaving the Language are plain text's in the engine
;; (lang-plain-text.rkt), with the kind 'code. Toggle Comment, the indent commands and Enter keeping the
;; indentation already edit through the seam (buffer-api.rkt), so they work here unchanged.
;;
;; Coloring, as spell check does it (spell-engine.rkt): an edit maps the colored tokens and marks the
;; lines it touched dirty, inside the transaction (text-engine/code-colors.rkt); a moment later (every
;; `idle-delay` ms with an edit) a request takes the dirty lines and the snapshot they are in; the worker
;; (text-engine/code-worker.rkt) colors them with the Language's colorer (text-engine/code-colorers.rkt:
;; racket-lexer here, Scribble's and Pollen's scanners in their own modules) and builds the new set of
;; marks; its batches come back through queue-callback and are mapped through the edits made meanwhile.
;; So typing never waits on a lexer. Unlike text%, which colors nothing above large-file-threshold, the
;; engine colors files of any size. On a 5 MB Racket file (182k colored tokens; tests/code-engine-test.rkt,
;; 2026-12-17) the whole file is colored about 3.3 s after typing begins, with 40 keystrokes 50 ms apart
;; meanwhile; once colored, a keystroke costs 12 to 15 ms (median; mostly the view's runs copied past
;; the edit, layout.rkt) and its line is colored again about 37 ms after it, 20 of them the idle delay.
(require racket/class racket/gui/base
         syntax-color/racket-lexer
         "mode.rkt" "settings.rkt" "hook.rkt" "lang-plain-text.rkt" (only-in "owner.rkt" register-undo!)
         (only-in "highlight.rkt" racket-token-key)
         (only-in "buffer.rkt" set-engine-claimer!)
         (only-in "editor.rkt" register-tab-engine! all-buffers log-message)
         (only-in "recovery.rkt" register-backup-restorer!)
         (only-in "modes.rkt")                            ; prog-mode and racket-mode are defined there
         (only-in "text-engine/document.rkt" engine-document-of)
         (only-in "text-engine/view.rkt" shared-doc-state doc-dispatch!)
         "text-engine/code-colors.rkt" "text-engine/code-colorers.rkt" "text-engine/code-worker.rkt"
         "text-lib.rkt")
(provide code-engine-mode-of code-engine-mode? code-colors-idle? code-color-spans code-color-job
         code-colors-schedule! code-colors-request!)

(define-setting text-engine-code
  #:contract boolean? #:default (engine-default) #:category "Experimental"
  #:label "Open code files in the new text engine"
  #:doc "Opens Racket, Scribble, Pollen and other code files in Rackmac's own text engine instead of the system's text view (on by default): the code face, coloring, and lines that scroll sideways. Applies to files opened after it is changed.")

;; ---- the engine Languages, one per code Language ------------------------------------------------------

(define twins (make-hasheq))          ; a code Language -> its engine Language
(define twin-names (make-hasheq))     ; an engine Language -> #t
(define (code-engine-mode-of name) (hash-ref twins name #f))
(define (code-engine-mode? name) (hash-ref twin-names name #f))

(define (twin-name name)
  (string->symbol (string-append (regexp-replace #rx"-mode$" (symbol->string name) "") "-engine-mode")))
(define (code-language? name)
  (and (not (hash-ref twin-names name #f))
       (let ([m (find-mode name)]) (and m (eq? (mode-role m) 'major)))
       (memq 'prog-mode (map mode-name (mode-chain name)))
       #t))

;; The engine Language for code Language `name`, registered (again) now: under the extension registering
;; `name`, when there is one (current-extension is still its), so it goes when that Language goes.
(define (make-twin! name)
  (define tn (twin-name name))
  (hash-set! twin-names tn #t)
  (hash-set! twins name tn)
  (define label (regexp-replace #rx" [(]old editor[)]$" (mode-display-name name) ""))
  (register-mode! tn
                  #:label label
                  #:parent name
                  #:codec (codec load! engine-save)
                  #:highlighter (lambda (b) (void))     ; the engine colors (below); never the empty text%
                  #:doc (format "~a in Rackmac's own text engine: the code face, coloring, and long lines scrolled sideways. Chosen for ~a files while the setting text-engine-code is on (the default)."
                                label label))
  (register-engine-mode! tn)
  ;; under an extension (Pollen), these go with it as its Languages do
  (register-undo! 'code-engine-language
                  (lambda () (hash-remove! twin-names tn) (hash-remove! twins name) (share-user-entries! tn #f)))
  ;; a person's own entries name the Language they know: per-Language settings (publishing's,
  ;; publish-settings.rkt) and toolbar entries for scribble-mode reach its engine child too
  (share-user-entries! tn name)
  (register-tab-engine! tn tn new-tab!)
  (register-backup-restorer! tn restore! #:enabled? (lambda () (setting-ref 'text-engine-code))))


;; A file (or a generated tab, with no path) of a code Language opens in its engine Language. One
;; colored only by a text% #:highlighter (an extension's that registers no colorer) opens there too,
;; uncolored, and says so once in Messages (tell-uncolored!, below): it never stays on text% (#584).
(set-engine-claimer!
 (lambda (path mode)
   (and (setting-ref 'text-engine-code)
        (hash-ref twins mode #f))))

;; A code Language with a text% #:highlighter and no colorer for the engine: its files open uncolored,
;; said once per Language in Messages, when its first document is made. The tab's Language is the engine
;; child, whose own highlighter is the no-op above, so the question goes to the Languages it comes from;
;; and it is the registration that is asked, not colorer-of, which is #f for a large file too.
(define told-uncolored (make-hasheq))     ; an engine Language -> #t, once said
(define (tell-uncolored! b)
  (define mode (send b get-mode))
  (define chain (mode-chain mode))
  (when (and (code-engine-mode? mode)
             (not (hash-ref told-uncolored mode #f))
             (not (code-colorer-registered? (map mode-name chain)))
             (for/or ([m (in-list chain)] #:unless (code-engine-mode? (mode-name m))) (mode-highlighter m)))
    (hash-set! told-uncolored mode #t)
    (log-message "~a files open without coloring: the extension that adds this Language colors it only with a #:highlighter, which Rackmac's text engine does not run. To color it, the extension registers a colorer with register-code-colorer! (README.md, \"Coloring a code Language\")."
                 (mode-display-name mode))))

;; ---- the codec, a backup, a generated tab ------------------------------------------------------------

(define (load! b bs) (engine-load! b bs #:kind 'code) (colors-changed! b))
(define (restore! b text enc eol caret)
  (engine-restore! b text enc eol caret #:kind 'code)
  (colors-changed! b))
;; A tab the app makes in a code Language (the Scratch Pad: tools-menu.rkt), with this text.
(define (new-tab! b text) (engine-new-tab! b text #:kind 'code) (colors-changed! b))

;; Leaving or changing Language while the document stays in the engine.
(add-hook! 'mode-changed
           (lambda (b)
             (define d (engine-document-of b))
             (define mode (send b get-mode))
             (cond
               ;; a text% tab given an engine code Language (Set Language with the setting off, or
               ;; Save As): its text moves into a code document, as a file of it would open; left in
               ;; the text%, the Language's own highlighter (a no-op) left it uncolored
               [(and (not d) (code-engine-mode? mode))
                (define text (send b get-text))
                (define sel (cons (send b get-start-position) (send b get-end-position)))
                (define modified? (send b is-modified?))
                (define enc (send b local-ref 'encoding 'utf-8))
                (define eol (send b local-ref 'eol "\n"))
                (send b call-with-write-access (lambda () (send b erase)))
                (send b clear-undos)
                (send b set-modified #f)                 ; the erase is not an edit; the document says
                (engine-new-tab! b text #:kind 'code)
                (send b local-set! 'encoding enc)
                (send b local-set! 'eol eol)
                (define d2 (engine-document-of b))
                (send d2 set-position (car sel) (cdr sel))
                (when modified? (send d2 set-modified #t))
                (run-hook 'buffers-changed)
                (colors-changed! b)]
               [(not d) (void)]
               ;; a plain-text (or Markdown) engine tab given a code Language: its document becomes a
               ;; code document, keeping the text, the caret, the file's encoding and the modified state
               [(and (code-engine-mode? mode) (not (eq? (get-field kind d) 'code)))
                (define text (send d document-text))
                (define sel (send d text-selection))
                (define modified? (send d is-modified?))
                (define enc (send b local-ref 'encoding 'utf-8))
                (define eol (send b local-ref 'eol "\n"))
                (engine-new-tab! b text #:kind 'code)
                (send b local-set! 'encoding enc)
                (send b local-set! 'eol eol)
                (define d2 (engine-document-of b))
                (send d2 set-position (car sel) (cdr sel))
                (when modified? (send d2 set-modified #t))
                (run-hook 'buffers-changed)            ; frame.rkt shows the new document's view
                (colors-changed! b)]
               ;; another colorer (or none): what was colored is forgotten and colored again
               [(code-doc b) (colors-changed! b)])))

;; ---- coloring: the GUI thread's side -------------------------------------------------------------------

;; Tab b's engine document, when it holds the coloring field (kind 'code), or #f.
(define (code-doc b)
  (define d (engine-document-of b))
  (and d (state-has-code-colors? (send d get-state)) d))
(define (state-of d) (shared-doc-state (send d get-shared-doc)))
(define (dispatch! d tr) (doc-dispatch! (send d get-shared-doc) tr))
;; None for a file over large-file-threshold (buffer.rkt's large?, measured in the engine document):
;; such a file opens uncolored, with a message (editor.rkt), on either editor.
(define (colorer-of b)
  (and (not (send b large?))
       (code-colorer-for (map mode-name (mode-chain (send b get-mode))) (send b get-path)
                         #:on-error tell-colorer-failed!)))

;; An extension's make (register-code-colorer!) that raised: its files open uncolored, said once per
;; Language in Messages.
(define told-failed (make-hasheq))      ; a Language -> #t, once said
(define (tell-colorer-failed! mode e)
  (unless (hash-ref told-failed mode #f)
    (hash-set! told-failed mode #t)
    (log-message "~a files open without coloring: the colorer its extension registered failed: ~a"
                 (mode-display-name mode) (if (exn? e) (exn-message e) e))))

(define jobs (make-weak-hasheq))            ; document -> the job in flight
(define job-tokens (make-weak-hasheq))      ; document -> that job's token
(define token-counter 0)

;; The Language's colorer changed (a new document, another Language): forget the marks, color it all.
(define (colors-changed! b)
  (define d (code-doc b))
  (when d (tell-uncolored! b))
  (cond
    [(not d) (void)]
    ;; inside an edit group the state is pending: all of it waits for the group's end (cancelling the
    ;; job now, with no reset, left its token in flight and every later request refused)
    [(send d in-edit-group?) (queue-callback (lambda () (colors-changed! b)) #f)]
    [else
     (define job (hash-ref jobs d #f))
     (when job (cancel-code-job! job) (hash-remove! jobs d))
     (dispatch! d (code-reset-transaction (state-of d) #:color-all? (and (colorer-of b) #t)))
     (code-colors-schedule! 1)]))

;; Starts coloring tab b's dirty lines on the worker, unless a job is in flight, the document is inside
;; an edit group (its state is pending), there is no colorer, or nothing is dirty. The job, or #f.
(define (code-colors-request! b)
  (define d (code-doc b))
  (define s (and d (state-of d)))
  (define colorer (and s (colorer-of b)))
  (cond
    [(not (and s colorer (not (hash-ref jobs d #f)) (not (state-code-in-flight s))
               (pair? (state-code-dirty s)) (not (send d in-edit-group?))))
     #f]
    [else
     (define regions (code-dirty->regions (editor-state-text s) (state-code-dirty s)))
     (set! token-counter (add1 token-counter))
     (define token token-counter)
     (define s1 (dispatch! d (code-request-transaction s token regions)))
     (cond
       [(not s1) #f]
       [else
        (define es (current-eventspace))
        (define job
          (make-code-job (editor-state-text s1) regions (state-code-marks s1) colorer
                         #:post! (lambda (set windows final?)     ; on the worker's thread
                                   (parameterize ([current-eventspace es])
                                     (queue-callback (lambda () (deliver! d token set windows final?)))))))
        (hash-set! jobs d job)
        (hash-set! job-tokens d token)
        (submit-code-job! job)])]))

;; A batch from the worker, on the GUI thread; inside an edit group it waits for the group's end.
;; windows: every window the job has colored so far, oldest first; only those not applied yet are
;; restyled (the view sweeps them), so a long first coloring costs each batch its own windows, not
;; everything colored before it. A batch that arrives after a later one (it waited for an edit group)
;; is older than what the document has: it is dropped.
(define applied (make-weak-hasheq))       ; document -> (cons token windows-applied)
(define (deliver! d token set windows final?)
  (cond
    [(send d in-edit-group?) (queue-callback (lambda () (deliver! d token set windows final?)) #f)]
    [else
     (define done (let ([a (hash-ref applied d #f)]) (if (and a (equal? (car a) token)) (cdr a) 0)))
     (define n (length windows))
     (when (and (equal? (state-code-in-flight (state-of d)) token) (or (> n done) final?) (>= n done))
       (hash-set! applied d (cons token n))
       (dispatch! d (code-result-transaction (state-of d) token set (list-tail windows done) #:final? final?)))
     ;; only this job's final batch ends it: a stale one (a job cancelled after it posted) must not
     ;; drop the job that replaced it
     (when (and final? (equal? (hash-ref job-tokens d #f) token))
       (hash-remove! jobs d)
       (unless (null? (state-code-dirty (state-of d))) (code-colors-schedule!)))]))

;; One timer for every code document, started again by each edit.
(define idle-delay 20)
(define timer #f)
(define (code-colors-schedule! [delay idle-delay])
  (unless timer (set! timer (new timer% [notify-callback tick!])))
  (send timer start delay #t))
(define (tick!) (for ([b (in-list (all-buffers))]) (code-colors-request! b)))

(define (maybe-schedule! b) (when (code-doc b) (code-colors-schedule!)))
(add-hook! 'text-changed maybe-schedule!)
(add-hook! 'after-open-file maybe-schedule!)
(add-hook! 'after-reload maybe-schedule!)
(add-hook! 'before-close-buffer
           (lambda (b)
             (define d (engine-document-of b))
             (define job (and d (hash-ref jobs d #f)))
             (when job (cancel-code-job! job) (hash-remove! jobs d))))

;; ---- for tests ---------------------------------------------------------------------------------------

;; Nothing in flight and nothing left to color (a tab that is not a code document: #t).
(define (code-colors-idle? b)
  (define d (code-doc b))
  (or (not d)
      (let ([s (state-of d)])
        (and (not (hash-ref jobs d #f)) (not (state-code-in-flight s)) (null? (state-code-dirty s))))))
(define (code-color-job b) (let ([d (code-doc b)]) (and d (hash-ref jobs d #f))))
;; The colored tokens now, as (start end key), sorted ('plain ones, drawn as the text, left out).
(define (code-color-spans b)
  (define d (code-doc b))
  (if d (filter (lambda (sp) (not (eq? (caddr sp) 'plain))) (old-spans (state-code-marks (state-of d)))) '()))

;; ---- Racket's colorer ------------------------------------------------------------------------------

(define racket-colorer (lexer-colorer racket-lexer racket-token-key))
(register-code-colorer! 'racket-mode (lambda (path) racket-colorer))

;; ---- the engine Languages, made last (they name the codec and the procedures above) ------------------

(add-hook! 'mode-registered (lambda (name) (when (code-language? name) (make-twin! name))))
(for ([m (in-list (all-modes 'major))] #:when (code-language? (mode-name m))) (make-twin! (mode-name m)))
