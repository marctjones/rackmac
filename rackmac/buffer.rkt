#lang racket/base
;; A buffer is a tab: name, file, Language, minor modes and tab-local variables, and the document
;; its Language attached. It is not a text% and not a document (wave 3, K).
(require racket/class racket/string racket/list racket/file
         "keymap.rkt" "mode.rkt" "hook.rkt" "fileio.rkt" "document.rkt"
         (only-in "command.rkt" find-command command-enabled? run-command/safe call-with-command-context)
         (only-in "document-view.rkt" attach-document!))
(provide buffer% large-file-threshold set-plain-text-claimer! set-engine-claimer! claimed-engine-language
         region-keymap region-keymap-ref region-keymap-entries region-label set-region-label!
         set-regions-at-caret! region-key call-with-region-key
         claimed-engine-language/ancestors
         old-name? tab-codec (struct-out exn:fail:cannot-open))

;; Which Language opens a file that would open as plain text (no Language claims it, so text-mode),
;; or #f to keep text-mode: (path -> mode name or #f). Plain text's engine Language sets it
;; (lang-plain-text.rkt; docs/TEXT-ENGINE-DESIGN.md §8, Phase 3). The Language it names has a codec,
;; which gets the file's bytes.
(define plain-text-claimer (lambda (path) #f))
(define (set-plain-text-claimer! proc) (set! plain-text-claimer proc))
;; The same for a file another Language claims without a codec of its own: (path mode -> mode name
;; or #f). Markdown in the engine sets it while its preference is on (lang-markdown-engine.rkt;
;; TEXT-ENGINE-DESIGN §8, Phase 4, F0); the code Languages too (lang-code-engine.rkt, E1). Each engine
;; Language adds its own; the first that answers wins.
(define engine-claimers '())
(define (set-engine-claimer! proc) (unless (memq proc engine-claimers) (set! engine-claimers (append engine-claimers (list proc)))))
(define (engine-claimer path mode) (for/or ([c (in-list engine-claimers)]) (c path mode)))
;; The engine Language that takes a file of Language mode0 at path, or #f: what load-path! asks, and
;; what editor.rkt's open-file! asks for a file that does not exist yet.
(define (claimed-engine-language path mode0)
  (if (eq? mode0 'text-mode) (plain-text-claimer path) (engine-claimer path mode0)))
;; The same, asked of mode0 and then of its ancestors: a Language no engine claims (an extension's
;; child of text-mode) opens as its nearest ancestor does (entry point 8, wave 3).
(define (claimed-engine-language/ancestors path mode0)
  (for/or ([m (in-list (mode-chain mode0))]) (claimed-engine-language path (mode-name m))))
;; An old name (text-mode, markdown-mode, a code Language's pre-engine name): an engine claims it as
;; another Language, which a tab of it becomes (the old names stay as hidden parents, wave 3).
(define (old-name? mode)
  (define e (claimed-engine-language #f mode))
  (and e (not (eq? e mode)) #t))
;; The codec a tab of Language mode loads and saves through: its own, or else the one of the engine
;; Language its nearest claimed ancestor opens as. So an extension's child of text-mode stays itself
;; (its kind, keys and settings) and holds its parent's engine document (entry point 8, wave 3).
(define (tab-codec mode)
  (or (mode-codec mode)
      (let ([e (claimed-engine-language/ancestors #f mode)]) (and e (mode-codec e)))))

;; ---- regions (docs/REGION-KEYMAP-DESIGN.md) ----------------------------------------------------------
;; A region is a name for ranges of text: a structure node a region provider names, or an extension's
;; decoration set (buffer-api.rkt). Keys bound to a region apply while the caret is in one of its ranges,
;; ahead of the minors and the Language chain. Each region has a keymap per Language (bind-key! #:region
;; #:mode) and one for every Language (#f), made when the first key is bound to it; binding records an
;; owner.rkt undo (keymap.rkt), so an extension's region keys go when it unloads.
(define region-keymaps (make-hash))   ; (cons region language-or-#f) -> keymap
(define (region-keymap region [lang #f])
  (hash-ref! region-keymaps (cons region lang) (lambda () (make-keymap region))))
(define (region-keymap-ref region [lang #f]) (hash-ref region-keymaps (cons region lang) #f))
;; Every region keymap made so far, for the Keyboard Shortcuts dialog: (list region language-or-#f keymap).
(define (region-keymap-entries)
  (for/list ([(k km) (in-hash region-keymaps)]) (list (car k) (cdr k) km)))
;; What a person reads for where a region's keys apply ("In a list"); a region without one reads "In " and its
;; name with the dashes as spaces.
(define region-labels (make-hash))
(define (set-region-label! region label) (hash-set! region-labels region label))
(define (region-label region)
  (hash-ref region-labels region
            (lambda () (string-append "In " (string-replace (symbol->string region) "-" " ")))))
;; The regions holding a tab's caret, innermost first: (tab -> (listof symbol)). buffer-api.rkt, which
;; reads the tab's text and structure, installs it; until then, and for a tab that is not text, none.
(define regions-at-caret (lambda (tab) '()))
(define (set-regions-at-caret! f) (set! regions-at-caret f))
;; While a command a region's key started runs: (cons key command), the key as text ("Tab") and the
;; command it started, so only that command, not one a nested event loop starts, is kept as the key;
;; otherwise #f. Record Actions
;; and Repeat keep such a command as the key (record-actions.rkt), so a replay resolves it again at the
;; caret: in a list Tab indents the item, elsewhere it does what Tab does there, as before regions.
;; A plain variable, set around the command and restored after (not a parameter: the recorder reads it on
;; every command, within repeat-test's 1 µs).
(define current-region-key #f)
(define (region-key) current-region-key)
(define (call-with-region-key v thunk)
  (define old current-region-key)
  (dynamic-wind (lambda () (set! current-region-key v))
                thunk
                (lambda () (set! current-region-key old))))
;; A key as text parse-key reads back on any platform ("Shift-Tab", "Cmd-K"): key->string is for display
;; (⇧⇥ on the Mac).
(define (key->spec k)
  (define b (key-base k))
  (string-join (append (for/list ([m (in-list (key-mods k))])
                         (case m [(ctrl) "Ctrl"] [(alt) "Alt"] [(shift) "Shift"] [(cmd) "Cmd"]))
                       (list (if (char? b) (string b) (string-titlecase (symbol->string b)))))
               "-"))

;; Raised by load-path! for a file Rackmac cannot show (a binary file): open-file! closes the tab it
;; made and says so; nothing shows the file's bytes (the owner's answer, wave 3).
(struct exn:fail:cannot-open exn:fail:user ())

;; Documents longer than this many characters open without syntax coloring (it re-lexes the
;; whole document after edits, which gets slow). A parameter so tests can lower it.
(define large-file-threshold (make-parameter 500000))

;; The first line of a document's text (capped: a huge one-line file must not cost anything), used to
;; pick a Language from a `#lang` line.
(define (file-name-string p)
  (define-values (base fname dir?) (split-path p))
  (path->string fname))

(define (first-line-of text)
  (car (regexp-match #rx"^[^\r\n]*" (if (> (string-length text) 200) (substring text 0 200) text))))

;; A tab (wave 3, K): its name, file, Language and locals, and its document, which editor.rkt's
;; make-tab! attaches at once and a Language's codec or set-mode! replaces (document-view.rkt's
;; attach-document!). The tab is not a document and holds no text; the document owns the text, the
;; selection, undo and the modified flag.
(define buffer%
  (class object%
    (init [name "untitled"] [path #f])
    (field [buf-name name] [buf-path path] [major 'text-mode] [minors '()]
           [locals (make-hasheq)] [shown? #t] [read-only-why #f] [loading? #f])
    (super-new)

    ;; ---- identity --------------------------------------------------------
    (define/public (get-name) buf-name)
    (define/public (set-name! n) (set! buf-name n) (run-hook 'buffers-changed))
    (define/public (get-path) buf-path)
    (define/public (set-path! p) (set! buf-path p) (run-hook 'buffers-changed))
    (define/public (is-shown?) shown?)
    (define/public (set-shown! v) (set! shown? v) (run-hook 'buffers-changed))

    ;; ---- modes and buffer-local variables --------------------------------
    (define/public (get-mode) major)
    (define/public (get-minor-modes) minors)
    (define/public (set-mode! name)
      (define old (find-mode major))
      (when (and old (mode-on-disable old)) ((mode-on-disable old) this))
      (set! major name)
      (define new (find-mode name))
      (when (and new (mode-on-enable new)) ((mode-on-enable new) this))
      (run-hook 'mode-changed this))
    (define/public (enable-minor-mode! name)
      (unless (memq name minors)
        (set! minors (cons name minors))
        (let ([m (find-mode name)]) (when (and m (mode-on-enable m)) ((mode-on-enable m) this)))
        (run-hook 'mode-changed this)))
    (define/public (disable-minor-mode! name)
      (when (memq name minors)
        (set! minors (remq name minors))
        (let ([m (find-mode name)]) (when (and m (mode-on-disable m)) ((mode-on-disable m) this)))
        (run-hook 'mode-changed this)))
    ;; Keymap layers, highest priority first: the regions at the caret (innermost first; for each,
    ;; its keymap for the Language chain, then its keymap for every Language), minor modes, then the
    ;; major mode chain.
    (define/public (get-keymaps)
      (append (region-layer) (append-map mode-keymaps minors) (mode-keymaps major) (list global-keymap)))
    ;; The command single key k runs here, and whether a region's keymap gave it.
    (define/public (key-binding k)
      (define regions (region-layer))
      (define-values (kind name) (if (null? regions) (values #f #f) (lookup-key regions (list k))))
      (if (eq? kind 'command)
          (values name #t)
          (let-values ([(kind name) (lookup-key (get-keymaps) (list k))])
            (values (and (eq? kind 'command) name) #f))))
    ;; region-key's value for key k running name: when a region's keymap binds k here to name; else #f.
    (define/public (region-key-for k name)
      (define-values (bound region?) (key-binding k))
      (and region? (eq? bound name) (cons (key->spec k) name)))
    ;; Runs name, the command key k is bound to, as a key does, in this tab, the one that got the key
    ;; (CONTEXT: the check and the command read this tab even if the focus moved since the key was
    ;; queued; the command is still a top-level one): not when its #:when says it does not apply
    ;; (#398); with region-key set when a region gave the binding. The engine's key path
    ;; (text-engine/document.rkt's route-key) calls it.
    (define/public (run-key-command name k)
      (call-with-command-context
       this
       (lambda ()
         (define c (find-command name))
         (when (and c (command-enabled? c))
           (call-with-region-key (region-key-for k name) (lambda () (run-command/safe name)))))))
    (define (region-layer)
      (if (zero? (hash-count region-keymaps))
          '()
          (let ([langs (append (map mode-name (mode-chain major)) '(#f))])
            (for*/list ([r (in-list (regions-at-caret this))]
                        [l (in-list langs)]
                        [km (in-value (hash-ref region-keymaps (cons r l) #f))]
                        #:when km)
              km))))
    (define/public (local-ref var [default #f])
      (hash-ref locals var (lambda () (mode-local major var default))))
    (define/public (local-set! var val) (hash-set! locals var val))
    ;; Drop the document's own value, so the Language's (if any) shows through again.
    (define/public (local-remove! var) (hash-remove! locals var))

    (define (document) (local-ref 'document #f))
    ;; True while load-path! reads a file: set-mode!'s listeners leave the document alone, since the
    ;; codec's load half is about to replace it.
    (define/public (loading-file?) loading?)

    ;; ---- the file, backups, read-only (DESIGN.md §1, Shared foundations) --
    ;; What Save and Save As write: the Language's codec makes the bytes from its document.
    (define/public (file-bytes)
      (define c (tab-codec major))
      (unless c (error 'file-bytes "~a: the Language ~a has no codec, so there is nothing to save" buf-name major))
      ((codec-save c) this))
    ;; What a backup holds and how it comes back: the bytes the codec's save half makes, restored
    ;; through its load half.
    (define/public (backup-contents) (file-bytes))
    (define/public (restore-backup! contents)
      (define c (tab-codec major))
      (unless c (error 'restore-backup! "~a: the Language ~a has no codec to restore a backup through" buf-name major))
      (keeping-document (lambda () ((codec-load c) this (if (bytes? contents) contents (string->bytes/utf-8 contents))))))

    ;; Runs thunk, which replaces the tab's document (a codec's load half, after load-path! or the codec
    ;; itself took the old one off). If it raises and leaves the tab with no document, the old document
    ;; and its Language come back before the error goes on, so a tab is never left without one (K2
    ;; review, finding 4). The Language is put back with loading? on, so set-mode!'s listeners leave the
    ;; document alone.
    (define (keeping-document thunk)
      (define old-doc (local-ref 'document #f))
      (define old-mode major)
      (with-handlers ([exn:fail?
                       (lambda (e)
                         (when (and old-doc (not (local-ref 'document #f)))
                           (attach-document! this old-doc)
                           (unless (eq? major old-mode)
                             (define was loading?)
                             (set! loading? #t)
                             (with-handlers ([exn:fail? (lambda (e2) (report-error! 'load e2))])
                               (set-mode! old-mode))
                             (set! loading? was)))
                         (raise e))])
        (thunk)))

    ;; Read-only, with a reason (item 7): a newer Docling schema, a .docx open in Word, Review mode.
    ;; The tab owns it; documents ask the tab.
    (define/public (read-only-reason) read-only-why)
    (define/public (set-read-only! reason)
      (set! read-only-why reason)
      (run-hook 'read-only-changed this))

    ;; ---- modified: the document owns it (Fable §2.1) ------------------------
    ;; The tab asks its document; the document tells the tab when it changes, and the tab runs
    ;; 'buffer-modified-changed (the tab's dot, the title, Save's state).
    ;; a document a model owns may keep no modified flag (an extension's): it reads as unmodified
    (define (keeps-modified? d) (and d (object-method-arity-includes? d 'is-modified? 0)))
    (define/public (is-modified?) (let ([d (document)]) (and (keeps-modified? d) (send d is-modified?) #t)))
    (define/public (set-modified m)
      (let ([d (document)]) (when (and (keeps-modified? d) (object-method-arity-includes? d 'set-modified 1))
                              (send d set-modified m))))
    (define/public (modified-changed!) (run-hook 'buffer-modified-changed this))

    ;; ---- files -----------------------------------------------------------
    ;; The file's first bytes go to the Languages' `#:sniff` (and its name to `#:files`) before
    ;; anything decodes it (Shared foundations item 2). The Language that takes it (directly, or
    ;; an engine Language claiming it) has a codec, whose load half gets the bytes.
    (define/public (load-path! p)
      (define bs (file->bytes p))
      (define head (subbytes bs 0 (min sniff-size (bytes-length bs))))
      ;; a `#lang` line still comes first, read from the raw head (a UTF-8 BOM skipped)
      (define head-line (first-line-of (bytes->string/utf-8 (if (and (>= (bytes-length head) 3)
                                                                      (equal? (subbytes head 0 3) #"\357\273\277"))
                                                                 (subbytes head 3)
                                                                 head)
                                                             #\?)))
      (define claimed (mode-for-path p head-line head))
      ;; a text-codec (the engine's Languages: mode.rkt) reads a file that is its text: decoded first
      (define c (let ([c (and claimed (mode-codec claimed))]) (and c (not (text-codec? c)) c)))
      (define-values (text enc eol note) (if c (values #f 'utf-8 "\n" #f) (decode-file bs)))
      (define mode0 (or (if c claimed (mode-for-path p (first-line-of text) head)) 'text-mode))
      (when (and (not c) (eq? enc 'binary))
        (raise (exn:fail:cannot-open
                (format "Rackmac can't open “~a”: it is not a text file Rackmac can show." (file-name-string p))
                (current-continuation-marks))))
      ;; an old name becomes the engine Language that claims it; any other Language stays itself
      (define taken (and (not c)
                         (let ([m (claimed-engine-language p mode0)])
                           (and m (not (eq? m mode0)) (mode-codec m) m))))
      (define mode (or taken mode0))
      (define c* (or c (tab-codec mode)))
      (unless c*
        (error 'load-path! "no Language with a codec takes ~a (~a)" p mode0))
      (local-set! 'encoding enc)
      (local-set! 'eol eol)
      (local-set! 'file-note note)
      (set! read-only-why #f)
      (set! loading? #t)
      (set! buf-path p)
      (define-values (base fname dir?) (split-path p))
      (set! buf-name (path->string fname))
      (dynamic-wind void
                    (lambda ()
                      (keeping-document
                       (lambda ()
                         ;; the document that read the old file goes (its codec, if the file is still
                         ;; for it, attaches a new one), so a Language change below never mistakes it
                         ;; for this file
                         (let ([d (local-ref 'document #f)]) (when (is-a? d text-model<%>) (local-remove! 'document)))
                         (set-mode! mode)
                         ((codec-load c*) this bs))))
                    (lambda () (set! loading? #f)))
      (set-modified #f))
    ;; Encodes first, so an unsavable character aborts the save before anything is written;
    ;; then writes through a temp file and a rename, so a failed save leaves the original.
    (define/public (save-to! p)
      (define bs (file-bytes))
      (safe-write-bytes! p bs)
      (set! buf-path p)
      (define-values (base fname dir?) (split-path p))
      (set! buf-name (path->string fname))
      (set-modified #f)
      (run-hook 'buffers-changed)
      (run-hook 'after-save this))

    ;; Long enough that coloring is left off: measured in the tab's document.
    (define/public (large?)
      (define d (document))
      (and (is-a? d text-model<%>) (> (send d text-length) (large-file-threshold))))))
