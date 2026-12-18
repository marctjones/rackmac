#lang racket/base
;; A buffer is a tab: name, file, Language, minor modes and tab-local variables, and the document
;; its Language attached. It is not a text% and not a document (wave 3, K).
(require racket/class racket/string racket/list racket/file
         "keymap.rkt" "mode.rkt" "hook.rkt" "fileio.rkt" "document.rkt")
(provide buffer% large-file-threshold set-plain-text-claimer! set-engine-claimer! claimed-engine-mode)

;; Which Language opens a file that would open as plain text (no Language claims it, so text-mode),
;; or #f to keep text-mode: (path -> mode name or #f). The new engine's Language sets it while its
;; preference is on (lang-plain-text.rkt; docs/TEXT-ENGINE-DESIGN.md §8, Phase 3). The Language it
;; names has a codec, which gets the file's bytes; the tab's own text% is left empty.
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
(define (claimed-engine-mode path mode0)
  (if (eq? mode0 'text-mode) (plain-text-claimer path) (engine-claimer path mode0)))

;; Documents longer than this many characters open without syntax coloring (it re-lexes the
;; whole document after edits, which gets slow). A parameter so tests can lower it.
(define large-file-threshold (make-parameter 500000))

;; The first line of a document's text (capped: a huge one-line file must not cost anything), used to
;; pick a Language from a `#lang` line.
(define (first-line-of text)
  (car (regexp-match #rx"^[^\r\n]*" (if (> (string-length text) 200) (substring text 0 200) text))))

;; PROBE CUT (wave 3, K): buffer% is a plain object. The modified flag is a boolean here for the
;; probe only; K moves it into the document. Where text used to go into the tab's text%, this
;; raises instead, so a path not yet on the engine fails loudly.
(define buffer%
  (class object%
    (init [name "untitled"] [path #f])
    (field [buf-name name] [buf-path path] [major 'text-mode] [minors '()]
           [locals (make-hasheq)] [shown? #t] [modified? #f] [read-only-why #f])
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
    ;; Keymap layers, highest priority first: minor modes, then the major mode chain.
    (define/public (get-keymaps)
      (append (append-map mode-keymaps minors) (mode-keymaps major) (list global-keymap)))
    (define/public (local-ref var [default #f])
      (hash-ref locals var (lambda () (mode-local major var default))))
    (define/public (local-set! var val) (hash-set! locals var val))
    ;; Drop the document's own value, so the Language's (if any) shows through again.
    (define/public (local-remove! var) (hash-remove! locals var))

    (define (document) (local-ref 'document #f))

    ;; ---- the file, backups, read-only (DESIGN.md §1, Shared foundations) --
    ;; What Save and Save As write: the Language's codec makes the bytes from its document.
    (define/public (file-bytes)
      (define c (mode-codec major))
      (unless c (error 'file-bytes "~a: the Language ~a has no codec, so there is nothing to save" buf-name major))
      ((codec-save c) this))
    ;; What a backup holds and how it comes back: the bytes the codec's save half makes, restored
    ;; through its load half.
    (define/public (backup-contents) (file-bytes))
    (define/public (restore-backup! contents)
      (define c (mode-codec major))
      (unless c (error 'restore-backup! "~a: the Language ~a has no codec to restore a backup through" buf-name major))
      ((codec-load c) this (if (bytes? contents) contents (string->bytes/utf-8 contents))))

    ;; Read-only, with a reason (item 7): a newer Docling schema, a .docx open in Word, Review mode.
    ;; The tab owns it; documents ask the tab.
    (define/public (read-only-reason) read-only-why)
    (define/public (set-read-only! reason)
      (set! read-only-why reason)
      (run-hook 'read-only-changed this))

    ;; ---- modified (PROBE: a boolean; K moves it into the document) ---------
    (define/public (is-modified?) modified?)
    (define/public (set-modified m)
      (set! modified? (and m #t))
      (run-hook 'buffer-modified-changed this))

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
      (define c (and claimed (mode-codec claimed)))
      (define-values (text enc eol note) (if c (values #f 'utf-8 "\n" #f) (decode-file bs)))
      (define mode0 (or (if c claimed (mode-for-path p (first-line-of text) head)) 'text-mode))
      (define taken (and (not c) (not (eq? enc 'binary))
                         (let ([m (claimed-engine-mode p mode0)])
                           (and m (mode-codec m) m))))
      (unless (or c taken)
        (error 'load-path! "PROBE: ~a (~a, ~a) has no engine Language to take it" p mode0 enc))
      (define mode (or taken mode0))
      (define c* (or c (mode-codec taken)))
      (local-set! 'encoding enc)
      (local-set! 'eol eol)
      (local-set! 'file-note note)
      (set! read-only-why #f)
      (set! buf-path p)
      (define-values (base fname dir?) (split-path p))
      (set! buf-name (path->string fname))
      ;; the document that read the old file goes (its codec, if the file is still for it, attaches
      ;; a new one), so a Language change below never mistakes it for this file
      (let ([d (local-ref 'document #f)]) (when (is-a? d text-model<%>) (local-remove! 'document)))
      (set-mode! mode)
      ((codec-load c*) this bs)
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
