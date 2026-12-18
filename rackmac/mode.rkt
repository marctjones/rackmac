#lang racket/base
;; Major and minor modes. A mode bundles a keymap, buffer-local defaults, file
;; patterns, enable/disable hooks and a highlighter. Modes inherit through `parent`.
;; Pure (no GUI).
;;
;; A Language whose file is not its text supplies a codec (DESIGN.md §1, Shared foundations item
;; 2): `load` fills the document from the file's bytes, `save` makes the bytes from the document.
;; Save, Save As and recovery go through it; without one, a document is its decoded text. Such a
;; Language is often recognized by `#:sniff`, which sees the file's first bytes before anything
;; decodes them, so a zip is not mistaken for a binary file and a Docling JSON file is not
;; mistaken for any other .json.
;;
;; A Language may name its structure provider (`#:structure`, TEXT-ENGINE-DESIGN §4.5): the tree an
;; engine state keeps for its text. Opaque here (mode.rkt is pure and knows no provider);
;; text-engine/structure.rkt reads it, after its own registry, through the Language's ancestors.
;;
;; A Language may say which kind of document it is (`#:kind`, PLATFORM-DESIGN §10.3 point 3; #560): a
;; symbol that document-kind.rkt's `active-kind` answers for its tabs, before its fixed list of the
;; built-in kinds, so an extension's Language drives the menus and the commands' `#:when` as a
;; built-in kind does. A child Language inherits its parent's. Whether a mode is a major or a minor
;; one is `#:minor?` (until #560 that was `#:kind 'major` / `#:kind 'minor`, which now raise).
(require racket/list racket/string syntax/location (for-syntax racket/base)
         "keymap.rkt" "hook.rkt" "owner.rkt" "definition-site.rkt")
(provide (struct-out mode) (struct-out codec) define-mode register-mode! find-mode all-modes
         mode-display-name mode-chain mode-keymaps set-mode-engine-resolver! mode-local mode-codec
         mode-for-path mode-user-keymap sniff-size mode-structure-provider mode-document-kind
         share-user-entries! mode-user-twin)

;; role: 'major or 'minor. doc-kind: the document kind #:kind named, or #f (mode-document-kind asks the ancestors).
(struct mode (name role parent keymap files locals on-enable on-disable doc label first-line
                   sniff file-codec structure doc-kind))
;; load: (document bytes) -> void: the document, already set to the Language, now shows the file
;; (opening gives it an empty document; restoring a backup, one that holds something);
;; save: (document) -> bytes.
(struct codec (load save))

;; How many of a file's first bytes `#:sniff` sees.
(define sniff-size 4096)

(define modes (make-hasheq))

(define (register-mode! name
                        #:minor? [minor? #f]           ; a minor mode, turned on and off per document
                        #:kind [doc-kind #f]           ; the kind of document it is, for the menus (a symbol)
                        #:parent [parent #f]
                        #:keymap [keymap #f]
                        #:files [files '()]
                        #:locals [locals '()]     ; alist: variable -> default value
                        #:on-enable [on-enable #f]
                        #:on-disable [on-disable #f]
                        #:doc [doc ""]
                        #:label [label #f]             ; what users see, e.g. "Plain Text"
                        #:first-line [first-line #f]   ; regexp: a document whose first line matches is this Language
                        #:sniff [sniff #f]             ; byte regexp or (bytes -> any), on the file's first bytes
                        #:codec [codec #f]             ; a codec: the file is not the document's text
                        #:structure [structure #f]     ; its structure provider (text-engine/structure.rkt)
                        #:site [site #f])              ; where it was defined (a srcloc), for Show Definition
  (check-document-kind! name doc-kind)
  (define role (if minor? 'minor 'major))
  (define old (hash-ref modes name #f))
  (define old-site (set-site! 'mode name (or site (extension-site))))
  (hash-set! modes name (mode name role parent keymap files locals on-enable on-disable doc label first-line
                              sniff codec structure doc-kind))
  (register-undo! 'mode (lambda ()
                          (restore-site! 'mode name old-site)
                          (if old (hash-set! modes name old) (hash-remove! modes name))))
  (run-hook 'mode-registered name))

;; #:kind is a symbol naming a kind of document. 'start is the start screen, never a tab's; 'major and
;; 'minor were #:kind's meaning before #560, so an old init file is told rather than changed in meaning.
(define (check-document-kind! name k)
  (cond
    [(not k) (void)]
    [(memq k '(major minor))
     (raise-arguments-error 'define-mode
                            (format "#:kind names the kind of document a Language is; for a minor mode write #:minor? #t~a"
                                    (if (eq? k 'major) ", and for a major one leave both out" ""))
                            "mode" name "#:kind" k)]
    [(eq? k 'start) (raise-arguments-error 'define-mode "'start is the start screen's kind, not a document's" "mode" name)]
    [(not (symbol? k)) (raise-argument-error 'define-mode "(or/c symbol? #f) for #:kind" k)]
    [else (void)]))

;; The use records its own srcloc (definition-site.rkt), as define-command does.
(define-syntax (define-mode stx)
  (syntax-case stx ()
    [(_ name arg ...) (quasisyntax (register-mode! 'name #:site (quote-srcloc #,stx) arg ...))]))

(define (find-mode name) (hash-ref modes name #f))

;; The label users see: the mode's #:label, else its name without "-mode", title-cased.
(define (mode-display-name name)
  (define m (find-mode name))
  (or (and m (mode-label m))
      (string-titlecase (string-replace (regexp-replace #rx"-mode$" (symbol->string name) "") "-" " "))))
(define (all-modes [role #f])   ; 'major, 'minor, or #f for both
  (sort (for/list ([m (in-hash-values modes)] #:when (or (not role) (eq? role (mode-role m)))) m)
        symbol<? #:key mode-name))

;; The mode followed by its ancestors, most specific first.
(define (mode-chain name)
  (let loop ([n name])
    (define m (and n (find-mode n)))
    (if m (cons m (loop (mode-parent m))) '())))

;; Keymaps that init files add to (bind-key! ... #:mode 'x); created on first use and
;; consulted before the mode's own keymap.
(define user-keymaps (make-hasheq))
(define (mode-user-keymap name)
  (hash-ref! user-keymaps name (lambda () (make-keymap name))))

;; A Language in the new text engine that replaces one on text% (markdown-engine-mode for
;; markdown-mode) answers to the old one's name in a person's own entries: shortcuts.rkt's and
;; bind-key!'s (`mode-keymaps` below) and toolbar.rkt's (toolbar.rkt). The person's files were
;; written before the switch and name the Language they know; the switch must not silently drop
;; them. Only their own entries: the old Language's built-in keymap, toolbar items, locals and
;; highlighter are text%'s and stay with it. Goes with text% (Wave G), when the old names do.
(define user-twins (make-hasheq))      ; engine Language -> the text% Language it replaces
(define (share-user-entries! name old) (hash-set! user-twins name old))
(define (mode-user-twin name) (hash-ref user-twins name #f))

;; Which engine Language a tab of a Language opens in, as editor.rkt's tab-engine-for answers (a
;; registration first, then a claim, then the ancestors'), and which engine Language claims a name
;; alone (buffer.rkt's claimed-engine-mode): (name -> name or #f) each. lang-engines.rkt sets them,
;; since this module cannot require those.
(define engine-of (lambda (name) #f))
(define claimed-by (lambda (name) #f))
(define (set-mode-engine-resolver! tab-engine claimed) (set! engine-of tab-engine) (set! claimed-by claimed))

;; A Language with no codec of its own (an extension's child of markdown-mode or of a code Language)
;; runs on the engine Language its nearest claimed ancestor opens as (buffer.rkt's tab-codec), so it
;; takes that engine Language's keys too: its keymap and the person's keymap for it, just above the
;; ancestor it replaces and below the child's own (wave 3, K's gap). A Language with a codec (an engine
;; Language itself) is as before: text-mode, Markdown's old parent, does not bring plain text's.
(define (mode-keymaps name)
  (define chain (mode-chain name))
  (define (own m)
    (define twin (mode-user-twin (mode-name m)))
    (filter values (list (hash-ref user-keymaps (mode-name m) #f)
                         (and twin (hash-ref user-keymaps twin #f))
                         (mode-keymap m))))
  ;; only a major Language with a claimed ancestor (the old name the engine Language replaces); a
  ;; minor mode, or a Language outside the claimed trees, borrows nothing
  (define borrows? (and (pair? chain) (eq? (mode-role (car chain)) 'major) (not (mode-codec (car chain)))))
  (define at (and borrows? (for/first ([m (in-list chain)] #:when (claimed-by (mode-name m))) m)))
  (define e (and at (engine-of name)))
  (define e-mode (and e (not (memq e (map mode-name chain))) (find-mode e)))
  (remove-duplicates
   (append* (for/list ([m (in-list chain)])
              (if (and e-mode (eq? m at)) (append (own e-mode) (own m)) (own m))))
   eq?))

;; The value from the most specific mode that sets `var`, even when that value is #f
;; (a child of text-mode can turn wrapping off).
(define (mode-local name var [default #f])
  (define p (for/or ([m (in-list (mode-chain name))]) (assq var (mode-locals m))))
  (if p (cdr p) default))


;; The Language's structure provider as #:structure named it (its own or an ancestor's), or #f.
(define (mode-structure-provider name)
  (for/or ([m (in-list (mode-chain name))]) (mode-structure m)))

;; The kind of document the Language says it is (its own #:kind or an ancestor's), or #f.
(define (mode-document-kind name)
  (for/or ([m (in-list (mode-chain name))]) (mode-doc-kind m)))

;; The Language's codec (its own or an ancestor's), or #f: the file is the decoded text.
(define (mode-codec name)
  (for/or ([m (in-list (mode-chain name))]) (mode-file-codec m)))

(define (glob->regexp g)
  (regexp (string-append
           "^"
           (apply string-append
                  (for/list ([c (in-string g)])
                    (case c [(#\*) ".*"] [(#\?) "."] [(#\.) "[.]"] [else (regexp-quote (string c))])))
           "$")))

;; The Language for a file: one whose #:first-line pattern matches the document's first line
;; (a `#lang` line names its language better than the file name does), else one whose #:sniff
;; recognizes the file's first bytes (`head`, up to `sniff-size` of them, undecoded), else one whose
;; #:files pattern matches the name. `first-line` and `head` are #f when the file is not at hand.
(define (mode-for-path path [first-line #f] [head #f])
  (define file (let-values ([(base name dir?) (split-path path)]) (path->string name)))
  (define majors (all-modes 'major))
  (or (and first-line
           (for/or ([m (in-list majors)])
             (and (mode-first-line m) (regexp-match? (mode-first-line m) first-line) (mode-name m))))
      (and head
           (for/or ([m (in-list majors)])
             (define sniff (mode-sniff m))
             (and sniff
                  (if (procedure? sniff) (sniff head) (regexp-match? sniff head))
                  (mode-name m))))
      (for/or ([m (in-list majors)])
        (and (for/or ([g (in-list (mode-files m))]) (regexp-match? (glob->regexp g) file))
             (mode-name m)))))
