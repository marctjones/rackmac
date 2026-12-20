#lang racket/base
;; The toolbar follows the tab (docs/UI-DESIGN.md §2.3.1, the menus' rule of §2.10.1 applied to the
;; bar): for each kind of tab, the buttons in order and which are lit. A group that belongs to another
;; kind is absent; a read-only tab drops the buttons that change the document; what could apply but
;; does not right now is dimmed. A person's own buttons follow the same rules. Everything goes through
;; the real, hidden main window (tests/no-front.rkt), wide enough that nothing folds into More.
(require "no-front.rkt")   ; first: GUI tests must never take keyboard focus
(require "isolated-home.rkt")   ; second: before any ../rackmac module reads a setting
(require rackunit racket/class racket/file racket/list racket/runtime-path racket/gui/base
         "../rackmac/ext/base/commands.rkt" "../rackmac/editor.rkt" "../rackmac/frame.rkt" "../rackmac/list-search.rkt" "../rackmac/command.rkt"
         "../rackmac/projection.rkt" "../rackmac/ext/markdown/md-view.rkt" "../rackmac/hook.rkt" "../rackmac/toolbar.rkt"
         "../rackmac/app.rkt"    ; every feature module, so every toolbar item that exists is registered
         "builtins.rkt")         ; and every built-in extension's (Comments, Tables…), since they left app.rkt

(define home (make-temporary-file "rackmac-toolbar-kinds~a" 'directory))
(void (putenv "RACKMAC_HOME" (path->string home)))
(define-runtime-path docling-fixtures "data/docling")
(define-runtime-path docx-corpus "../rackmac-docx/tests/corpus")
(define f (make-main-frame))
(send f resize 2400 800)                     ; wide: nothing folds into More
(define tb (main-toolbar))
(define (pump) (for ([i 5]) (sleep/yield 0.01)))

;; ---- the kinds, as real tabs (as tests/menu-kinds-test.rkt makes them) --------------------------

(define (close-all!) (for ([b (in-list (visible-buffers))]) (kill-buffer! b)))
(define (show! b) (set-current-buffer! b) b)
(define (copy-fixture dir name)
  (define p (make-temporary-file (string-append "~a-" name) #f home))
  (delete-file p)
  (copy-file (build-path dir name) p)
  p)
(define (note!) (show! (new-buffer! "note.md" #:mode 'markdown-mode)))
(define kinds
  (list
   (cons 'start void)
   (cons 'note note!)
   (cons 'note-source (lambda () (define b (note!)) (set-markdown-view! b 'source) b))
   (cons 'note-read-only (lambda () (define b (note!)) (send b set-read-only! "Read-only: locked.") b))
   (cons 'text (lambda () (show! (new-buffer! "plain.txt" #:mode 'text-mode))))
   (cons 'code (lambda () (show! (new-buffer! "code.rkt" #:mode 'racket-mode))))
   (cons 'scribble (lambda () (show! (new-buffer! "doc.scrbl" #:mode 'scribble-mode))))
   (cons 'text-first (lambda ()
                       (define p (build-path home "settings.rkt"))
                       (display-to-file "#lang rackmac/settings\n" p #:exists 'truncate)
                       (show! (open-file! p))))
   (cons 'docling (lambda () (show! (open-file! (copy-fixture docling-fixtures "docx_comments.docx.json")))))
   (cons 'docling-json (lambda () (show! (open-file! (copy-fixture docling-fixtures "docx_comments.docx.json")))
                         (run-command 'toggle-docling-source)))
   (cons 'docx (lambda () (show! (open-file! (copy-fixture docx-corpus "pandoc-redline.docx")))))
   (cons 'docx-in-word (lambda ()
                         (define p (copy-fixture docx-corpus "pandoc-redline.docx"))
                         (define-values (dir name _) (split-path p))
                         (with-output-to-file (build-path dir (string-append "~$" (path->string name))) #:exists 'truncate
                           (lambda () (write-bytes (bytes-append (bytes 3) #"Pat" (make-bytes 8 0)))))
                         (show! (open-file! p))))))

(define (in-kind! k) (close-all!) ((cdr (assq k kinds))) (pump))
;; The bar: each button's command, with - when it is dimmed.
(define (bar)
  (for/list ([n (in-list (send tb button-commands))])
    (if (send (send tb button-for n) is-enabled?) n (string->symbol (format "-~a" n)))))


;; ---- the goldens ------------------------------------------------------------------------------
;; A name with - in front is dimmed. Undo, Redo, Cut and Copy are dimmed in a fresh tab (nothing to
;; undo, nothing selected); a .docx keeps them because Undo works there after Accept (#526).

(define file-edit '(new-note open-file save -undo -redo -cut -copy paste find))
(define goldens
  `((start new-note open-file)
    (note ,@file-edit toggle-bold toggle-italic insert-link heading-menu toggle-bulleted-list
          toggle-numbered-list toggle-checklist export-menu toggle-markdown-view command-palette)
    (note-source ,@file-edit toggle-bold toggle-italic insert-link heading-menu toggle-bulleted-list
                 toggle-numbered-list toggle-checklist export-menu toggle-markdown-view command-palette)
    (note-read-only new-note open-file save -copy find export-menu toggle-markdown-view command-palette)
    (text ,@file-edit command-palette)
    (code ,@file-edit run-selection command-palette)
    (scribble ,@file-edit command-palette)
    (text-first new-note open-file -save -undo -redo -cut -copy paste find command-palette)
    (docling new-note open-file -save -undo -redo -cut -copy paste find toggle-bold toggle-italic
             docling-underline insert-link docling-type-menu -docling-list-bulleted -docling-list-numbered
             toggle-docling-labels toggle-docling-source command-palette)
    (docling-json new-note open-file -save -copy find -toggle-docling-labels toggle-docling-source command-palette)
    (docx new-note open-file -save -undo -redo cut copy paste find
          toggle-bold toggle-italic docx-underline insert-link docx-style-menu docx-align-menu docx-bulleted-list docx-numbered-list
          docx-track-changes docx-previous-change docx-next-change
          -docx-accept-change -docx-reject-change docx-markup-menu toggle-comments command-palette)
    (docx-in-word new-note open-file -save copy find docx-previous-change docx-next-change docx-markup-menu
                  toggle-comments command-palette)))

(for ([g (in-list goldens)])
  (test-case (format "the bar of a ~a tab" (car g))
    (in-kind! (car g))
    (check-equal? (bar) (cdr g))
    (check-equal? (send tb overflow-commands) '() "nothing folded at this width")))

(test-case "the rules, said once more: groups of other kinds are absent, read-only drops the editing buttons"
  (define (cmds k) (in-kind! k) (map (lambda (n) (string->symbol (regexp-replace #rx"^-" (symbol->string n) ""))) (bar)))
  (for ([k '(note docling docx code)])
    (define here (cmds k))
    (check-equal? (and (memq 'toggle-bold here) #t) (and (memq k '(note docling docx)) #t) (format "Bold on ~a" k))
    (check-equal? (and (memq 'docx-next-change here) #t) (eq? k 'docx) (format "Track Changes on ~a" k))
    (check-equal? (and (memq 'run-selection here) #t) (eq? k 'code) (format "Run on ~a" k)))
  (for ([k '(note-read-only docling-json docx-in-word)])
    (define here (cmds k))
    (for ([c '(undo redo cut paste toggle-bold docling-type-menu docx-accept-change docx-underline docx-align-menu docx-numbered-list)])
      (check-false (memq c here) (format "~a is off a read-only ~a tab" c k)))))

(test-case "the bar changes when the tab turns read-only, and back"
  (define b (note!))
  (pump)
  (check-not-false (memq 'toggle-bold (send tb button-commands)))
  (send b set-read-only! "Read-only: locked.")
  (pump)
  (check-false (memq 'toggle-bold (send tb button-commands)) "read-only-changed rebuilt the bar")
  (send b set-read-only! #f)
  (pump)
  (check-not-false (memq 'toggle-bold (send tb button-commands))))

(test-case "a person's own buttons follow the same rules"
  ;; Insert Date for every tab; Bold, added for notes, is an editing button
  (set-toolbar-layout! '((insert-date . #f) (toggle-bold . markdown-mode)) '((find . #f)))
  (in-kind! 'text)
  (check-not-false (memq 'insert-date (send tb button-commands)) "added")
  (check-false (memq 'find (send tb button-commands)) "hidden by the person")
  (check-false (memq 'toggle-bold (send tb button-commands)) "a note's button stays on notes")
  (in-kind! 'start)
  (check-equal? (send tb button-commands) '(new-note open-file) "nothing of theirs on the start screen")
  (in-kind! 'docx)
  (check-false (send (send tb button-for 'insert-date) is-enabled?) "dimmed where it cannot apply")
  (in-kind! 'note-read-only)
  (check-not-false (memq 'toggle-bold (map (lambda (it) (toolbar-item-command it)) (toolbar-items)))
                   "Bold is registered")
  (check-false (memq 'toggle-bold (send tb button-commands)) "an editing button: off a read-only note")
  (set-toolbar-layout! '() '()))

(define stub-list
  (new (class* object% (list-projection<%>)
         (super-new)
         (define/public (projection-text) "row 1\nrow 2")
         (define/public (projection-title) "Stub list")
         (define/public (projection-selected-text) "row 1")
         (define/public (projection-select-all!) (void))
         (define/public (projection-find! q dir) #t))))

(test-case "a list taking the keyboard re-asks the buttons: Copy acts on it, Save is not offered"
  (in-kind! 'text)
  (define (lit? n) (send (send tb button-for n) is-enabled?))
  (check-true (lit? 'save))
  (parameterize ([projection-in-focus (lambda () stub-list)])
    (run-hook 'keyboard-focus-changed)
    (check-true (lit? 'copy))
    (check-false (lit? 'save)))
  (run-hook 'keyboard-focus-changed)
  (check-true (lit? 'save)))

(module+ main
  (for ([k (in-list (map car kinds))]) (in-kind! k) (printf "~s\n" (cons k (bar)))))
