#lang racket/base
;; Bold reaches a Word document without Markdown (fast path, Document kinds lane: the core's inline-format.rkt).
;; Bold, Italic, Strikethrough and Insert Link are the core's commands, run through the Language's
;; `inline-format` local, so a .docx keeps ⌘B with every md-* module left out. This file requires Word's files
;; and inline-format.rkt by path and no md-* file, and checks that none was loaded on the way (F5's question,
;; asked before Markdown has moved to ext/). docx-format-test covers the formatting itself, with Markdown loaded.
;; Owed to Markdown's move (restart plan item 19): once Markdown loads through the loader, add the unload step:
;; load word and markdown through the loader, unload markdown only, and ⌘B still makes a .docx selection bold.
(require "no-front.rkt")
(require "isolated-home.rkt")
(require rackunit racket/class racket/file racket/runtime-path (only-in racket/gui/base sleep/yield)
         "../rackmac/editor.rkt" "../rackmac/frame.rkt" "../rackmac/command.rkt" "../rackmac/keymap.rkt"
         "../rackmac/inline-format.rkt" "../rackmac/ext/word/lang-docx.rkt" "../rackmac/ext/word/docx-format.rkt"
         (only-in "../rackmac/ext/word/docx-lib.rkt" open-docx docx-body all-paragraphs)
         (only-in "../rackmac-docx/xml.rkt" x->string) (only-in "../rackmac-docx/model.rkt" block->x)
         "../rackmac-docx/tests/build.rkt")

(define-runtime-path rackmac-dir "../rackmac")
;; Declared in this namespace means some require reached it.
(define (loaded? name) (module-declared? (build-path rackmac-dir name) #f))

;; Every Markdown module in rackmac/: its md-* files and its Language.
;; Known exceptions: two md-* files still load with the engine core, through the layer lint's allow-listed
;; edges: text-engine/document.rkt -> md-engine-styles.rkt -> md-heading-state.rkt (MD-3), and
;; text-engine/document.rkt -> md-engine-inline.rkt -> md-links.rkt (MD-1). Markdown's move takes them out of
;; the core; then these exceptions go.
(define engine-core-markdown '("md-heading-state.rkt" "md-links.rkt"))
(define markdown-modules
  (cons "lang-markdown-engine.rkt"
        (for/list ([p (in-list (directory-list rackmac-dir))]
                   #:when (regexp-match? #rx"^md-.*[.]rkt$" (path->string p))
                   #:unless (member (path->string p) engine-core-markdown))
          (path->string p))))

(test-case "the probe sees what this file loaded, and no Markdown module"
  (check-true (loaded? "ext/word/docx-format.rkt") "the probe sees a module this file requires")
  (check-true (loaded? "inline-format.rkt"))
  (check-true (> (length markdown-modules) 10) "the md-* files were found")
  (for ([m (in-list markdown-modules)])
    (check-false (loaded? m) m)))

(define f (make-main-frame))
(define (pump [n 8]) (for ([i n]) (sleep/yield 0.01)))
(define dir (make-temporary-file "rackmac-docxinline~a" 'directory))

(define (open-sample)
  (define p (build-path dir (format "sample~a.docx" (current-milliseconds))))
  (call-with-output-file p #:exists 'truncate
    (lambda (o)
      (write-bytes (docx-bytes "<w:p><w:r><w:t xml:space=\"preserve\">The Company shall pay the fee.</w:t></w:r></w:p>") o)))
  (define b (open-file! p))
  (set-current-buffer! b)
  (pump)
  b)

(define (doc) (current-document))
(define (first-para-xml) (x->string (block->x (car (all-paragraphs (docx-body (send (doc) get-model)))))))
(define (key-command b str)
  (let-values ([(kind name) (lookup-key (send b get-keymaps) (list (parse-key str)))]) name))

(test-case "⌘B on a .docx runs the core's Bold, which makes the selection bold"
  (define b (open-sample))
  (check-eq? (send b get-mode) 'docx-mode)
  (check-true (has-inline-format? b) "Word names an inline-format")
  (check-true (inline-formattable? b))
  (check-equal? (key-command b "Mod-b") 'toggle-bold)
  (send (doc) set-position 4 11)                    ; "Company"
  (pump 2)
  (run-command 'toggle-bold)
  (pump 3)
  (check-regexp-match #rx"<w:b/>" (first-para-xml))
  (check-true (send b is-modified?))
  (check-regexp-match #rx"<w:b/>" (x->string (block->x (car (all-paragraphs (docx-body (open-docx (send (doc) file-bytes))))))))
  (run-command 'toggle-bold)                        ; off again
  (pump 3)
  (check-false (regexp-match? #rx"<w:b" (first-para-xml))))

(test-case "still no Markdown module once a .docx is open and formatted"
  (for ([m (in-list markdown-modules)])
    (check-false (loaded? m) m)))
