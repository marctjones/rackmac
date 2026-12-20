#lang racket/base
;; Bold outlives Markdown's unload (restart plan item 19, owed by tests/docx-inline-format-test.rkt at Word's move).
;; Word and Markdown load through the loader, as Rackmac loads them (with-builtin-extensions; rule 6: no static
;; require of ext/ here). Markdown is unloaded with its dependents, none with only these two loaded, and ⌘B still
;; makes a .docx selection bold: Bold is the core's command (inline-format.rkt), so nothing Markdown registered is
;; on its path. docx-inline-format-test.rkt covers the
;; same with Word required by path and Markdown never loaded; docx-format-test the formatting itself.
;; The .docx is read back from its saved bytes with this file's own rackmac-docx instance: the loaded Word has
;; its own (rackmac-docx is not attached to an extension's namespace), so its model's structs are not ours.
(require "no-front.rkt")   ; first: GUI tests must never take keyboard focus
(require "isolated-home.rkt")
(require rackunit racket/class racket/file (only-in racket/gui/base sleep/yield)
         "../rackmac/editor.rkt" "../rackmac/frame.rkt" "../rackmac/command.rkt" "../rackmac/keymap.rkt"
         "with-builtin-extensions.rkt"
         (only-in "../rackmac/eval.rkt" loaded-extensions unload-extension/dependents!)
         (only-in "../rackmac/owner.rkt" extension-name extension-unloaded?)
         (only-in "../rackmac-docx/main.rkt" open-docx docx-body all-paragraphs)
         (only-in "../rackmac-docx/xml.rkt" x->string) (only-in "../rackmac-docx/model.rkt" block->x)
         "../rackmac-docx/tests/build.rkt")

(define f (make-main-frame))
(define (pump [n 8]) (for ([i n]) (sleep/yield 0.01)))
(define dir (make-temporary-file "rackmac-docxboldunload~a" 'directory))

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
;; The first paragraph as XML, read from the document's bytes as they would be saved.
(define (first-para-xml)
  (x->string (block->x (car (all-paragraphs (docx-body (open-docx (send (doc) file-bytes))))))))
(define (key-command b str)
  (let-values ([(kind name) (lookup-key (send b get-keymaps) (list (parse-key str)))]) name))

;; with-builtin-extensions unloads both again on exit; Markdown's second unload does nothing (owner.rkt).
(with-builtin-extensions '(word markdown)
 (define (named n) (for/first ([e (in-list (loaded-extensions))] #:when (equal? (extension-name e) n)) e))
 (define word (named "word"))

 (test-case "Markdown unloads alone: Word is not its dependent"
  (check-true (and word (named "markdown") #t) "the loader loaded Word and Markdown")
  (check-equal? (map extension-name (unload-extension/dependents! (named "markdown"))) '("markdown"))
  (check-false (named "markdown"))
  (check-false (extension-unloaded? word)))

 (test-case "with Markdown unloaded, ⌘B on a .docx still makes the selection bold"
  (define b (open-sample))
  (check-eq? (send b get-mode) 'docx-mode)
  (check-equal? (key-command b "Mod-b") 'toggle-bold)
  (send (doc) set-position 4 11)                    ; "Company"
  (pump 2)
  (run-command 'toggle-bold)
  (pump 3)
  (check-regexp-match #rx"<w:b/>" (first-para-xml))
  (check-true (send b is-modified?))
  (run-command 'toggle-bold)                        ; off again
  (pump 3)
  (check-false (regexp-match? #rx"<w:b" (first-para-xml)))))
