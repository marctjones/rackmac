#lang racket/base
;; Code files in the text engine (E1, rackmac/lang-code-engine.rkt): a .rkt, a Scribble and a Pollen file
;; open in the engine, in the engine Language that is a child of their own; coloring
;; comes from the Language's colorer on the worker and, after any edits, equals a fresh coloring of the
;; whole text; the code commands (Toggle Comment, Indent, Run, Scribble's Enter) work through rackmac/api;
;; a Scratch Pad is the engine's; a read-only code tab refuses edits; and typing in a 5 MB file does not
;; wait on the lexer (measured, printed).
(require "no-front.rkt")   ; first: GUI tests must never take keyboard focus
(require "isolated-home.rkt")
(require (only-in "timing.rkt" budget))   ; CI runners are slower: a budget stretches there
(require rackunit racket/class racket/file racket/list racket/string (only-in racket/gui/base sleep/yield)
         syntax-color/racket-lexer
         "../rackmac/api.rkt"   ; open-file!, the buffer functions, run-command, setting-ref
         (only-in "../rackmac/mode.rkt" mode-display-name mode-chain mode-name find-mode)
         (only-in "../rackmac/frame.rkt" make-main-frame)
         "../rackmac/ext/base/commands.rkt"
         "../rackmac/ext/publishing/lang-scribble.rkt" "../rackmac/ext/publishing/lang-pollen.rkt" "../rackmac/ext/publishing/pollen-detect.rkt"
         "../rackmac/ext/code-languages/lang-code-engine.rkt"
         (only-in "../rackmac/ext/code-languages/highlight.rkt" racket-token-key)
         (only-in "../rackmac/buffer.rkt" claimed-engine-language large-file-threshold)
         (only-in "../rackmac/ext/markdown/lang-markdown-engine.rkt" markdown-mode-name)
         (only-in "../rackmac/text-engine/document.rkt" engine-document-of)
         (only-in "../rackmac/ext/code-languages/colors.rkt" state-code-marks state-code-dirty
                  code-colors-extension code-request-transaction code-result-transaction code-dirty->regions)
         ;; lexer-colorer and register-code-colorer! are Code languages' door's (#584), as an extension gets them
         (only-in "../rackmac/ext/code-languages/colorers.rkt" old-spans code-colorer-registered?)
                  (only-in "../rackmac/editor.rkt" messages-buffer)
         racket/runtime-path
         (only-in "../rackmac/ext/code-languages/worker.rkt" make-code-job run-code-job)
         (only-in "../rackmac-text/main.rkt" make-editor-state apply-transaction make-transaction
                  editor-state-text))

;; `rackmac/api` must be this very module, as it is for an extension Rackmac loads (tests/init-test.rkt)
(define-runtime-path root "..")
(current-library-collection-paths (cons root (current-library-collection-paths)))

;; This file colors a 600 KB line and a 5 MB file, to measure the engine at large sizes; the app leaves
;; files over the threshold uncolored (tests/files-test.rkt).
(large-file-threshold 100000000)
(define f (make-main-frame))
(send f reflow-container)                             ; geometry only; the frame is never shown

(define dir (make-temporary-file "rackmac-code~a" 'directory))
(define (open! name text)
  (define p (build-path dir name))
  (display-to-file text p #:exists 'replace)
  (define b (open-file! p))
  (set-current-buffer! b)
  b)
(define (text-of b) (buffer-substring 0 (buffer-length b) b))
(define (chain b) (map mode-name (mode-chain (send b get-mode))))
;; Lets the worker finish: the event loop runs its batches.
(define (wait-colored! b [secs 20])
  (define deadline (+ (current-inexact-milliseconds) (* 1000 secs)))
  (let loop ()
    (unless (code-colors-idle? b)
      (when (> (current-inexact-milliseconds) deadline) (error 'wait-colored! "still coloring"))
      (sleep/yield 0.005)
      (loop))))

;; What lexing the whole text from its start gives: the truth an incremental coloring must equal.
(define (fresh-racket-spans text)
  (define in (open-input-string text))
  (port-count-lines! in)
  (let loop ([acc '()])
    (define-values (lexeme type paren start end) (racket-lexer in))
    (cond [(eof-object? lexeme) (sort acc (lambda (a b) (< (car a) (car b))))]
          [else (define k (and (< start end) (racket-token-key lexeme type)))
                (loop (if k (cons (list (sub1 start) (sub1 end) k) acc) acc))])))

(define (old-spans-of spans)
  (sort (filter (lambda (s) (< (car s) (cadr s))) spans)
        (lambda (a b) (or (< (car a) (car b)) (and (= (car a) (car b)) (< (cadr a) (cadr b)))))))
(define (median xs) (list-ref (sort xs <) (quotient (length xs) 2)))

(test-case "Scribble's engine claimer answers for a .scrbl"
  (check-eq? (claimed-engine-language (build-path dir "d.scrbl") 'scribble-mode) 'scribble-mode))
(test-case "Save As keeps a code tab in the engine: the Scratch Pad as a .rkt, then as a Scribble file"
  (define b (new-buffer! "Scratch Pad" #:mode 'racket-mode #:text "(define z 3)\n"))
  (set-current-buffer! b)
  (define p (build-path dir "pad.rkt"))
  (parameterize ([choose-save-path (lambda (b dir) p)]) (run-command 'save-as))
  (check-equal? (file->string p) "(define z 3)\n")
  (check-true (text-engine-buffer? b) "it stays in the engine")
  (check-eq? (send b get-mode) 'racket-mode)
  (check-false (send b is-modified?))
  (wait-colored! b)
  (check-equal? (code-color-spans b) (fresh-racket-spans "(define z 3)\n"))
  (define q (build-path dir "pad.scrbl"))
  (parameterize ([choose-save-path (lambda (b dir) q)]) (run-command 'save-as))
  (check-true (text-engine-buffer? b))
  (check-eq? (send b get-mode) 'scribble-mode "the file's Language, in the engine")
  (check-equal? (text-of b) "(define z 3)\n")
  (kill-buffer! b))
(test-case "a Scribble file opens in the engine, wrapped, colored as scribble-spans, Enter indents in a form"
  (define text "#lang scribble/manual\n@title{Hello}\n\nSome @bold{prose} here. @; a comment\n")
  (define b (open! "doc.scrbl" text))
  (check-eq? (send b get-mode) 'scribble-mode)
  (check-not-false (memq 'scribble-mode (chain b)))
  (check-equal? (mode-display-name 'scribble-mode) "Scribble")
  (check-true (buffer-word-wrap? b) "Scribble wraps: it is mostly prose")
  (wait-colored! b)
  (check-equal? (code-color-spans b) (old-spans-of (scribble-spans text)))
  (replace-range! 0 0 "@section{One}\n" b)
  (wait-colored! b)
  (check-equal? (code-color-spans b) (old-spans-of (scribble-spans (text-of b))))
  ;; Enter inside @title{...}: one level deeper
  (set-current-buffer! b)
  (define at (+ 14 (string-length "#lang scribble/manual\n@title{")))
  (set-buffer-selection! at at b)
  (check-true (command-enabled? (find-command 'scribble-newline)))
  (run-command 'scribble-newline)
  (check-equal? (buffer-substring at (+ at 3) b) "\n  ")
  (kill-buffer! b))
(test-case "a Pollen file opens in the engine (when Pollen is installed), colored as pollen-spans"
  (define pdir (make-temporary-file "rackmac-pollen~a" 'directory))
  (dynamic-wind
   (lambda () (pollen-candidates (list (lambda () pdir))) (reset-pollen!) (refresh-pollen-languages!))
   (lambda ()
     (check-not-false (find-mode 'pollen-mode) "made with Pollen's Language")
     (define text (string-append "#lang pollen\n# Heading\n" (string (integer->char #x25CA)) "em{word} and "
                                 (string (integer->char #x25CA)) "; a comment\n"))
     (define b (open! "page.html.pmd" text))
     (check-eq? (send b get-mode) 'pollen-mode)
     (check-equal? (mode-display-name 'pollen-mode) "Pollen")
     (wait-colored! b)
     (check-equal? (code-color-spans b) (old-spans-of (pollen-spans text #:markdown? #t)))
     (kill-buffer! b))
   (lambda () (pollen-candidates (list (lambda () #f))) (reset-pollen!) (refresh-pollen-languages!)))
  (check-false (find-mode 'pollen-mode) "taken away with Pollen's Language")
  (check-false (code-colorer-registered? '(pollen-mode)) "its colorer too")
  (check-false (code-engine-language? 'pollen-mode) "and its registration here"))
(test-case "a Language chosen inside an edit group colors once the group ends"
  (define b (new-buffer! "g.rkt" #:mode 'racket-mode #:text "(define a 1)\n"))
  (wait-colored! b)
  (call-with-edit-group (lambda () (replace-range! 0 0 "@title{x}\n" b) (send b set-mode! 'scribble-mode)) b)
  (wait-colored! b)
  (check-equal? (code-color-spans b)
                (old-spans-of (scribble-spans "@title{x}\n(define a 1)\n")))
  (kill-buffer! b))
