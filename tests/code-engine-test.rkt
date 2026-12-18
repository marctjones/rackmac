#lang racket/base
;; Code files in the text engine (E1, rackmac/lang-code-engine.rkt): a .rkt, a Scribble and a Pollen file
;; open in the engine, in the engine Language that is a child of their own; coloring
;; comes from the Language's colorer on the worker and, after any edits, equals a fresh coloring of the
;; whole text; the code commands (Toggle Comment, Indent, Run, Scribble's Enter) work through rackmac/api;
;; a Scratch Pad is the engine's; a read-only code tab refuses edits; and typing in a 5 MB file does not
;; wait on the lexer (measured, printed).
(require "no-front.rkt")   ; first: GUI tests must never take keyboard focus
(require "isolated-home.rkt")
(require rackunit racket/class racket/file racket/list racket/string (only-in racket/gui/base sleep/yield)
         syntax-color/racket-lexer
         "../rackmac/api.rkt"   ; open-file!, the buffer functions, run-command, setting-ref
         (only-in "../rackmac/mode.rkt" mode-display-name mode-chain mode-name find-mode)
         (only-in "../rackmac/frame.rkt" make-main-frame)
         "../rackmac/commands.rkt"
         "../rackmac/lang-scribble.rkt" "../rackmac/lang-pollen.rkt" "../rackmac/pollen-detect.rkt"
         "../rackmac/lang-code-engine.rkt"
         (only-in "../rackmac/highlight.rkt" racket-token-key)
         (only-in "../rackmac/buffer.rkt" claimed-engine-mode large-file-threshold)
         (only-in "../rackmac/lang-markdown-engine.rkt" markdown-engine-mode-name)
         (only-in "../rackmac/text-engine/document.rkt" engine-document-of)
         (only-in "../rackmac/text-engine/code-colors.rkt" state-code-marks state-code-dirty
                  code-colors-extension code-request-transaction code-result-transaction code-dirty->regions)
         ;; lexer-colorer and register-code-colorer! are rackmac/api's (#584), as an extension gets them
         (only-in "../rackmac/text-engine/code-colorers.rkt" old-spans code-colorer-registered?)
         (only-in "../rackmac/eval.rkt" load-extension!)
         (only-in "../rackmac/owner.rkt" unload-extension!)
         (only-in "../rackmac/editor.rkt" messages-buffer)
         racket/runtime-path
         (only-in "../rackmac/mode.rkt" mode-user-twin)
         (only-in "../rackmac/text-engine/code-worker.rkt" make-code-job run-code-job)
         (only-in "../rackmac-text/main.rkt" make-editor-state apply-transaction make-transaction
                  editor-state-text))

;; `rackmac/api` must be this very module, as it is for an extension Rackmac loads (tests/init-test.rkt)
(define-runtime-path root "..")
(current-library-collection-paths (cons root (current-library-collection-paths)))
(define-runtime-path ini-example "../docs/examples/ini-language.rkt")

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

(define sample "#lang racket/base\n;; a comment\n(define (f x) \"a string\" #t)\n#| block\ncomment |#\n(f 1)\n")

(test-case "the engine claimers are a list: Markdown's and the code Languages' each answer for their own"
  (check-eq? (claimed-engine-mode (build-path dir "n.md") 'markdown-mode) markdown-engine-mode-name)
  (check-eq? (claimed-engine-mode (build-path dir "c.rkt") 'racket-mode) 'racket-engine-mode)
  (check-eq? (claimed-engine-mode (build-path dir "d.scrbl") 'scribble-mode) 'scribble-engine-mode)
  (check-eq? (claimed-engine-mode #f 'prog-mode) 'prog-engine-mode)
  (check-false (claimed-engine-mode (build-path dir "x.docx") 'docx-mode)))

(test-case "a .rkt file opens in the engine, a child of racket-mode, colored off the GUI thread"
  (define b (open! "a.rkt" sample))
  (check-true (text-engine-buffer? b))
  (check-eq? (send b get-mode) 'racket-engine-mode)
  (check-not-false (memq 'racket-mode (chain b)) "a child: every gate on racket-mode and prog-mode applies")
  (check-not-false (memq 'prog-mode (chain b)))
  (check-equal? (mode-display-name 'racket-engine-mode) "Racket")
  (set-current-buffer! b)
  (check-eq? (active-kind) 'code)
  (check-false (buffer-word-wrap? b) "code is unwrapped, scrolled sideways")
  (wait-colored! b)
  (define spans (code-color-spans b))
  (check-equal? spans (fresh-racket-spans sample))
  (check-not-false (member (list 32 38 'keyword) spans) "define")
  (check-not-false (findf (lambda (s) (eq? (caddr s) 'comment)) spans))
  (check-not-false (findf (lambda (s) (eq? (caddr s) 'string)) spans))
  (check-false (send b is-modified?) "coloring is not an edit")
  (check-false (send (engine-document-of b) can-undo?) "coloring is no undo step")
  (kill-buffer! b))

(test-case "after edits (a string opened and closed, a block comment, lines joined) the colors equal a fresh lex"
  (define b (open! "edits.rkt" sample))
  (wait-colored! b)
  (define (edit! s e str)
    (check-true (replace-range! s e str b))
    (wait-colored! b)
    (check-equal? (code-color-spans b) (fresh-racket-spans (text-of b)) (format "after ~s at ~a" str s)))
  (edit! 18 18 "\"")                       ; a string opened at the top: everything after changes
  (edit! 18 19 "")                         ; and closed again
  (edit! 31 31 "#|")                       ; a block comment opened
  (edit! 31 33 "")
  (edit! 30 31 "")                         ; two lines joined
  (edit! 0 0 "(define y 2)\n")
  ;; random edits, several before each result
  (define bits '("\"" "|#" "#|" ";" "\n" "define " "x" "(" ")" "#t" " " "\\"))
  (define rng (vector->pseudo-random-generator (vector 1 2 3 4 5 6)))
  (for ([round (in-range 30)])
    (for ([k (in-range (add1 (random 3 rng)))])
      (define len (buffer-length b))
      (define s (random (add1 len) rng))
      (define e (min len (+ s (random 3 rng))))
      (replace-range! s e (list-ref bits (random (length bits) rng)) b))
    (wait-colored! b)
    (check-equal? (code-color-spans b) (fresh-racket-spans (text-of b)) (format "round ~a" round)))
  (kill-buffer! b))

(test-case "Toggle Comment, Indent Lines and Run work on an engine code tab, through the seam"
  (define b (open! "cmd.rkt" "(+ 1 2)\n(+ 3 4)\n"))
  (set-current-buffer! b)
  (set-buffer-selection! 0 0 b)
  (check-true (command-enabled? (find-command 'toggle-comment)))
  (run-command 'toggle-comment)
  (check-equal? (text-of b) "; (+ 1 2)\n(+ 3 4)\n")
  (run-command 'toggle-comment)
  (check-equal? (text-of b) "(+ 1 2)\n(+ 3 4)\n")
  (set-buffer-selection! 0 12 b)
  (run-command 'indent-lines)
  (check-equal? (text-of b) "  (+ 1 2)\n  (+ 3 4)\n")
  (set-buffer-selection! 2 2 b)
  (check-true (command-enabled? (find-command 'run-selection)) "Run applies to the engine's Racket")
  (wait-colored! b)
  (check-equal? (code-color-spans b) (fresh-racket-spans (text-of b)))
  (kill-buffer! b))

(test-case "a read-only code tab refuses edits"
  (define b (open! "ro.rkt" "(define x 1)\n"))
  (send b set-read-only! "Part of Rackmac, shown read-only.")
  (check-false (replace-range! 0 0 "x" b))
  (check-equal? (text-of b) "(define x 1)\n")
  (kill-buffer! b))

(test-case "Save As keeps a code tab in the engine: the Scratch Pad as a .rkt, then as a Scribble file"
  (define b (new-buffer! "Scratch Pad" #:mode 'racket-mode #:text "(define z 3)\n"))
  (set-current-buffer! b)
  (define p (build-path dir "pad.rkt"))
  (parameterize ([choose-save-path (lambda (b dir) p)]) (run-command 'save-as))
  (check-equal? (file->string p) "(define z 3)\n")
  (check-true (text-engine-buffer? b) "it stays in the engine")
  (check-eq? (send b get-mode) 'racket-engine-mode)
  (check-false (send b is-modified?))
  (wait-colored! b)
  (check-equal? (code-color-spans b) (fresh-racket-spans "(define z 3)\n"))
  (define q (build-path dir "pad.scrbl"))
  (parameterize ([choose-save-path (lambda (b dir) q)]) (run-command 'save-as))
  (check-true (text-engine-buffer? b))
  (check-eq? (send b get-mode) 'scribble-engine-mode "the file's Language, in the engine")
  (check-equal? (text-of b) "(define z 3)\n")
  (kill-buffer! b))

(test-case "the Scratch Pad (a Racket tab the app makes) is the engine's and colored"
  (define b (new-buffer! "Scratch Pad" #:mode 'racket-mode #:text "(define z 3)\n"))
  (check-true (text-engine-buffer? b))
  (check-eq? (send b get-mode) 'racket-engine-mode)
  (wait-colored! b)
  (check-equal? (code-color-spans b) (fresh-racket-spans "(define z 3)\n"))
  (kill-buffer! b))

(test-case "a Scribble file opens in the engine, wrapped, colored as scribble-spans, Enter indents in a form"
  (define text "#lang scribble/manual\n@title{Hello}\n\nSome @bold{prose} here. @; a comment\n")
  (define b (open! "doc.scrbl" text))
  (check-eq? (send b get-mode) 'scribble-engine-mode)
  (check-not-false (memq 'scribble-mode (chain b)))
  (check-equal? (mode-display-name 'scribble-engine-mode) "Scribble")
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
     (check-not-false (find-mode 'pollen-engine-mode) "made with Pollen's Language")
     (define text (string-append "#lang pollen\n# Heading\n" (string (integer->char #x25CA)) "em{word} and "
                                 (string (integer->char #x25CA)) "; a comment\n"))
     (define b (open! "page.html.pmd" text))
     (check-eq? (send b get-mode) 'pollen-engine-mode)
     (check-equal? (mode-display-name 'pollen-engine-mode) "Pollen")
     (wait-colored! b)
     (check-equal? (code-color-spans b) (old-spans-of (pollen-spans text #:markdown? #t)))
     (kill-buffer! b))
   (lambda () (pollen-candidates (list (lambda () #f))) (reset-pollen!) (refresh-pollen-languages!)))
  (check-false (find-mode 'pollen-engine-mode) "taken away with Pollen's Language")
  (check-false (code-colorer-registered? '(pollen-mode)) "its colorer too")
  (check-false (mode-user-twin 'pollen-engine-mode) "and its shared entries")
  (check-false (code-engine-mode-of 'pollen-mode)))

(test-case "choosing Racket for a plain-text engine tab makes it a colored code document"
  (define b (open! "plain.txt" "(define a 1)\n"))
  (check-eq? (send b get-mode) 'plain-text-engine-mode)
  (send b set-mode! 'racket-engine-mode)
  (check-true (text-engine-buffer? b))
  (check-equal? (text-of b) "(define a 1)\n")
  (wait-colored! b)
  (check-equal? (code-color-spans b) (fresh-racket-spans "(define a 1)\n"))
  ;; and back to Plain Text: the colors go
  (send b set-mode! 'plain-text-engine-mode)
  (wait-colored! b)
  (check-equal? (code-color-spans b) '())
  (kill-buffer! b))

(test-case "an edit at the start of one very long line recolors in linear time"
  (define line (apply string-append (for/list ([i 100000]) "(f 1) ")))   ; 600 KB, one line
  (define b (open! "long.rkt" line))
  (wait-colored! b 30)
  (replace-range! 0 0 "\"" b)                 ; opens a string: the whole line is one token now
  (wait-colored! b 10)                        ; was quadratic in the line's length: minutes
  (replace-range! 0 1 "" b)
  (wait-colored! b 10)
  (check-equal? (code-color-spans b) (fresh-racket-spans line))
  (kill-buffer! b))

;; Where a recolor stops, on the colorer alone (no window, no worker thread): one pass over a state's
;; dirty ranges, returning the new state and the windows its results restyled.
(define pure-colorer (lexer-colorer racket-lexer racket-token-key))
(define (recolor s)
  (define regions (code-dirty->regions (editor-state-text s) (state-code-dirty s)))
  (define s1 (apply-transaction s (code-request-transaction s 'pure regions)))
  (define posts '())
  (run-code-job (make-code-job (editor-state-text s1) regions (state-code-marks s1) pure-colorer
                               #:post! (lambda (set ws final?) (set! posts (cons (list set ws final?) posts)))))
  (values (for/fold ([o s1]) ([p (reverse posts)])
            (apply-transaction o (code-result-transaction o 'pure (car p) (cadr p) #:final? (caddr p))))
          (append* (map cadr posts))))

(test-case "a recolor stops at the end of the line an edit is on, past indented lines too"
  ;; racket-lexer gives a line break and the next line's indentation as one blank-space token; that
  ;; once carried the stop forward a line at a time, to the end of the text
  (define text (apply string-append (for/list ([i 2000]) (format "(define (f~a x)\n  (let ([y ~a])\n    (+ x y)))\n" i i))))
  (define-values (s0 _w) (recolor (make-editor-state text #:extensions (list code-colors-extension))))
  (define at 29780)                           ; the "(" that starts a line: "(define (f625 x)"
  (define s1 (apply-transaction s0 (make-transaction s0 #:changes (list (list at at "z")))))
  (define-values (s2 windows) (recolor s1))
  (check-equal? windows '((29780 . 29798)) "restyled only the edited line")
  (check-equal? (filter (lambda (sp) (not (eq? (caddr sp) 'plain))) (old-spans (state-code-marks s2)))
                (fresh-racket-spans (string-append (substring text 0 at) "z" (substring text at)))))

(test-case "a colorer that raises leaves no marks behind and no job stuck; the next edit colors again"
  (define fail? #t)
  (define good (lexer-colorer racket-lexer racket-token-key))
  (register-mode! 'e1-raising-mode #:parent 'racket-mode)
  (register-code-colorer! 'e1-raising-mode
                          (lambda (path) (lambda (t regions old emit!) (if fail? (error "boom") (good t regions old emit!)))))
  (define b (new-buffer! "r.rkt" #:mode 'e1-raising-mode #:text "(define a 1)\n"))
  (check-eq? (send b get-mode) 'e1-raising-engine-mode)
  (wait-colored! b)
  (check-equal? (code-color-spans b) '() "nothing colored, nothing stale")
  (set! fail? #f)
  (replace-range! 0 0 " " b)
  (wait-colored! b)
  (check-equal? (code-color-spans b) (fresh-racket-spans " (define a 1)\n") "the line edited is colored")
  (kill-buffer! b))

(test-case "a code Language colored by its own #:highlighter, with no colorer, opens on the engine uncolored"
  (register-mode! 'e1-highlighted-mode #:parent 'prog-mode #:highlighter (lambda (b) (void)))
  (check-not-false (code-engine-mode-of 'e1-highlighted-mode))
  (define b (new-buffer! "h" #:mode 'e1-highlighted-mode #:text "x\n"))
  (check-true (text-engine-buffer? b) "in the engine (#584)")
  (check-eq? (send b get-mode) 'e1-highlighted-engine-mode)
  (wait-colored! b)
  (check-equal? (code-color-spans b) '())
  (kill-buffer! b))

;; ---- an extension's code Language (#584): loaded as Rackmac loads one, through rackmac/api --------------

;; Every line of the Activity log that holds s.
(define (messages-with s)
  (filter (lambda (l) (string-contains? l s)) (string-split (buffer-string (messages-buffer)) "\n")))
;; An extension file under dir: `#lang racket/base`, `(require rackmac/api)`, then the forms.
(define (write-ext! name . forms)
  (define p (build-path dir name))
  (with-output-to-file p #:exists 'replace
    (lambda ()
      (displayln "#lang racket/base\n(require rackmac/api)")
      (for ([f (in-list forms)]) (writeln f))))
  p)

(test-case "the example extension's code Language (docs/examples/ini-language.rkt) opens on the engine, its tokens as marks"
  (define ext (load-extension! ini-example))
  (check-true (code-colorer-registered? '(ini-mode)) "its colorer, registered through rackmac/api")
  (define text "; settings\n[main]\nname = Rackmac\n")
  (define b (open! "settings.ini" text))
  (check-true (text-engine-buffer? b))
  (check-eq? (send b get-mode) 'ini-engine-mode)
  (check-equal? (mode-display-name 'ini-engine-mode) "INI Settings")
  (check-not-false (memq 'prog-mode (chain b)) "a code Language: Toggle Comment and the line commands apply")
  (wait-colored! b)
  (check-equal? (code-color-spans b) '((0 10 comment) (11 17 heading) (18 23 keyword) (25 32 string)))
  ;; an edit colors the lines it touched
  (replace-range! (buffer-length b) (buffer-length b) "; more\nsize = 12\n" b)
  (wait-colored! b)
  (check-equal? (code-color-spans b)
                '((0 10 comment) (11 17 heading) (18 23 keyword) (25 32 string)
                  (33 39 comment) (40 45 keyword) (47 49 string)))
  (check-equal? (messages-with "INI Settings files open without coloring") '() "it colors: nothing to say")
  (kill-buffer! b)
  ;; unloading the extension takes its Language and its colorer with it
  (unload-extension! ext)
  (check-false (find-mode 'ini-mode))
  (check-false (code-colorer-registered? '(ini-mode)))
  (check-false (code-engine-mode-of 'ini-mode) "and its engine Language"))

(test-case "an extension's colorer made with whole-text-colorer colors on the engine"
  (define ext
    (load-extension!
     (write-ext! "done-lines.rkt"
                 '(define-mode done-list-mode #:label "Done List" #:parent 'prog-mode #:files '("*.done"))
                 '(define (done-spans s)
                    (for/list ([p (in-list (regexp-match-positions* #px"(?m:^DONE[^\n]*)" s))])
                      (list (car p) (cdr p) 'comment)))
                 '(register-code-colorer! 'done-list-mode (lambda (path) (whole-text-colorer done-spans))))))
  (define b (open! "week.done" "DONE call the client\ndraft the memo\nDONE file\n"))
  (check-eq? (send b get-mode) 'done-list-engine-mode)
  (wait-colored! b)
  (check-equal? (code-color-spans b) '((0 20 comment) (36 45 comment)))
  (kill-buffer! b)
  (unload-extension! ext))

(test-case "an extension's code Languages with only a #:highlighter open on the engine uncolored, each said once"
  (define ext
    (load-extension!
     (write-ext! "highlighter-only.rkt"
                 '(define-mode old-colors-mode #:label "Old Colors" #:parent 'prog-mode #:files '("*.oldc")
                    #:highlighter (lambda (b) (error "a #:highlighter never runs on the engine")))
                 '(define-mode older-colors-mode #:label "Older Colors" #:parent 'prog-mode #:files '("*.oldd")
                    #:highlighter (lambda (b) (error "a #:highlighter never runs on the engine"))))))
  (define tabs (list (open! "a.oldc" "(one)\n") (open! "b.oldc" "(two)\n")
                     (open! "c.oldd" "(three)\n") (open! "d.oldd" "(four)\n")))
  (for ([b (in-list tabs)] [mode '(old-colors-engine-mode old-colors-engine-mode
                                   older-colors-engine-mode older-colors-engine-mode)])
    (check-true (text-engine-buffer? b) "in the engine")
    (check-eq? (send b get-mode) mode)
    (wait-colored! b)
    (check-equal? (code-color-spans b) '()))
  ;; once per Language: two Languages, two files each, two lines
  (check-equal? (length (messages-with "Old Colors files open without coloring")) 1 "said once for Old Colors")
  (check-equal? (length (messages-with "Older Colors files open without coloring")) 1 "and once for Older Colors")
  (for ([b (in-list tabs)]) (kill-buffer! b))
  (unload-extension! ext))

(test-case "an extension's make that raises: its files open uncolored, said once, and other tabs still color"
  (define ext
    (load-extension!
     (write-ext! "broken-make.rkt"
                 '(define-mode broken-make-mode #:label "Broken Make" #:parent 'prog-mode #:files '("*.brk"))
                 ;; raises for a tab with no path, as a careless make would, and for a file too
                 '(register-code-colorer! 'broken-make-mode
                                          (lambda (path) (string-length (path->string path)) (error "no colorer here"))))))
  (define b1 (open! "x.brk" "(one)\n"))                ; the open does not fail
  (define b2 (new-buffer! "untitled" #:mode 'broken-make-mode #:text "(two)\n"))
  (define r (open! "after.rkt" sample))                ; another Language's tab, opened after
  (for ([b (list b1 b2)])
    (check-true (text-engine-buffer? b))
    (check-eq? (send b get-mode) 'broken-make-engine-mode)
    (wait-colored! b)
    (check-equal? (code-color-spans b) '()))
  (check-equal? (text-of b1) "(one)\n" "the file's text is in the tab")
  (wait-colored! r)
  (check-equal? (code-color-spans r) (fresh-racket-spans sample) "the coloring timer goes on for other tabs")
  ;; an edit asks for the colorer again: still not said twice. (A code tab with no colorer keeps its
  ;; dirty lines, as a large file's does, so it is never idle: only the other tab is waited for.)
  (replace-range! 0 0 " " b1)
  (replace-range! 0 0 " " r)
  (wait-colored! r)
  (check-equal? (code-color-spans b1) '())
  (check-equal? (code-color-spans r) (fresh-racket-spans (string-append " " sample)))
  (check-equal? (length (messages-with "Broken Make files open without coloring")) 1 "said once")
  (for ([b (list b1 b2 r)]) (send b set-modified #f) (kill-buffer! b))
  (unload-extension! ext))

(test-case "a Language chosen inside an edit group colors once the group ends"
  (define b (new-buffer! "g.rkt" #:mode 'racket-mode #:text "(define a 1)\n"))
  (wait-colored! b)
  (call-with-edit-group (lambda () (replace-range! 0 0 "@title{x}\n" b) (send b set-mode! 'scribble-engine-mode)) b)
  (wait-colored! b)
  (check-equal? (code-color-spans b)
                (old-spans-of (scribble-spans "@title{x}\n(define a 1)\n")))
  (kill-buffer! b))

;; ---- 5 MB: typing does not wait on the lexer -----------------------------------------------------------

(test-case "typing in a 5 MB Racket file does not wait on the lexer"
  (define src (file->string (collection-file-path "base.rkt" "racket")))
  (define one (string-append src (make-string 1 #\newline)))
  (define big (let loop ([acc '()] [n 0])
                (if (>= n 5000000) (apply string-append (reverse acc)) (loop (cons one acc) (+ n (string-length one))))))
  (define b (open! "big.rkt" big))
  (check-true (text-engine-buffer? b))
  ;; Typed as a person types: a keystroke, then 50 ms of the event loop (the worker runs, its batches
  ;; are applied). A heartbeat of 2 ms sleeps measures the longest the GUI thread was held, by the
  ;; edit, by applying a batch, or by the worker's time slice (Racket threads share one OS thread).
  (define (heartbeat! ms #:until [done? (lambda () #f)])
    (define end (+ (current-inexact-milliseconds) ms))
    (let loop ([last (current-inexact-milliseconds)] [worst 0.0])
      (cond
        [(or (> last end) (done?)) worst]
        [else (sleep/yield 0.002)
              (define now (current-inexact-milliseconds))
              (loop now (max worst (- now last 2.0)))])))
  (define (keystroke! i)
    (define t0 (current-inexact-milliseconds))
    (replace-range! (+ 200 i) (+ 200 i) "x" b)
    (- (current-inexact-milliseconds) t0))
  ;; the first coloring starts once the event loop runs
  (heartbeat! 5000 #:until (lambda () (code-color-job b)))
  (check-not-false (code-color-job b) "a coloring job runs")
  (define t-start (current-inexact-milliseconds))
  ;; only keystrokes typed while the first coloring is in flight count as "while coloring": how many
  ;; there are depends on how fast the machine colors 5 MB, but the first always is (its job was just
  ;; seen, and a job ends only when its final batch is delivered on this thread, after a yield)
  ;; (a later job is a keystroke's own line being recolored: not the first coloring)
  (define first-job (code-color-job b))
  (define typed
    (for/list ([i (in-range 40)])
      (define coloring? (eq? (code-color-job b) first-job))
      (define edit (keystroke! i))
      (list edit (heartbeat! 50) coloring?)))
  (define during (filter caddr typed))
  (check-true (caddr (car typed)) "the first keystroke is typed while the first coloring runs")
  (heartbeat! 60000 #:until (lambda () (code-colors-idle? b)))
  (check-true (code-colors-idle? b))
  (define color-ms (- (current-inexact-milliseconds) t-start))
  ;; once colored: each keystroke recolors its line; the time from the keystroke to its colors
  (define after
    (for/list ([i (in-range 40 80)])
      (define t0 (current-inexact-milliseconds))
      (define edit (keystroke! i))
      (define stall (heartbeat! 5000 #:until (lambda () (code-colors-idle? b))))
      (define colored (- (current-inexact-milliseconds) t0))
      (list edit stall colored)))
  (define n (length (code-color-spans b)))
  (define (col k xs) (map (lambda (x) (list-ref x k)) xs))
  (printf "5 MB: ~a colored tokens; whole file colored ~a ms after typing began. While coloring (~a keystrokes): keystroke median ~a ms, max ~a ms; longest GUI stall ~a ms. Once colored: keystroke median ~a ms, max ~a ms; longest GUI stall ~a ms; keystroke to colored median ~a ms, max ~a ms\n"
          n (round color-ms) (length during)
          (round (median (col 0 during))) (round (apply max (col 0 during))) (round (apply max (col 1 during)))
          (round (median (col 0 after))) (round (apply max (col 0 after))) (round (apply max (col 1 after)))
          (round (median (col 2 after))) (round (apply max (col 2 after))))
  (check-true (> n 10000))
  (check-true (< (median (col 0 during)) 20) "a keystroke costs a transaction, not a lex")
  (check-true (< (median (col 0 after)) 20) "a keystroke costs a transaction, not a lex")
  (check-true (< (median (col 2 after)) 200) "a keystroke's line is colored again at once, not the file")
  ;; the incremental result still agrees with a fresh lex
  (check-equal? (code-color-spans b) (fresh-racket-spans (text-of b)))
  (kill-buffer! b))

