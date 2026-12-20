#lang racket/base
;; An extension's code Language (#584), loaded as Rackmac loads one: Code languages is loaded through the loader
;; (rule 6: no static require of ext/ here), and an extension requires rackmac/api and its door,
;; rackmac/ext/code-languages/api, which rule 4 gives it from that loaded instance. What the test reads of the
;; colors comes from the same instance (extension-ref). Split from tests/code-engine-test.rkt at Code languages' move.
(require "no-front.rkt")   ; first: GUI tests must never take keyboard focus
(require "isolated-home.rkt")
(require rackunit racket/class racket/file racket/string (only-in racket/gui/base sleep/yield)
         syntax-color/racket-lexer racket/runtime-path
         "../rackmac/api.rkt"   ; open-file!, the buffer functions
         (only-in "../rackmac/mode.rkt" mode-display-name mode-chain mode-name find-mode)
         (only-in "../rackmac/frame.rkt" make-main-frame)
         (only-in "../rackmac/eval.rkt" load-extension! load-builtin-extensions! extension-ref)
         (only-in "../rackmac/owner.rkt" unload-extension!)
         (only-in "../rackmac/editor.rkt" messages-buffer))

;; `rackmac/api` must be this very module, as it is for an extension Rackmac loads (tests/init-test.rkt)
(define-runtime-path root "..")
(current-library-collection-paths (cons root (current-library-collection-paths)))
(define-runtime-path ini-example "../docs/examples/ini-language.rkt")

(define f (make-main-frame))
(send f reflow-container)                             ; geometry only; the frame is never shown

(define code-languages (car (load-builtin-extensions! #:only '("code-languages"))))
(define (cl name) (extension-ref code-languages name))
(define (code-color-spans b) ((cl 'code-color-spans) b))
(define (code-colors-idle? b) ((cl 'code-colors-idle?) b))
(define (code-engine-language? n) ((cl 'code-engine-language?) n))
(define (code-colorer-registered? names) ((cl 'code-colorer-registered?) names))
(define (racket-token-key lexeme type) ((cl 'racket-token-key) lexeme type))

(define dir (make-temporary-file "rackmac-code-ext~a" 'directory))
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

(define sample "#lang racket/base\n;; a comment\n(define (f x) \"a string\" #t)\n#| block\ncomment |#\n(f 1)\n")

;; ---- an extension's code Language (#584): loaded as Rackmac loads one, through rackmac/api --------------

;; Every line of the Activity log that holds s.
(define (messages-with s)
  (filter (lambda (l) (string-contains? l s)) (string-split (buffer-string (messages-buffer)) "\n")))
;; The door an extension requires beside rackmac/api. (Built as a string, so rule 6's scan of this file's require
;; forms does not take the extension's require for this test's own.)
(define door "rackmac/ext/code-languages/api")
;; An extension file under dir: `#lang racket/base`, a require of rackmac/api and the door, then the forms.
(define (write-ext! name . forms)
  (define p (build-path dir name))
  (with-output-to-file p #:exists 'replace
    (lambda ()
      (printf "#lang racket/base\n(require rackmac/api ~a)\n" door)
      (for ([f (in-list forms)]) (writeln f))))
  p)

(test-case "the example extension's code Language (docs/examples/ini-language.rkt) opens on the engine, its tokens as marks"
  (define ext (load-extension! ini-example))
  (check-true (code-colorer-registered? '(ini-mode)) "its colorer, registered through rackmac/api")
  (define text "; settings\n[main]\nname = Rackmac\n")
  (define b (open! "settings.ini" text))
  (check-true (text-engine-buffer? b))
  (check-eq? (send b get-mode) 'ini-mode)
  (check-equal? (mode-display-name 'ini-mode) "INI Settings")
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
  (check-false (code-engine-language? 'ini-mode) "and its registration here"))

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
  (check-eq? (send b get-mode) 'done-list-mode)
  (wait-colored! b)
  (check-equal? (code-color-spans b) '((0 20 comment) (36 45 comment)))
  (kill-buffer! b)
  (unload-extension! ext))

(test-case "an extension's code Languages with no colorer open on the engine uncolored, each said once"
  (define ext
    (load-extension!
     (write-ext! "no-colorer.rkt"
                 '(define-mode old-colors-mode #:label "Old Colors" #:parent 'prog-mode #:files '("*.oldc"))
                 '(define-mode older-colors-mode #:label "Older Colors" #:parent 'prog-mode #:files '("*.oldd")))))
  (define tabs (list (open! "a.oldc" "(one)\n") (open! "b.oldc" "(two)\n")
                     (open! "c.oldd" "(three)\n") (open! "d.oldd" "(four)\n")))
  (for ([b (in-list tabs)] [mode '(old-colors-mode old-colors-mode
                                   older-colors-mode older-colors-mode)])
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
    (check-eq? (send b get-mode) 'broken-make-mode)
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
