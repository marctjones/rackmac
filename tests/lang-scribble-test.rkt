#lang racket/base
;; Scribble as a Language (#419, rackmac/lang-scribble.rkt): chosen by extension or by a first
;; line of `#lang scribble/...`, listed in Set Language and the status bar, colors `@` forms
;; apart from prose, and Toggle Comment and Enter understand `@`.
(require "headless-host.rkt")   ; first: Rally's host is the headless one; racket/gui is never loaded
(require "isolated-home.rkt")   ; second: before any ../rackmac module reads a setting
(require (only-in "rally-window.rkt" pump! pump-for!))   ; Rally's loop
(require rackunit racket/class racket/file racket/list
         "../rackmac/editor.rkt" "../rackmac/command.rkt" "../rackmac/ext/base/commands.rkt"
         "../rackmac/keymap.rkt" "../rackmac/mode.rkt" "../rackmac/modes.rkt"
         "../rackmac/status.rkt" "../rackmac/ext/base/status-defaults.rkt"
         "../rackmac/ext/publishing/lang-scribble.rkt"
         (only-in "../rackmac/ext/markdown/lang-markdown-engine.rkt")        ; markdown-mode, as app.rkt loads it
         (only-in "../rackmac/ext/code-languages/lang-code-engine.rkt" code-colors-idle? code-color-spans)   ; Scribble's engine child (E1)
         (only-in "../rackmac/buffer-api.rkt" buffer-length buffer-substring set-buffer-selection!
                  text-engine-buffer?
                  buffer-selection-start))

(define dir (make-temporary-file "rackmac-scribble~a" 'directory))
(define (write-file! name text) (define p (build-path dir name)) (display-to-file text p) p)

(define (fresh! text #:mode [m 'scribble-mode] #:sel [sel #f])   ; through the seam
  (define b (new-buffer! "t.scrbl" #:mode m #:text text))
  (set-current-buffer! b)
  (if sel (set-buffer-selection! (car sel) (cdr sel) b) (set-buffer-selection! 0 0 b))
  b)
(define (text-of b) (buffer-substring 0 (buffer-length b) b))
;; the Language or its engine child (E1)
(define (is? b m) (and (memq m (map mode-name (mode-chain (send b get-mode)))) #t))

;; The status bar's own text for the current document.
(define (status-texts)
  (for*/list ([seg (in-list (status-segments))]
              [t (in-value ((status-segment-thunk seg)))]
              #:when (string? t))
    t))

;; ---- choosing the Language ----------------------------------------------------------------

(test-case "*.scrbl is Scribble, *.rkt is still Racket"
  (check-eq? (mode-for-path (build-path dir "a.scrbl")) 'scribble-mode)
  (check-eq? (mode-for-path (build-path dir "a.rkt")) 'racket-mode)
  (check-eq? (mode-for-path (build-path dir "a.md")) 'markdown-mode))

(test-case "a first line of #lang scribble/... makes Scribble, whatever the extension"
  (for ([line '("#lang scribble/manual" "#lang scribble/base" "#lang scribble/text" "#lang scribble/lp2"
                "#lang   scribble/doc" "#lang scribble")])
    (check-eq? (mode-for-path (build-path dir "n.txt") line) 'scribble-mode line))
  (check-eq? (mode-for-path (build-path dir "n.rkt") "#lang scribble/manual") 'scribble-mode
             "the #lang line outranks the extension")
  (check-false (mode-for-path (build-path dir "n.txt") "#lang racket/base"))
  (check-false (mode-for-path (build-path dir "n.txt") "#lang scribbler") "not a prefix match")
  (check-false (mode-for-path (build-path dir "n.txt") "#lang at-exp racket/base")))

(test-case "opening a file picks the Language from its first line"
  (define named (open-file! (write-file! "notes.txt" "#lang scribble/manual\n@title{Hi}\n")))
  (check-true (is? named 'scribble-mode))
  (define ext (open-file! (write-file! "doc.scrbl" "@title{Hi}\n")))
  (check-true (is? ext 'scribble-mode))
  (define racket (open-file! (write-file! "prog.rkt" "#lang racket/base\n(+ 1 2)\n")))
  (check-true (is? racket 'racket-mode))
  (define plain (open-file! (write-file! "plain.txt" "hello\n")))
  (check-true (or (is? plain 'text-mode) (text-engine-buffer? plain)) "Plain Text, either editor")
  (define p (send named get-path))          ; reloading keeps the Language
  (display-to-file "#lang scribble/base\n@section{Two}\n" p #:exists 'truncate)
  (reload-buffer! named)
  (check-true (is? named 'scribble-mode))
  (for ([b (list named ext racket plain)]) (kill-buffer! b)))

(test-case "Scribble is listed for Set Language, and the status bar names it"
  (check-not-false (memq 'scribble-mode (map mode-name (all-modes 'major))))
  (check-equal? (mode-display-name 'scribble-mode) "Scribble")
  (check-regexp-match #rx"@" (mode-doc (find-mode 'scribble-mode)))
  (define b (fresh! "@title{x}\n"))
  (check-not-false (member (mode-display-name (send b get-mode)) (status-texts)) "Scribble, on either editor"))

;; ---- coloring -----------------------------------------------------------------------------

(define (keys-at spans text needle)       ; the key of the span covering the first `needle`
  (define at (car (regexp-match-positions (regexp-quote needle) text)))
  (for/first ([s (in-list spans)] #:when (and (<= (car s) (car at)) (< (car at) (cadr s)))) (caddr s)))

(test-case "@ forms are colored, prose is not"
  (define text "#lang scribble/manual\n@; a note\n@title{Hello @emph{big} world}\nSome prose, (parens).\n@(define x \"str\")\n@itemlist[@item{one} #:style 'ordered]\n")
  (define spans (scribble-spans text))
  (check-equal? (keys-at spans text "#lang") 'keyword)
  (check-equal? (keys-at spans text "@; a") 'comment)
  (check-equal? (keys-at spans text "@title") 'keyword "the @")
  (check-equal? (keys-at spans text "title{") 'keyword "the command name")
  (check-false (keys-at spans text "Hello") "prose inside braces")
  (check-equal? (keys-at spans text "emph") 'keyword "a nested command")
  (check-false (keys-at spans text "Some prose") "prose between forms")
  (check-equal? (keys-at spans text "define") 'keyword)
  (check-equal? (keys-at spans text "\"str\"") 'string)
  (check-equal? (keys-at spans text "#:style") 'constant)
  (check-false (keys-at spans text "one")))

(test-case "a block comment colors all of its text as a comment; no #lang line also works"
  (define text "before @;{ hidden\nstill hidden } after\n")
  (define spans (scribble-spans text))
  (check-equal? (keys-at spans text "hidden") 'comment)
  (check-equal? (keys-at spans text "still") 'comment)
  (check-false (keys-at spans text "after"))
  (check-false (keys-at spans text "before")))

(test-case "spans stay inside the text and the lexer never raises on odd input"
  (for ([text '("" "@" "@{" "}}}" "@|{" "#lang" "@;" "@foo[\"unterminated" "\u3b1 @\u3b2{\u3b3}")])
    (for ([s (in-list (scribble-spans text))])
      (check-true (<= 0 (car s) (cadr s) (string-length text)) (format "~s ~s" text s)))))

(define (colored! b)
  (let loop ([n 0]) (unless (or (code-colors-idle? b) (> n 2000)) (pump-for! 0.005) (loop (add1 n)))))
(define (key-at b pos)                          ; the engine's color key of the character at pos, or #f
  (for/first ([s (in-list (code-color-spans b))] #:when (and (<= (car s) pos) (< pos (cadr s)))) (caddr s)))

(test-case "the Language's colorer colors the engine tab, and is not an edit"
  (define b (new-buffer! "t.scrbl" #:mode 'scribble-mode #:text "@title{Hello}\nplain words\n"))
  (colored! b)
  (check-not-equal? (key-at b 1) (key-at b 15) "@title differs from prose")
  (check-false (send b is-modified?))
  (kill-buffer! b))

;; ---- Toggle Comment and Enter --------------------------------------------------------------

(test-case "Toggle Comment writes and removes @; comments"
  (define b (fresh! "@title{A}\n\n  Some text\n" #:sel '(0 . 22)))
  (run-command 'toggle-comment)
  (check-equal? (text-of b) "@; @title{A}\n\n@;   Some text\n")
  (set-buffer-selection! 0 (buffer-length b) b)
  (run-command 'toggle-comment)
  (check-equal? (text-of b) "@title{A}\n\n  Some text\n"))

(define (indent text [pos (string-length text)]) (scribble-newline-indent text pos "  "))

(test-case "Enter indents inside an open @ form, from the line the form began on"
  (check-equal? (indent "@section{Intro") "  ")
  (check-equal? (indent "@itemlist[") "  ")
  (check-equal? (indent "@itemlist[\n  @item{one") "    ")
  (check-equal? (indent "@itemlist[\n  @item{one}\n  @item{two}") "  " "inside the list, after a closed item")
  (check-equal? (indent "@itemlist[\n  @item{one}\n  @item{two}\n]") "" "after the list closes")
  (check-equal? (indent "@(define (f x)") "  " "a Racket form")
  (check-equal? (indent "  @title[#:tag \"x\"]{Hi") "    " "a form with arguments, then a body")
  (check-equal? (indent "@para{one\n  two") "  " "the body's own lines keep its indent"))

(test-case "Enter keeps the line's indentation outside a form, and outdents before a closer"
  (check-equal? (indent "") "")
  (check-equal? (indent "Some prose") "")
  (check-equal? (indent "  indented prose") "  ")
  (check-equal? (indent "@title{Done}") "")
  (check-equal? (indent "@section{Intro}" 14) "" "the next character closes the form")
  (check-equal? (indent "\n\n  x\n" 1) "" "on a blank line"))

(test-case "prose that only looks like a form does not indent"
  (check-equal? (indent "a (parenthesis and a [bracket") "")
  (check-equal? (indent "email@@example.com {and text}") "" "an escaped @ and balanced braces")
  (check-equal? (indent "@; @section{commented out") "")
  (check-equal? (indent "@code|{ raw { text }|") "" "verbatim text is skipped")
  (check-equal? (indent "@f[\"a { string\"") "  " "a brace inside a string does not count"))

(test-case "Enter in a Scribble document is bound to the indenting command and inserts the indent"
  (define b (fresh! "@section{Intro" #:sel '(14 . 14)))
  (define-values (kind name) (lookup-key (send b get-keymaps) (parse-key-sequence "Enter")))
  (check-equal? (list kind name) '(command scribble-newline))
  (run-command 'scribble-newline)
  (check-equal? (text-of b) "@section{Intro\n  ")
  (check-equal? (buffer-selection-start b) (buffer-length b))
  (run-command 'undo)
  (check-equal? (text-of b) "@section{Intro" "one undo step")
  (define md (new-buffer! "n.md" #:mode 'markdown-mode))
  (define-values (k2 n2) (lookup-key (send md get-keymaps) (parse-key-sequence "Enter")))
  (check-not-equal? n2 'scribble-newline "only in Scribble"))

(delete-directory/files dir)

;; A Scribble document is a program of its own kind: Run Selection and Run Document must never
;; evaluate its prose as Racket in the app's process (docs/PUBLISHING-DESIGN.md, principle 4). The
;; body guard is a second line of defence: a key now honors #:when too (#398), but run-command by name does not.
(test-case "Run Selection and Run Document do not evaluate a Scribble document"
  (define b (fresh! "(set! ran-scribble-marker #t)" #:sel '(0 . 28)))
  (define marker-ran? #f)
  (define ns (current-namespace))
  (namespace-set-variable-value! 'ran-scribble-marker #f #t ns)
  (run-command 'run-selection)
  (run-command 'run-document)
  (check-false (namespace-variable-value 'ran-scribble-marker #t (lambda () #f) ns)
               "nothing was evaluated")
  (check-false (command-enabled? (find-command 'run-selection)) "Run Selection is disabled in Scribble")
  (check-false (command-enabled? (find-command 'run-document)) "Run Document is disabled in Scribble"))
