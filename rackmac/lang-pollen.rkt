#lang racket/base
;; Pollen as an optional Language (#428, epic E22 Publishing, docs/PUBLISHING-DESIGN.md M3).
;; Pollen is a separate Racket package (rackmac/pollen-detect.rkt says how it is detected). It is
;; never bundled and never installed for the person:
;;   - Pollen ABSENT: no Pollen Language exists, so nothing in Set Language or the status bar
;;     mentions it and a .pmd file opens as plain text like any unknown file. The one thing
;;     offered is Get Pollen (Help menu, Command Palette): a short note saying what Pollen is,
;;     that it is optional, and the command the person runs themselves. Nothing breaks.
;;   - Pollen PRESENT: one Language, "Pollen", takes .pmd .pm .p .pp and .ptree files, and any file
;;     whose first line is `#lang pollen...`. Coloring picks out the ◊ command character and the
;;     command name after it, and ◊; comments toggle with Toggle Comment. Starting the server is
;;     rackmac/pollen-server.rkt.
;;
;; One Language for all five file types, and .pmd is NOT the Markdown Language plus coloring. A
;; .pmd file is Markdown with ◊ commands, and Rackmac's Markdown features cannot carry that:
;;   1. Every Markdown feature (the Formatted view, the toolbar, spelling, lists, tables) is switched
;;      on by the mode being exactly `markdown-mode`, so a child Language would silently lose all of
;;      them, and a highlighter belongs to the most specific mode only, so it could not add ◊
;;      coloring on top of Markdown's either.
;;   2. The Formatted view hides markup characters and treats the text as finished prose. A .pmd
;;      file is not a finished note but source that Pollen turns into pages: it contains commands
;;      and small programs, and showing it as if it were the result would be misleading.
;;   3. Word and PDF export would send unexpanded ◊ commands out as if they were the writing.
;; A note-taker who opens a .pmd file therefore gets a source view with the commands colored and
;; the Markdown headings picked out (the one Markdown cue kept, below), not a Markdown note. The
;; Language is prose-wrapped like Scribble's, since these files are mostly sentences.
;;
;; Documents in Pollen are programs (docs/PUBLISHING-DESIGN.md principle 4): `runs-in-app` is #f, so
;; Run Selection and Run Document never evaluate Pollen text as Racket in Rackmac's own process.
;;
;; No Pollen-specific lexer is used. Pollen's own `#lang` reuses Racket's at-exp language info and
;; the package ships no color lexer of its own that this module could rely on (checked against the
;; Pollen source on GitHub, not against an install), and depending on one would make Rackmac need
;; Pollen to color it. The coloring here is a plain scan of the text, in the style of
;; rackmac/lang-scribble.rkt, and is a pure function so it is tested without a window.
(require racket/class
         "mode.rkt" "command.rkt" "editor.rkt" "highlight.rkt" "owner.rkt"
         "pollen-detect.rkt"
         (only-in "buffer-api.rkt" set-buffer-text!)
         (only-in "text-engine/code-colorers.rkt" register-code-colorer! whole-text-colorer)
         ;; loaded first, so Pollen's engine Language is made as Pollen's is registered, under Pollen's
         ;; bookkeeping (below), and goes when it goes
         (only-in "lang-code-engine.rkt"))
(provide pollen-spans highlight-pollen! pollen-lang-line-rx pollen-file-globs
         refresh-pollen-languages! pollen-languages-registered? pollen-note-text)

(define lozenge (integer->char #x25CA))      ; the command character ◊ (U+25CA)
(define pollen-lang-line-rx #px"^#lang\\s+pollen(?:/|\\s|$)")
(define pollen-file-globs '("*.pmd" "*.pm" "*.p" "*.pp" "*.ptree"))

;; ---- coloring ------------------------------------------------------------------------------

;; Characters that end a command name: `◊h1{Title}`, `◊em[#:x "y"]{...}`, `◊(+ 1 2)`, `◊;`.
(define (name-stop? c)
  (or (char-whitespace? c) (memv c (list #\{ #\} #\[ #\] #\( #\) #\" #\| #\; lozenge)) #f))

;; The index just past the `}` that closes the `{` at `open` (braces nest); the text's end when
;; it never closes.
(define (block-end text open)
  (define n (string-length text))
  (let loop ([i (add1 open)] [depth 1])
    (cond [(>= i n) n]
          [(char=? (string-ref text i) #\{) (loop (add1 i) (add1 depth))]
          [(char=? (string-ref text i) #\}) (if (= depth 1) (add1 i) (loop (add1 i) (sub1 depth)))]
          [else (loop (add1 i) depth)])))

(define (line-end text i)
  (let loop ([j i]) (if (or (>= j (string-length text)) (char=? (string-ref text j) #\newline)) j (loop (add1 j)))))

;; A list of (start end key) spans, 0-based, half-open, for the parts of `text` that are not
;; plain text. Keys are the theme keys highlight.rkt understands. With `markdown?` (a .pmd file),
;; lines that start with 1 to 6 `#` and a space are headings as well; they come first so that a
;; command inside a heading keeps its own color.
(define (pollen-spans text #:markdown? [markdown? #f])
  (define n (string-length text))
  (define lang-len (let ([m (regexp-match #px"^#lang[^\n]*" text)]) (if m (string-length (car m)) 0)))
  (define heads
    (if markdown?
        (for/list ([p (in-list (regexp-match-positions* #px"(?m:^#{1,6}[ \t][^\n]*)" text))])
          (list (car p) (cdr p) 'heading))
        '()))
  (define spans
    (let loop ([i lang-len] [acc (if (> lang-len 0) (list (list 0 lang-len 'keyword)) '())])
      (cond
        [(>= i n) (reverse acc)]
        [(not (char=? (string-ref text i) lozenge)) (loop (add1 i) acc)]
        [else
         (define next (add1 i))
         (define c (and (< next n) (string-ref text next)))
         (cond
           [(eqv? c #\;)                                   ; ◊; comment, or ◊;{ ... } block
            (define end (if (and (< (add1 next) n) (char=? (string-ref text (add1 next)) #\{))
                            (block-end text (add1 next))
                            (line-end text next)))
            (loop end (cons (list i end 'comment) acc))]
           [(eqv? c #\|)                                   ; ◊|name|{...}
            (define close (let find ([j (add1 next)])
                            (cond [(or (>= j n) (char=? (string-ref text j) #\newline)) #f]
                                  [(char=? (string-ref text j) #\|) j]
                                  [else (find (add1 j))])))
            (define end (if close (add1 close) next))
            (loop end (cons (list i end 'keyword) acc))]
           [else
            (define end (let find ([j next]) (if (and (< j n) (not (name-stop? (string-ref text j)))) (find (add1 j)) j)))
            (loop end (cons (list i end 'keyword) acc))])])))
  (append heads spans))

(define (pmd-path? p)
  (and p (regexp-match? #rx"[.]pmd$" (path->string p))))

;; In the engine (E1, lang-code-engine.rkt): the same spans, found on the coloring worker over the whole
;; text, only what changed restyled. Registered with the Language below, so it goes when the Language
;; goes, as its engine Language does.
(define (pollen-colorer path) (whole-text-colorer (lambda (s) (pollen-spans s #:markdown? (pmd-path? path)))))

(define (highlight-pollen! t)
  (apply-highlight-spans!
   t (pollen-spans (send t document-text #:keep-positions? #t) #:markdown? (pmd-path? (send t get-path)))))

;; ---- the Language, only when Pollen is installed ---------------------------------------------

;; The Language's own bookkeeping object: registering under it records an undo for the mode, so
;; the Language can be taken away again (Pollen removed and Get Pollen run again, or a test).
(define pollen-ext (make-extension 'pollen-languages))
(define registered? #f)
(define (pollen-languages-registered?) registered?)

;; Registers the Language when Pollen is detected and it is not registered yet; removes it when
;; Pollen has gone. Called once at load and again by Get Pollen; never installs anything.
(define (refresh-pollen-languages!)
  (define want? (pollen-available?))
  (cond
    [(and want? (not registered?))
     (parameterize ([current-extension pollen-ext])
       (register-mode! 'pollen-mode
                       #:label "Pollen (old editor)"   ; the engine's is "Pollen" (lang-code-engine.rkt)
                       ;; A child of prog-mode so Toggle Comment and the indent commands apply
                       ;; (they are gated on it), but wrapped like prose.
                       #:parent 'prog-mode
                       #:files pollen-file-globs
                       #:first-line pollen-lang-line-rx
                       #:locals '((wrap-lines . #t) (indent-string . "  ") (comment-start . "◊;") (runs-in-app . #f))
                       #:highlighter highlight-pollen!
                       #:doc "Pollen source: the ◊ command character and command names are colored, and ◊; comments.")
       (register-code-colorer! 'pollen-mode pollen-colorer))
     (set! registered? #t)]
    [(and (not want?) registered?)
     (unload-extension! pollen-ext)
     (set! registered? #f)]))

(refresh-pollen-languages!)

;; ---- Get Pollen ---------------------------------------------------------------------------------

(define pollen-note-text
  (string-append
   "Pollen\n\n"
   "Pollen is a free publishing system for Racket, made by Matthew Butterick. Your writing sits in "
   "plain text files, marked here and there with commands that start with the ◊ character, and "
   "Pollen turns them into web pages, books and PDFs. Rackmac can color those files "
   "(.pmd, .pm, .p, .pp and .ptree) and start Pollen's preview server, but only when Pollen is "
   "installed.\n\n"
   "Pollen is optional. Rackmac works fully without it, and Rackmac never installs it for you.\n\n"
   "To install it, you run one command yourself:\n\n"
   "  1. Make sure Racket is installed on your Mac (racket-lang.org, or with Homebrew: "
   "brew install --cask racket).\n"
   "  2. Open Terminal and run:\n\n"
   "       " pollen-install-command "\n\n"
   "  3. Come back to Rackmac and choose Help > Get Pollen again. Rackmac will notice Pollen, and "
   "Pollen files will open with their own Language.\n\n"
   "A Pollen project is a program. Starting its server runs the project's code, so Rackmac asks "
   "first, once for each project until you quit, even inside your Library folders. Nothing starts "
   "when you open or save a file.\n"))

(define (show-note! name text)
  (define b (or (for/first ([x (all-buffers)] #:when (equal? (send x get-name) name)) x)
                (new-buffer! name)))
  (set-buffer-text! text b)                 ; a read-only page, unmodified, the caret at the start
  (send b set-shown! #t)
  (set-current-buffer! b))

(define-command (get-pollen)
  #:aliases ("install pollen" "pollen" "pollen help" "about pollen" "publishing with pollen")
  #:help "Read what Pollen is, that it is optional, and how to install it yourself."
  #:title "Get Pollen" #:menu "Help" #:menu-order 16
  #:doc "Opens a short note about Pollen, an optional publishing package. Nothing is installed for you; the note gives the one command to run in Terminal. If Pollen has been installed since Rackmac started, this notices it and turns on its Language and server commands."
  (reset-pollen!)                           ; the person may have installed it since the last check
  (refresh-pollen-languages!)
  (if (pollen-available?)
      (message "Pollen is installed: .pmd, .pm, .p, .pp and .ptree files open as Pollen, and Start Pollen Server is available.")
      (show-note! "Get Pollen" pollen-note-text)))
