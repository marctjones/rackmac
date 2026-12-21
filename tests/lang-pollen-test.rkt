#lang racket/base
;; Pollen as an optional Language (#428, rackmac/pollen-detect.rkt, rackmac/lang-pollen.rkt).
;; Pollen is not installed on the machines these run on and must stay uninstalled, so detection is
;; faked with the `pollen-candidates` parameter (the way tests/pandoc-test.rkt fakes pandoc). Absent:
;; no Pollen Language exists and Get Pollen explains the install. Present: .pmd .pm .p .pp .ptree
;; and a `#lang pollen` first line open as Pollen, the ◊ command and its name are colored, ◊;
;; toggles, and Run Selection/Run Document never evaluate the text.
(require "headless-host.rkt")   ; first: Rally's host is the headless one; racket/gui is never loaded
(require "isolated-home.rkt")   ; second: before any ../rackmac module reads a setting
(require (only-in "rally-window.rkt" pump! pump-for!))   ; Rally's loop
(require rackunit racket/class racket/file racket/list racket/string
         "../rackmac/editor.rkt" "../rackmac/command.rkt" "../rackmac/ext/base/commands.rkt"
         "../rackmac/mode.rkt" "../rackmac/modes.rkt" "../rackmac/hook.rkt"
         "../rackmac/status.rkt" "../rackmac/ext/base/status-defaults.rkt"
         "../rackmac/ext/publishing/pollen-detect.rkt" "../rackmac/ext/publishing/scribble-build.rkt"
         "../rackmac/ext/publishing/lang-pollen.rkt" "../rackmac/ext/publishing/lang-scribble.rkt"
         (only-in "../rackmac/buffer-api.rkt" text-engine-buffer? buffer-length buffer-substring
                  set-buffer-selection!)
         (only-in "../rackmac/settings.rkt" setting-ref)
         (only-in "../rackmac/ext/markdown/lang-markdown-engine.rkt")
         (only-in "../rackmac/ext/code-languages/lang-code-engine.rkt" code-colors-idle? code-color-spans))   ; the Markdown engine Language

(define dir (make-temporary-file "rackmac-pollen~a" 'directory))
(define (write-file! name text) (define p (build-path dir name)) (display-to-file text p) p)

;; Runs `body` with detection faked to present or absent, the Language registered to match, and
;; the real state restored afterwards.
(define (call-with-pollen present? thunk)
  (dynamic-wind
   (lambda ()
     (pollen-candidates (if present? (list (lambda () (build-path dir "pollen-collection"))) '()))
     (reset-pollen!) (refresh-pollen-languages!))
   thunk
   (lambda ()
     (pollen-candidates (list (lambda () #f)))
     (reset-pollen!) (refresh-pollen-languages!))))
(define-syntax-rule (with-pollen present? body ...) (call-with-pollen present? (lambda () body ...)))

(define (fresh! text #:sel [sel #f])     ; through the seam
  (define b (new-buffer! "t.pmd" #:mode 'pollen-mode #:text text))
  (set-current-buffer! b)
  (if sel (set-buffer-selection! (car sel) (cdr sel) b) (set-buffer-selection! 0 0 b))
  b)
(define (text-of b) (buffer-substring 0 (buffer-length b) b))
(define (pollen? b) (and (memq 'pollen-mode (map mode-name (mode-chain (send b get-mode)))) #t))

(define (listed-languages) (map mode-name (all-modes 'major)))

;; ---- detection --------------------------------------------------------------------------------

(test-case "the in-process lookup finds a real collection and not a made-up one, without loading it"
  (check-not-false (collection-path-in-process "racket"))
  (check-false (collection-path-in-process "no-such-collection-for-rackmac-tests"))
  (define racket (find-scribble-racket))
  (when racket                                   ; the lookup made by another racket, as the .app does
    (check-not-false (collection-path-via-racket racket "racket"))
    (check-false (collection-path-via-racket racket "no-such-collection-for-rackmac-tests")))
  (check-false (collection-path-via-racket (build-path dir "no-such-racket") "racket")
               "an unusable racket is a status, not an error"))

(test-case "the answer is cached until reset, and a candidate that raises means missing"
  (define calls 0)
  (parameterize ([pollen-candidates (list (lambda () (set! calls (add1 calls)) (build-path dir "x")))])
    (reset-pollen!)
    (check-true (pollen-available?)) (check-true (pollen-available?))
    (check-equal? calls 1)
    (reset-pollen!) (pollen-available?)
    (check-equal? calls 2))
  (parameterize ([pollen-candidates (list (lambda () (error "boom")) (lambda () #f))])
    (reset-pollen!)
    (check-equal? (pollen-status) '(missing)))
  (reset-pollen!))

(test-case "the default detection agrees with the machine, and never starts Pollen"
  (reset-pollen!)
  (check-not-false (memq (car (pollen-status)) '(ok missing)))
  (reset-pollen!))

;; ---- Pollen absent ----------------------------------------------------------------------------

(test-case "absent: no Pollen Language is offered and a .pmd file is plain text"
  (with-pollen #f
    (check-false (pollen-languages-registered?))
    (check-false (find-mode 'pollen-mode))
    (check-false (member "Pollen" (map mode-display-name (listed-languages))))
    (for ([f '("a.pmd" "a.pm" "a.p" "a.pp" "a.ptree")])
      (check-false (mode-for-path (build-path dir f)) f))
    (check-false (mode-for-path (build-path dir "n.txt") "#lang pollen"))
    (define b (open-file! (write-file! "notes.pmd" "# Title\n\n◊em{hello}\n")))
    ;; plain text, in the engine (the engines' Languages are loaded above, as app.rkt does)
    (check-eq? (send b get-mode) 'text-mode)
    (kill-buffer! b)))

(test-case "absent: Get Pollen opens a plain note with the exact install command, and installs nothing"
  (with-pollen #f
    (define c (find-command 'get-pollen))
    (check-true (command-enabled? c))
    (check-equal? (command-menu c) "Help")
    (run-command 'get-pollen)
    (define b (current-buffer))
    (check-equal? (send b get-name) "Get Pollen")
    (check-true (text-engine-buffer? b) "the note is an engine tab (G2)")
    (define text (buffer-substring 0 (buffer-length b) b))
    (check-true (string-contains? text "raco pkg install pollen"))
    (check-true (string-contains? text "optional"))
    (check-true (string-contains? text "◊"))
    (check-true (string-contains? text "Terminal") "the person runs it themselves")
    (check-false (send b is-modified?))
    (check-not-false (regexp-match? #rx"raco pkg install pollen" pollen-note-text))
    (check-equal? pollen-install-command "raco pkg install pollen")
    (check-false (pollen-available?) "asking did not install anything")
    (run-command 'get-pollen)                          ; again: reuses the tab
    (check-equal? (length (filter (lambda (x) (equal? (send x get-name) "Get Pollen")) (all-buffers))) 1)
    (for ([x (all-buffers)] #:when (equal? (send x get-name) "Get Pollen")) (kill-buffer! x))))

(test-case "installing Pollen later is noticed by Get Pollen: the Language appears, no restart"
  (call-with-pollen
   #f
   (lambda ()
     (check-false (find-mode 'pollen-mode))
     (parameterize ([pollen-candidates (list (lambda () (build-path dir "pollen-collection")))])
       (run-command 'get-pollen)
       (check-not-false (find-mode 'pollen-mode))
       (check-eq? (mode-for-path (build-path dir "a.pmd")) 'pollen-mode)
       (check-false (equal? (send (current-buffer) get-name) "Get Pollen") "says so instead of the install note")))))

;; ---- Pollen present ---------------------------------------------------------------------------

(test-case "present: the five file types and a #lang pollen line are the Pollen Language"
  (with-pollen #t
    (check-true (pollen-languages-registered?))
    (check-not-false (memq 'pollen-mode (listed-languages)))
    (check-equal? (mode-display-name 'pollen-mode) "Pollen")
    (check-regexp-match #rx"◊" (mode-doc (find-mode 'pollen-mode)))
    (for ([f '("a.pmd" "a.pm" "a.p" "a.pp" "a.ptree" "index.html.pm")])
      (check-eq? (mode-for-path (build-path dir f)) 'pollen-mode f))
    (for ([line '("#lang pollen" "#lang pollen/markup" "#lang pollen/markdown" "#lang   pollen/mode")])
      (check-eq? (mode-for-path (build-path dir "n.txt") line) 'pollen-mode line))
    (check-eq? (mode-for-path (build-path dir "n.rkt") "#lang pollen") 'pollen-mode "the #lang line outranks the extension")
    (check-false (mode-for-path (build-path dir "n.txt") "#lang pollenish"))
    (check-false (mode-for-path (build-path dir "n.txt") "#lang racket/base"))
    (check-eq? (mode-for-path (build-path dir "a.md")) 'markdown-mode "Markdown notes are untouched")
    (check-eq? (mode-for-path (build-path dir "a.rkt")) 'racket-mode)
    (check-eq? (mode-for-path (build-path dir "a.scrbl")) 'scribble-mode)
    (check-false (mode-for-path (build-path dir "a.pmdx")) "globs are anchored")))

(test-case "present: opening picks the Language, and a note-taker's .md is still Markdown"
  (with-pollen #t
    (define pmd (open-file! (write-file! "page.pmd" "◊h1{Title}\n")))
    (check-true (pollen? pmd) "Pollen, or its engine child (E1)")
    (define txt (open-file! (write-file! "src.txt" "#lang pollen\n◊(define x 1)\n")))
    (check-true (pollen? txt))
    (define md (open-file! (write-file! "note.md" "# note\n")))
    (check-eq? (send md get-mode) 'markdown-mode)
    (for ([b (list pmd txt md)]) (kill-buffer! b))))

(test-case "present: taking Pollen away again removes the Language"
  (call-with-pollen
   #t
   (lambda ()
     (check-not-false (find-mode 'pollen-mode))
     (parameterize ([pollen-candidates '()])
       (reset-pollen!) (refresh-pollen-languages!)
       (check-false (find-mode 'pollen-mode))
       (check-false (mode-for-path (build-path dir "a.pmd")))))))

;; ---- coloring ---------------------------------------------------------------------------------

(define (keys-at spans text needle)       ; the key of the span covering the first `needle`; a later span wins, as it is painted last
  (define at (car (regexp-match-positions (regexp-quote needle) text)))
  (for/last ([s (in-list spans)] #:when (and (<= (car s) (car at)) (< (car at) (cadr s)))) (caddr s)))

(test-case "◊ and the command name after it are colored, the rest is not"
  (define text "#lang pollen\n◊; a note\n◊h1{Hello ◊em{big} world}\nProse (parens) $5.\n◊(define x \"str\")\n◊link[\"http://x\"]{here}\n◊|odd name|{x}\n")
  (define spans (pollen-spans text))
  (check-equal? (keys-at spans text "#lang") 'keyword)
  (check-equal? (keys-at spans text "◊; a") 'comment)
  (check-equal? (keys-at spans text "note") 'comment)
  (check-equal? (keys-at spans text "◊h1") 'keyword "the ◊")
  (check-equal? (keys-at spans text "h1{") 'keyword "the command name")
  (check-false (keys-at spans text "{Hello") "the brace is not part of the name")
  (check-false (keys-at spans text "Hello ") "text inside the braces is prose")
  (check-equal? (keys-at spans text "◊em") 'keyword "a nested command")
  (check-equal? (keys-at spans text "em{") 'keyword)
  (check-false (keys-at spans text "big"))
  (check-false (keys-at spans text "Prose"))
  (check-false (keys-at spans text "define x") "◊( colors the ◊ only; the Racket text is left alone")
  (check-equal? (keys-at spans text "◊(") 'keyword)
  (check-equal? (keys-at spans text "link[") 'keyword)
  (check-false (keys-at spans text "\"http"))
  (check-equal? (keys-at spans text "odd name") 'keyword "a |delimited| name"))

(test-case "◊;{ ... } is a block comment that nests, ◊; runs to the end of the line"
  (define text "a ◊;{ one ◊;{ two } still } after\n◊; line ◊em{x}\nend")
  (define spans (pollen-spans text))
  (check-equal? (keys-at spans text "one") 'comment)
  (check-equal? (keys-at spans text "two") 'comment)
  (check-equal? (keys-at spans text "still") 'comment)
  (check-false (keys-at spans text "after"))
  (check-equal? (keys-at spans text "em{") 'comment "the rest of a ◊; line is comment")
  (check-false (keys-at spans text "end")))

(test-case ".pmd files also color Markdown headings; other files do not"
  (define text "# Title ◊em{x}\ntext\n## Sub\n#lang not a heading? no\n")
  (define md (pollen-spans text #:markdown? #t))
  (check-equal? (keys-at md text "Title") 'heading)
  (check-equal? (keys-at md text "Sub") 'heading)
  (check-false (keys-at md text "text\n"))
  (check-equal? (keys-at md text "em{") 'keyword "a command inside a heading keeps its own color")
  (check-false (keys-at (pollen-spans text) text "Title") "not markdown: no heading color"))

(test-case "spans stay inside the text and the scan never raises on odd input"
  (for ([text '("" "◊" "◊{" "}}}" "◊|" "◊|x" "#lang" "◊;" "◊;{" "◊foo[\"unterminated" "\u3b1 ◊\u3b2{\u3b3}" "◊◊◊")])
    (for ([md '(#f #t)])
      (for ([s (in-list (pollen-spans text #:markdown? md))])
        (check-true (<= 0 (car s) (cadr s) (string-length text)) (format "~s ~s" text s))))))

(define (colored! b)
  (let loop ([n 0]) (unless (or (code-colors-idle? b) (> n 2000)) (pump-for! 0.005) (loop (add1 n)))))
(define (key-at b pos)                          ; the engine's color key of the character at pos, or #f
  (for/first ([s (in-list (code-color-spans b))] #:when (and (<= (car s) pos) (< pos (cadr s)))) (caddr s)))

(test-case "the Language's colorer colors the engine tab, and is not an edit"
  (with-pollen #t
    (define b (new-buffer! "t.pm" #:mode 'pollen-mode #:text "◊h1{Hello}\nplain words\n"))
    (colored! b)
    (check-not-equal? (key-at b 1) (key-at b 14) "the command name differs from prose")
    (check-false (send b is-modified?))
    (kill-buffer! b)))

;; ---- Toggle Comment, Run ---------------------------------------------------------------------------

(test-case "Toggle Comment writes and removes ◊; comments"
  (with-pollen #t
    (define b (fresh! "◊h1{A}\n\n  Some text\n" #:sel '(0 . 18)))
    (run-command 'toggle-comment)
    (check-equal? (text-of b) "◊; ◊h1{A}\n\n◊;   Some text\n")
    (set-buffer-selection! 0 (buffer-length b) b)
    (run-command 'toggle-comment)
    (check-equal? (text-of b) "◊h1{A}\n\n  Some text\n")
    (kill-buffer! b)))

;; A Pollen document is a program of its own kind: Run Selection and Run Document must never
;; evaluate its text as Racket in the app's process (docs/PUBLISHING-DESIGN.md principle 4). The
;; body guard is a second line of defence: a key now honors #:when too (#398), but run-command by name does not.
(test-case "Run Selection and Run Document do not evaluate a Pollen document"
  (with-pollen #t
    (define b (fresh! "(set! ran-pollen-marker #t)" #:sel '(0 . 27)))
    (define ns (current-namespace))
    (namespace-set-variable-value! 'ran-pollen-marker #f #t ns)
    (check-false (mode-local 'pollen-mode 'runs-in-app #t))
    (run-command 'run-selection)
    (run-command 'run-document)
    (check-false (namespace-variable-value 'ran-pollen-marker #t (lambda () #f) ns) "nothing was evaluated")
    (check-false (command-enabled? (find-command 'run-selection)))
    (check-false (command-enabled? (find-command 'run-document)))
    (kill-buffer! b)))

(test-case "the status bar names the Language"
  (with-pollen #t
    (define b (fresh! "◊h1{x}\n"))
    (check-not-false (member (mode-display-name (send b get-mode)) (for*/list ([seg (in-list (status-segments))]
                                                  [t (in-value ((status-segment-thunk seg)))]
                                                  #:when (string? t))
                                        t)))
    (kill-buffer! b)))

(delete-directory/files dir)
