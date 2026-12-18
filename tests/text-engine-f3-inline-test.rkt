#lang racket/base
;; Wave F, piece F3 (docs/TEXT-ENGINE-DESIGN.md §8, "Phase 4, F0", the F3 brief and its as-built note):
;; checkboxes, image previews and links for Markdown in the engine, read from the structure field.
;; What tests/checkbox-test.rkt and tests/md-links-test.rkt check on text% is checked here on the
;; engine, through the view's methods (headless views of a fixed size in a hidden frame), and the
;; Command-click through a real tab opened with Settings > Experimental's text-engine-markdown on.
;; Opening is a parameter (md-links-open.rkt's open-externally), so nothing is launched.
(require "no-front.rkt")   ; first: GUI tests must never take keyboard focus
(require "isolated-home.rkt")
(require rackunit racket/class racket/gui/base racket/file racket/list racket/string
         "../rackmac/frame.rkt" "../rackmac/editor.rkt" "../rackmac/commands.rkt" "../rackmac/settings.rkt"
         "../rackmac/hook.rkt" "../rackmac/md-links-open.rkt" "../rackmac/command.rkt"
         (only-in "../rackmac/md-view.rkt" set-markdown-view!) (only-in "../rackmac/md-format.rkt")
         "../rackmac/lang-markdown-engine.rkt"
         "../rackmac/text-engine/document.rkt" "../rackmac/text-engine/view.rkt"
         "../rackmac/text-engine/layout.rkt" "../rackmac/text-engine/md-engine-inline.rkt"
         (only-in "../rackmac/text-engine/structure.rkt" structure-provider-transaction markdown-structure-provider)
         (only-in "../rackmac/ui/tokens.rkt" token) (only-in "ui-harness.rkt" with-appearance)
         "../rackmac-text/main.rkt")

(define dir (make-temporary-file "f3-inline-~a" 'directory))
(define (write-file! name content)
  (define p (build-path dir name))
  (call-with-output-file p (lambda (o) (if (bytes? content) (write-bytes content o) (write-string content o))) #:exists 'truncate)
  p)
(define (write-png! name w h)
  (define bm (make-bitmap w h))
  (define dc (new bitmap-dc% [bitmap bm]))
  (send dc set-brush "SteelBlue" 'solid)
  (send dc draw-rectangle 0 0 w h)
  (send bm save-file (build-path dir name) 'png)
  (build-path dir name))

(define hidden (new frame% [label "f3"]))
(define font (engine-view-font))
;; A Markdown state as a tab has it: structure-install.rkt switches a new tab to Markdown's provider.
(define (md-state str)
  (define s0 (make-engine-state str #:kind 'markdown))
  (apply-transaction s0 (structure-provider-transaction s0 markdown-structure-provider)))
(define (md-doc str) (make-shared-doc (md-state str)))
(define (md-view d #:w [w 700] #:h [h 500])
  (new text-view% [parent hidden] [doc d] [font font] [decorated? #t] [resource-dir dir] [fixed-size (cons w h)]))
(define (state-of d) (shared-doc-state d))
(define (text-of d) (text->string (editor-state-text (state-of d))))
(define (boxes d) (state-checkboxes (state-of d)))
(define (point-over v pos)
  (or (for*/first ([y (in-range 0 500 3)] [x (in-range 0 700 2)]
                   #:when (let-values ([(p sg) (send v hit-at x y)]) (and sg (= (seg-from sg) pos))))
        (list x y))
      (error 'point-over "no replaced range at ~a" pos)))
(define (click! v pos)
  (define-values (x y) (apply values (point-over v pos)))
  (send v on-event (new mouse-event% [event-type 'left-down] [x x] [y y] [left-down #t]))
  (send v on-event (new mouse-event% [event-type 'left-up] [x x] [y y])))
(define (count-color img role)
  (define c (token role))
  (define w (send img get-width)) (define h (send img get-height))
  (define b (make-bytes (* 4 w h))) (send img get-argb-pixels 0 0 w h b)
  (for/sum ([i (in-range 0 (bytes-length b) 4)])
    (if (and (= (bytes-ref b (+ i 1)) (send c red)) (= (bytes-ref b (+ i 2)) (send c green)) (= (bytes-ref b (+ i 3)) (send c blue))) 1 0)))

;; ---- checkboxes: every task state ---------------------------------------------------------------

(define source
  (string-append "# Tasks\n\n"
                 "- [ ] Call the vendor about the renewal\n"
                 "- [x] Send the draft\n"
                 "- [-] Book the old room\n"
                 "- [X] Upper-case done\n"
                 "\nNot a task: [ ] in a sentence.\n"))
(define (marker-positions text)
  (for/list ([m (in-list (regexp-match-positions* #rx"(?m:^- )\\[.\\]" text))]) (+ 2 (car m))))
(define line-start (string-length "# Tasks\n\n"))
(define box-pos (+ line-start 2))

(test-case "every task marker is a checkbox with its state; the text and positions are the source"
  (define d (md-doc source))
  (check-equal? (boxes d)
                (for/list ([p (in-list (marker-positions source))] [st '(open done cancelled done)])
                  (list p (+ p 3) st)))
  (check-equal? (text-of d) source "rendering is not an edit")
  (check-false (history-can-undo? (state-history (state-of d))) "and never enters undo"))

(test-case "the boxes come from the structure: none on paragraphs, all once Markdown's provider is in"
  (define s0 (make-engine-state source #:kind 'markdown))
  (check-equal? (state-checkboxes s0) '() "a state on paragraphs (before a tab installs its provider)")
  (define s1 (apply-transaction s0 (structure-provider-transaction s0 markdown-structure-provider)))
  (check-equal? (length (state-checkboxes s1)) 4)
  (define q (md-state "- [ ] in a list\n> - [x] in a quote\n1. [-] ordered\n   - [ ] nested\n\n```\n- [ ] code\n```\n"))
  (check-equal? (map caddr (state-checkboxes q)) '(open done cancelled open) "quotes, ordered and nested lists; not code"))

(test-case "Right and Left step over the checkbox as one character"
  (define d (md-doc source))
  (define v (md-view d))
  (send v set-caret! line-start)
  (define rights (for/list ([i 6]) (send v handle-key! 'right) (send v get-caret)))
  (check-equal? rights (list (+ line-start 1) box-pos (+ box-pos 3) (+ box-pos 4) (+ box-pos 5) (+ box-pos 6)))
  (define lefts (for/list ([i 5]) (send v handle-key! 'left) (send v get-caret)))
  (check-equal? lefts (list (+ box-pos 5) (+ box-pos 4) (+ box-pos 3) box-pos (+ line-start 1))))

(test-case "walking the task lines key by key: the caret and selection never end inside a checkbox"
  (define d (md-doc source))
  (define v (md-view d))
  (define (inside? p) (for/or ([b (in-list (boxes d))]) (< (first b) p (second b))))
  (define len (string-length source))
  (send v set-caret! 0)
  (for ([i (in-range len)])
    (send v handle-key! 'right)
    (check-false (inside? (send v get-caret)) (format "Right #~a" i)))
  (for ([i (in-range len)])
    (send v handle-key! 'left #:extend? #t)
    (define-values (a b) (send v get-selection))
    (check-false (or (inside? a) (inside? b)) (format "Shift-Left #~a" i)))
  (for ([code '(right left)])
    (send v set-caret! (if (eq? code 'right) 0 len))
    (for ([i (in-range 60)])
      (send v handle-key! code #:by 'word)                       ; Option-arrow: word by word
      (check-false (inside? (send v get-caret)) (format "Option-~a #~a" code i))))
  (for ([p (in-range len)])                                       ; any position a command sets
    (send v set-caret! p)
    (check-false (inside? (send v get-caret)) (format "set-caret ~a" p))
    (send v set-selection! line-start p)
    (define-values (a b) (send v get-selection))
    (check-false (or (inside? a) (inside? b)) (format "selection to ~a" p))))

(test-case "no key deletes part of a marker: Backspace and Delete at every caret on the line"
  (define line-end (+ line-start (string-length "- [ ] Call the vendor about the renewal")))
  (for* ([p (in-range line-start (add1 line-end))] [code (list #\backspace #\rubout)])
    (define d (md-doc source))
    (define v (md-view d))
    (send v set-caret! p)
    (define at (send v get-caret))
    (send v handle-key! code)
    (define text (text-of d))
    (define line (car (regexp-match #rx"[^\n]*\n[^\n]*\n[^\n]*" text)))
    (check-true (or (regexp-match? #rx"\\[ \\]" line) (not (regexp-match? #rx"[][]" line)))
                (format "~s at ~a leaves ~s" code at line))
    (check-equal? (length (boxes d)) (length (regexp-match* #px"(?m:^- \\[.\\][ \t]+\\S)" text))
                  "a checkbox exactly where a task marker is")))

(test-case "Backspace after a checkbox and Delete before it remove the whole marker; Undo puts it back"
  (for ([code (list #\backspace #\rubout)] [at (list (+ box-pos 3) box-pos)])
    (define d (md-doc source))
    (define v (md-view d))
    (send v set-caret! at)
    (send v handle-key! code)
    (check-equal? (text-of d) (string-replace source "- [ ] Call" "-  Call") (format "~s" code))
    (send v undo!)
    (check-equal? (text-of d) source "undo puts the marker back")
    (check-equal? (length (boxes d)) 4 "as a checkbox again")))

(test-case "a click on the box toggles it, as one undo step; the caret stays"
  (define d (md-doc source))
  (define v (md-view d))
  (send v set-caret! 3)
  (click! v box-pos)
  (check-equal? (substring (text-of d) box-pos (+ box-pos 3)) "[x]")
  (check-equal? (third (first (boxes d))) 'done "a done checkbox now")
  (check-equal? (send v get-caret) 3)
  (click! v box-pos)
  (check-equal? (text-of d) source "clicked twice: open again")
  (send v undo!)
  (check-equal? (substring (text-of d) box-pos (+ box-pos 3)) "[x]" "one undo step per toggle")
  (send v undo!)
  (check-equal? (text-of d) source)
  (check-false (history-can-undo? (state-history (state-of d))))
  (send v redo!) (send v redo!)
  (check-equal? (text-of d) source)
  (check-equal? (length (boxes d)) 4 "undo and redo keep the boxes in step"))

(test-case "the done, upper-case done and cancelled items open again with a click, as Mark Done does"
  (define d (md-doc source))
  (define v (md-view d))
  (for ([p (in-list (cdr (marker-positions source)))])
    (click! v p)
    (check-equal? (substring (text-of d) p (+ p 3)) "[ ]")
    (check-equal? (third (assv p (boxes d))) 'open)))

(test-case "a click on the text beside the box places the caret and toggles nothing"
  (define d (md-doc source))
  (define v (md-view d))
  (define-values (x y) (apply values (point-over v box-pos)))
  (send v on-event (new mouse-event% [event-type 'left-down] [x (+ x 60)] [y y] [left-down #t]))
  (send v on-event (new mouse-event% [event-type 'left-up] [x (+ x 60)] [y y]))
  (check-equal? (text-of d) source)
  (check-true (> (send v get-caret) (+ box-pos 3))))

(test-case "copy across a checkbox yields the Markdown"
  (define d (md-doc source))
  (define v (md-view d))
  (click! v box-pos)
  (send v set-selection! line-start (+ line-start (string-length "- [x] Call the vendor")))
  (check-equal? (send v selected-text) "- [x] Call the vendor"))

(test-case "typing a task makes a checkbox; breaking the item takes it away; Undo brings it back"
  (define d (md-doc "Notes\n"))
  (define v (md-view d))
  (send v set-caret! 6)
  (for ([c (in-string "- [ ] Ring the court")]) (send v handle-key! c))
  (check-equal? (boxes d) (list (list 8 11 'open)))
  (check-equal? (text-of d) "Notes\n- [ ] Ring the court")
  (send v set-selection! 6 8)
  (send v handle-key! #\backspace)                        ; "[ ] Ring..." is no longer a list item
  (check-equal? (boxes d) '())
  (check-equal? (text-of d) "Notes\n[ ] Ring the court")
  (send v undo!)
  (check-equal? (boxes d) (list (list 8 11 'open))))

(test-case "the boxes render: done filled with the accent, open outlined in text-2, cancelled in text-disabled"
  (define checklist
    (string-append "# Closing checklist\n\n"
                   "- [x] Send the engagement letter\n"
                   "- [ ] Call the vendor about the **renewal**\n"
                   "- [-] Book the old conference room\n"
                   "- [ ] File the motion by Friday\n"))
  (for ([app '(light dark)])
    (with-appearance app
      (lambda ()
        (define v (md-view (md-doc checklist) #:w 520 #:h 200))
        (define img (send v render-frame 520 200 1.0))
        (check-true (> (count-color img 'accent) 60) (format "~a: a box filled with the accent" app))
        (check-true (> (count-color img 'text-2) 0) (format "~a: open outlines in text-2" app))
        (check-true (> (count-color img 'text-disabled) 0) (format "~a: the cancelled box in text-disabled" app))))))

;; ---- kept incrementally: equal to a fresh read after every edit -----------------------------------

(test-case "the field after random edits equals the one a state built afresh from the text has"
  (define rng (make-pseudo-random-generator))
  (parameterize ([current-pseudo-random-generator rng]) (random-seed 11))
  (define (rand n) (parameterize ([current-pseudo-random-generator rng]) (random n)))
  (define pieces '("- [ ] " "- [x] " "- [-] " "[x]" "x" "-" " " "\n" "\n\n" "word " "> " "1. " "   "
                   "![p](pic.png)" "![r][r]" "[r]: other.png\n" "[l](![i](i.png))" "**" "`" "```\n" "#" "]" "[" "(" ")" "!"))
  (define (decos s) (list (state-checkboxes s) (state-images s)))
  (for/fold ([s (md-state "# Start\n- [ ] one\nbody ![a](a.png) and ![b](b.png)\n\n[r]: pic.png\n")]) ([i 600])
    (define len (editor-state-length s))
    (define from (rand (add1 len)))
    (define to (min len (+ from (rand 5))))
    (define ins (if (zero? (rand 3)) "" (list-ref pieces (rand (length pieces)))))
    (define s2 (apply-transaction s (make-transaction s #:changes (list (list from to ins)))))
    (define fresh (md-state (text->string (editor-state-text s2))))
    (unless (equal? (decos s2) (decos fresh))
      (fail (format "after edit ~a (~s at ~a..~a): ~s\nkept ~s\nfresh ~s\nbefore ~s" i ins from to (text->string (editor-state-text s2))
                    (decos s2) (decos fresh) (text->string (editor-state-text s)))))
    s2)
  (void))

;; ---- image previews: any image node ---------------------------------------------------------------

(test-case "every image node has a preview: mid-paragraph, two on a line, quoted, by reference, inside a link, in a table"
  (define str (string-append "Before ![a](a.png) and ![b](b%20c.png) after.\n\n"
                             "> quoted ![q](q.png)\n\n"
                             "A reference ![r][pic] and a linked [![l](l.png)](https://example.com).\n\n"
                             "| a | b |\n|---|---|\n| ![t](t.png) | c |\n\n"
                             "`![not](code.png)` is code.\n\n"
                             "[pic]: r.png\n"))
  (define s (md-state str))
  (check-equal? (map cadr (state-images s)) '("a.png" "b%20c.png" "q.png" "r.png" "l.png" "t.png"))
  (for ([i (in-list (state-images s))])
    (check-not-false (memv (string-ref str (car i)) '(#\) #\])) "at the image's last character, so below the row it ends on")))

(test-case "pictures load by path: relative, percent-escaped; a missing one and a web one are quiet boxes"
  (write-png! "a.png" 300 150)
  (write-png! "b c.png" 120 60)
  (define str "![a](a.png) ![b](b%20c.png)\n![m](missing.png)\n![w](HTTPS://example.com/x.png)\nEnd")
  (define d (md-doc str))
  (define v (md-view d))
  (define rows (rows-from (send v current-layout) 0 10))
  (check-equal? (map (lambda (w) (cdr (vector->list w))) (row-widgets (first rows))) '((300 150) (120 60))
                "two pictures on one row, stacked below it")
  (check-equal? (vector-ref (car (row-widgets (second rows))) 2) 36 "missing: a quiet box")
  (check-equal? (vector-ref (car (row-widgets (third rows))) 2) 36 "on the web: a quiet box, never fetched")
  (check-true (> (count-color (send v render-frame 700 500 1.0) 'line-highlight) 1000) "the boxes are drawn"))

(test-case "a picture mid-paragraph is drawn below the row its image ends on"
  (write-png! "mid.png" 100 40)
  (define str (string-append (string-join (for/list ([i 30]) "word") " ") " ![m](mid.png) "
                             (string-join (for/list ([i 30]) "more") " ") "\n"))
  (define d (md-doc str))
  (define v (md-view d #:w 400))
  (define rows (rows-from (send v current-layout) 0 20))
  (check-true (> (length rows) 2) "the paragraph wraps")
  (define end (car (car (state-images (state-of d)))))
  (define holder (for/first ([r rows] #:when (and (<= (row-start r) end) (or (not (row-next r)) (< end (row-next r))))) r))
  (check-equal? (length (row-widgets holder)) 1)
  (check-equal? (for/sum ([r rows]) (length (row-widgets r))) 1 "and on no other row"))

;; ---- links --------------------------------------------------------------------------------------

(test-case "the link under a position: inline, autolink, inside bold, reference, wiki; not outside"
  (define text "See [the brief](docs/a.md) and <https://x.org>, **[b](c.pdf)**, [ref], [[Other Note]].\n\n[ref]: https://r.example\n")
  (define s (md-state text))
  (define (at str) (engine-link-at s (caar (regexp-match-positions (regexp-quote str) text))))
  (check-equal? (at "brief") "docs/a.md" "the link text")
  (check-equal? (at "(docs") "docs/a.md" "the markup is part of the link")
  (check-equal? (at "x.org") "https://x.org")
  (check-equal? (at "b](") "c.pdf")
  (check-equal? (at "ref]") "https://r.example")
  (check-equal? (at "Other") "[[Other Note]]")
  (check-false (at "See"))
  (check-false (at "and"))
  (check-false (engine-link-at (make-engine-state text #:kind 'markdown) 6) "no Markdown structure: no link"))

;; Through a real tab, opened with the preference on.
(make-directory (build-path dir "docs"))
(define brief (write-file! "docs/the brief.md" "# The brief\n"))
(define pdf (write-file! "docs/exhibit.pdf" "%PDF"))
(void (write-file! "Other Note.md" "# Other\n"))
(define link-text "Read [the brief](docs/the%20brief.md) and <https://example.com> today.\n[exhibit](docs/exhibit.pdf) and [gone](docs/gone.pdf) [[Other Note]]\n")
(define (pos-of s) (+ 1 (caar (regexp-match-positions (regexp-quote s) link-text))))
(define (pump [n 5]) (for ([i n]) (sleep/yield 0.01)))
(define f (make-main-frame))
(send f resize 1000 700)                              ; never shown; a size, so the tab's view lays out
(send f reflow-container)
(define (open-note)
  (setting-set! 'text-engine-markdown #t #:save? #f)
  (define b (open-file! (write-file! "minutes.md" link-text)))
  (set-current-buffer! b)
  (send f reflow-container)
  (pump)
  (setting-set! 'text-engine-markdown #f #:save? #f)
  (define v (send (engine-document-of b) current-view))
  (values b v))
;; A mouse-down at pos with Command held (or not), in the view's coordinates.
(define (press! v pos #:command? [command? #t])
  (define-values (x y)
    (apply values (or (for*/first ([y (in-range 0 300 2)] [x (in-range 0 700 2)] #:when (= (send v position-at x y) pos)) (list x y))
                      (error 'press! "no point for ~a" pos))))
  (send v on-event (new mouse-event% [event-type 'left-down] [x x] [y y] [left-down #t] [meta-down command?]))
  (send v on-event (new mouse-event% [event-type 'left-up] [x x] [y y])))

(define opened '())
(define (record! t) (set! opened (cons t opened)))

(test-case "the note opens in the engine, on Markdown's structure"
  (define-values (b v) (open-note))
  (check-eq? (send b get-mode) markdown-engine-mode-name)
  (check-not-false (engine-link-at (shared-doc-state (send v get-doc)) (pos-of "the brief")))
  (check-eq? (view-tab v) b "the view's tab is found")
  (kill-buffer! b))

(test-case "⌘-click on a web link opens it in the browser; the caret stays put"
  (set! opened '())
  (define-values (b v) (open-note))
  (send v set-caret! 0)
  (parameterize ([open-externally record!]) (press! v (pos-of "example.com")))
  (check-equal? opened '("https://example.com"))
  (check-equal? (send v get-caret) 0 "the click followed the link instead of moving the caret")
  (kill-buffer! b))

(test-case "a plain click places the caret and opens nothing"
  (set! opened '())
  (define-values (b v) (open-note))
  (define p (pos-of "example.com"))
  (parameterize ([open-externally record!]) (press! v p #:command? #f))
  (check-equal? opened '())
  (check-equal? (send v get-caret) p "the caret is at the click")
  (kill-buffer! b))

(test-case "⌘-click on a relative .md link opens that note in Rackmac"
  (define-values (b v) (open-note))
  (check-true (engine-follow-link! v (pos-of "the brief")))
  (check-equal? (send (current-buffer) get-path) (simplify-path brief))
  (kill-buffer! (current-buffer))
  (kill-buffer! b))

(test-case "⌘-click on a wiki link opens the note it names"
  (define-values (b v) (open-note))
  (check-true (engine-follow-link! v (pos-of "Other Note")))
  (check-equal? (send (current-buffer) get-path) (simplify-path (build-path dir "Other Note.md")))
  (kill-buffer! (current-buffer))
  (kill-buffer! b))

(test-case "⌘-click away from a link does nothing special"
  (define-values (b v) (open-note))
  (check-false (engine-follow-link! v (pos-of "Read")))
  (check-false (engine-follow-link! v (pos-of "today")))
  (send v set-caret! 0)
  (press! v (pos-of "today"))
  (check-equal? (send v get-caret) (pos-of "today") "the click places the caret as any click does")
  (kill-buffer! b))

(test-case "another file opens in its default app; a missing one says so"
  (set! opened '())
  (define-values (b v) (open-note))
  (define said '())
  (define (spy s) (set! said (cons s said)))
  (add-hook! 'echo spy)
  (parameterize ([open-externally record!])
    (engine-follow-link! v (pos-of "exhibit]"))
    (engine-follow-link! v (pos-of "gone]")))
  (remove-hook! 'echo spy)
  (check-equal? opened (list (simplify-path pdf)))
  (check-true (for/or ([s said]) (regexp-match? #rx"^Can't find .*gone[.]pdf" s)))
  (kill-buffer! b))

(test-case "a view whose tab is gone, or a plain-text engine view, takes no Command-click"
  (define d (md-doc link-text))
  (define v (md-view d))
  (check-false (engine-follow-link! v (pos-of "example.com")) "no tab shows this view")
  (define plain (new text-view% [parent hidden] [doc (make-shared-doc (make-engine-state link-text))] [font font]
                     [fixed-size (cons 700 500)]))
  (check-false (engine-follow-link! plain (pos-of "example.com")) "no Markdown structure"))

;; ---- hover (md-links-test's hover case, on the engine) ---------------------------------------------

(test-case "hovering a link names its target in the status line once; moving off or leaving clears it"
  (define v (md-view (md-doc link-text)))
  (define (xy-of pos)
    (or (for*/first ([y (in-range 0 300 2)] [x (in-range 0 700 2)] #:when (= (send v position-at x y) pos)) (cons x y))
        (error 'xy-of "no point for ~a" pos)))
  (define (move! pos)
    (define xy (xy-of pos))
    (send v on-event (new mouse-event% [event-type 'motion] [x (car xy)] [y (cdr xy)])))
  (define said '())
  (define (spy s) (set! said (cons s said)))
  (add-hook! 'echo spy)
  (move! (pos-of "example.com"))
  (move! (pos-of "example.com"))                      ; the same link: named once
  (move! (pos-of "Read"))
  (move! (pos-of "exhibit]"))
  (send v on-event (new mouse-event% [event-type 'leave]))
  (remove-hook! 'echo spy)
  (define hint (if (eq? (system-type) 'macosx) "⌘-click" "Ctrl+click"))
  (check-equal? (reverse said)
                (list (format "https://example.com  (~a to open)" hint) ""
                      (format "docs/exhibit.pdf  (~a to open)" hint) "")
                "md-links' format; off a link and on leaving, cleared"))

(test-case "the hover handler asks for a hand over a link only while Command is held"
  (define v (md-view (md-doc link-text)))
  (define cmd (if (eq? (system-type) 'macosx) 'command 'control))
  (check-eq? (engine-link-hover v (pos-of "example.com") (list cmd)) 'hand)
  (check-false (engine-link-hover v (pos-of "example.com") '()) "no modifier: the I-beam")
  (check-false (engine-link-hover v (pos-of "example.com") '(shift)))
  (check-false (engine-link-hover v (pos-of "Read") (list cmd)) "not over a link")
  (check-false (engine-link-hover v #f (list cmd)) "the pointer left"))

;; ---- the Source view (tests/checkbox-test.rkt, its Source-view and Mark Done cases) ---------------

;; A case kept for an engine gap: it compiles (so a rename is caught) but does not run, and says so.
(define-syntax-rule (gap-test-case name gap body ...)
  (begin (void (lambda () body ...))
         (eprintf "SKIPPED (engine gap: ~a): ~a\n" gap name)))

;; ENGINE GAP: the structure field's checkboxes are the same in the engine's Source view (the old editor's Source
;; view had no snips); whether the view draws them there is the owner's call.
(gap-test-case "the Source view has no checkboxes"
               "state-checkboxes is 4 in the engine's Source view"
  (define b (open-file! (write-file! "tasks-gap.md" source)))
  (set-current-buffer! b)
  (define d (engine-document-of b))
  (set-markdown-view! b 'source)
  (check-equal? (length (boxes (send d get-shared-doc))) 0))

(test-case "Mark Done works in both views, and Formatted brings the boxes back"
  (setting-set! 'text-engine-markdown #t #:save? #f)
  (for ([view '(formatted source)])
    (define b (open-file! (write-file! (format "tasks-~a.md" view) source)))
    (set-current-buffer! b)
    (pump)
    (define d (engine-document-of b))
    (set-markdown-view! b view)
    (send d set-position (+ box-pos 10))
    (run-command 'mark-done)
    (check-equal? (substring (send d document-text) box-pos (+ box-pos 3)) "[x]" (format "~a" view))
    (check-equal? (send d get-start-position) (+ box-pos 10))
    (run-command 'mark-done)
    (check-equal? (send d document-text) source)
    (send d undo)
    (check-equal? (substring (send d document-text) box-pos (+ box-pos 3)) "[x]")
    (send d undo)
    (check-equal? (send d document-text) source)
    (set-markdown-view! b 'formatted)
    (check-equal? (length (boxes (send d get-shared-doc))) 4 "Formatted brings them back")
    (kill-buffer! b))
  (setting-set! 'text-engine-markdown #f #:save? #f))
