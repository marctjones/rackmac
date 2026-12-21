#lang racket/base
;; Wave F, piece F2 (docs/TEXT-ENGINE-DESIGN.md §8, "Phase 4, F0", the F2 brief and its "as built"
;; note): folds and the front-matter summary for Markdown in the engine, as `replace` decorations
;; (rackmac/text-engine/md-engine-folds.rkt). What the fold and front-matter tests (now removed with the earlier editor) checked on a
;; text view, checked here on a note opened in the engine, through
;; the document and its view: a fold hides a section from the structure field's outline, folding is not
;; an edit, save and copy see the whole text, the caret never rests inside, Find opens what it lands
;; in, a click unfolds; and a fold survives an edit inside it, Undo across it, and a backup restored.
(require "rally-window.rkt")   ; first: Rally's headless host, the app's window on it and its loop
(require "isolated-home.rkt")
(require rackunit racket/class  racket/file racket/list racket/string
         "../rackmac/editor.rkt" "../rackmac/ext/base/commands.rkt" "../rackmac/settings.rkt"
         "../rackmac/document-view.rkt" "../rackmac/hook.rkt" "../rackmac/search.rkt" "../rackmac/command.rkt"
         (only-in "../rackmac/ext/markdown/md-fold.rkt")
         (only-in "../rackmac/ext/markdown/md-view.rkt" set-markdown-view!)   ; the View menu's commands, which fold in the engine too
         "../rackmac/ext/markdown/lang-markdown-engine.rkt"
         "../rackmac/text-engine/document.rkt" "../rackmac/text-engine/view-core.rkt" "../rackmac/text-engine/view-rally.rkt"
         "../rackmac/text-engine/layout.rkt" "../rackmac/ext/markdown/md-engine-folds.rkt"
         (only-in "../rackmac/text-engine/structure.rkt" structure-provider-transaction)
         (only-in "../rackmac/ext/markdown/md-structure.rkt" markdown-structure-provider)
         "../rally/rally-text/main.rkt")

(define dir (make-temporary-file "f2-folds-~a" 'directory))
(define (write-file! name content)
  (define p (build-path dir name))
  (call-with-output-file p (lambda (o) (write-string content o)) #:exists 'truncate)
  p)

(define f (open-test-window!))                ; hidden: show is never called
(define (pump [n 5]) (for ([i n]) (pump-for! 0.01)))

(define counter 0)
;; A note in the engine holding text; its buffer and document.
(define (note text)
  (set! counter (add1 counter))
  (define b (open-file! (write-file! (format "n~a.md" counter) text)))
  (set-current-buffer! b)
  (pump)
  (define d (engine-document-of b))
  (unless d (error 'note "not opened in the engine"))
  (values b d))
(define (state d) (send d get-state))
(define (text-of d) (send d document-text))
(define (folds d) (state-section-folds (state d)))
(define (fm d) (state-front-matter (state d)))
(define (caret d) (send d get-start-position))
(define (view d) (send d current-view))
;; Inside a replaced unit the view lays out (any provider's), strictly.
(define (inside-fold? d pos)
  (define-values (units specs) (state-replaces (state d)))
  (for/or ([u (in-vector units)]) (< (car u) pos (cdr u))))
;; The view's point over the replaced range that starts at pos.
(define (point-over v pos)
  (or (for*/first ([y (in-range 0 600 3)] [x (in-range 0 900 2)]
                   #:when (let-values ([(p sg) (send v hit-at x y)]) (and sg (= (seg-from sg) pos))))
        (list x y))
      (error 'point-over "no replaced range at ~a" pos)))
(define hidden #f)
;; A click through a view of the note's shared document with a size (the tab's own view is never
;; shown here, so it has none): the state it clicks is the tab's.
(define (click-at! v0 pos)
  (define v (new text-view-rally% [parent hidden] [doc (send v0 get-doc)] [font (engine-view-font)] [decorated? #t]
                 [fixed-size (cons 700 500)]))
  (define xy (point-over v pos))
  (send v on-event (new fake-mouse-event% [event-type 'left-down] [x (car xy)] [y (cadr xy)] [left-down #t]))
  (send v on-event (new fake-mouse-event% [event-type 'left-up] [x (car xy)] [y (cadr xy)]))
  (send v on-event (new fake-mouse-event% [event-type 'leave] [x 0] [y 0]))   ; stops the view's modifier poll
  (send v detach!))

;; ---- sections (the fold cases) ---------------------------------------------------------------

(define source
  (string-append "# One\n\nFirst body line.\nSecond body line with needle.\n\n"
                 "## Child\n\nChild body.\n\n"
                 "# Two\n\nTwo body.\n"))
(define (at-text s [src source]) (car (regexp-match-positions (regexp-quote s) src)))

(test-case "Collapse Section hides the body in one fold over the source; folding is not an edit"
  (define-values (b d) (note source))
  (send d set-position (car (at-text "First")))
  (check-true (collapse-section! d))
  (define hs (cdr (at-text "# One")))
  (define one-end (- (car (at-text "# Two")) 1))              ; the newline before the next heading stays
  (check-equal? (folds d) (list (cons hs one-end)))
  (check-equal? (text-of d) source "the text is unchanged")
  (check-false (send d is-modified?) "folding is not an edit")
  (check-false (send d can-undo?) "and never enters undo")
  (check-equal? (caret d) hs "the caret was in the section: now at the heading's end")
  (kill-buffer! b))

(test-case "round trip: save, copy and search see the hidden text"
  (define-values (b d) (note source))
  (send d set-position (car (at-text "First")))
  (collapse-section! d)
  (define p (make-temporary-file "rackmac-f2-~a.md"))
  (send b save-to! p)                          ; the tab writes the file (wave 3, K)
  (check-equal? (file->bytes p) (string->bytes/utf-8 source))
  (delete-file p)
  (send (view d) select-all!)
  (check-equal? (send (view d) selected-text) source "copy")
  (check-equal? (find-matches (text-of d) "needle") (list (at-text "needle")))
  (kill-buffer! b))

(test-case "the caret never rests inside a fold"
  (define-values (b d) (note source))
  (collapse-section! d)
  (define v (view d))
  (send v set-caret! 0)
  (for ([i (in-range (string-length source))])
    (send v handle-key! 'right)
    (check-false (inside-fold? d (caret d)) (format "Right #~a" i)))
  (for ([p (in-range (string-length source))])
    (send d set-position p)
    (check-false (inside-fold? d (caret d)) (format "set-position ~a" p))
    (send d set-position 0 p)
    (check-false (inside-fold? d (send d get-end-position)) (format "selection to ~a" p)))
  (kill-buffer! b))

(test-case "Find opens a fold a match is in, and the match is then selected as itself"
  (define-values (b d) (note source))
  (send d set-position (car (at-text "First")))
  (collapse-section! d)
  (define m (at-text "needle"))
  (run-hook 'reveal-range d (car m) (cdr m))
  (check-equal? (folds d) '() "unfolded")
  (send d set-position (car m) (cdr m))
  (check-equal? (cons (send d get-start-position) (send d get-end-position)) m "the match itself, not the whole fold")
  (check-equal? (text-of d) source)
  (check-false (send d can-undo?))
  (kill-buffer! b))

(test-case "Expand Section and a click on the fold put it back"
  (define-values (b d) (note source))
  (collapse-section! d)
  (check-equal? (length (folds d)) 1)
  (send d set-position 2)
  (check-true (expand-section! d))
  (check-equal? (folds d) '())
  (collapse-section! d)
  (define start (car (car (folds d))))
  (click-at! (view d) start)
  (check-equal? (folds d) '() "a click on the … opens it")
  (check-equal? (caret d) start "the caret at the heading's end, where the fold was")
  (check-false (send d can-undo?) "the click is not an edit")
  (check-false (send d is-modified?))
  (check-equal? (text-of d) source)
  (kill-buffer! b))

(test-case "folding a parent takes its folded child with it; expanding restores everything"
  (define-values (b d) (note source))
  (send d set-position (car (at-text "Child body")))
  (collapse-section! d)
  (check-equal? (length (folds d)) 1 "the child")
  (send d set-position 2)
  (collapse-section! d)
  (check-equal? (length (folds d)) 1 "one fold now: the parent's")
  (check-equal? (car (car (folds d))) (cdr (at-text "# One")))
  (expand-section! d)
  (check-equal? (folds d) '())
  (check-equal? (text-of d) source)
  (kill-buffer! b))

(test-case "Collapse All and Expand All"
  (define-values (b d) (note source))
  (send d set-position (car (at-text "Child body")))
  (check-true (collapse-all-sections! d))
  (check-equal? (folds d) (list (cons (cdr (at-text "# One")) (- (car (at-text "# Two")) 1))
                                (cons (cdr (at-text "# Two")) (string-length source))))
  (check-false (inside-fold? d (caret d)) "the caret went before the fold it was in")
  (check-true (expand-all-sections! d))
  (check-equal? (folds d) '())
  (check-false (send d can-undo?))
  (kill-buffer! b))

(test-case "a fold whose heading is edited away goes back to text"
  (define-values (b d) (note source))
  (collapse-section! d)
  (send d delete 0 2)                                           ; "# One" -> "One"
  (check-equal? (folds d) '())
  (check-equal? (text-of d) (substring source 2))
  (kill-buffer! b))

(test-case "typing in the heading line keeps the fold"
  (define-values (b d) (note source))
  (collapse-section! d)
  (send d insert "s" (cdr (at-text "# One")))
  (check-equal? (length (folds d)) 1)
  (check-equal? (car (car (folds d))) (add1 (cdr (at-text "# One"))))
  (check-equal? (text-of d) (string-replace source "# One" "# Ones"))
  (kill-buffer! b))

(test-case "an empty section has nothing to fold"
  (define-values (b d) (note "# Empty\n# Next\n"))
  (send d set-position 2)
  (check-false (collapse-section! d))
  (kill-buffer! b))

;; ---- folds survive edits (the brief: an edit inside, Undo across, a backup restored) -------------

(test-case "a fold survives an edit inside it, and Undo and Redo across it"
  (define-values (b d) (note source))
  (send d set-position (car (at-text "First")))
  (collapse-section! d)
  (define r (car (folds d)))
  ;; an edit inside the hidden text, as Replace or an extension makes it
  (send d insert "XX" (car (at-text "First")))
  (check-equal? (folds d) (list (cons (car r) (+ 2 (cdr r)))) "the fold holds the new text")
  (check-equal? (text-of d) (string-replace source "First" "XXFirst"))
  (send d undo)
  (check-equal? (text-of d) source)
  (check-equal? (folds d) (list r) "Undo maps it back")
  (send d redo)
  (check-equal? (folds d) (list (cons (car r) (+ 2 (cdr r)))) "and Redo forward")
  ;; an edit before it moves it; one after it leaves it
  (send d insert "Intro\n" 0)
  (check-equal? (folds d) (list (cons (+ 6 (car r)) (+ 8 (cdr r)))))
  (send d insert "!" (string-length (text-of d)))
  (check-equal? (folds d) (list (cons (+ 6 (car r)) (+ 8 (cdr r)))))
  ;; Undo of an edit made before the fold existed, that reaches inside it
  (send d undo) (send d undo) (send d undo)
  (check-equal? (text-of d) source)
  (check-equal? (folds d) (list r))
  (check-false (inside-fold? d (caret d)))
  (kill-buffer! b))

(test-case "a backup restored: the text replaced whole, no fold left behind, one Undo back"
  (define-values (b d) (note (string-append "---\ntitle: T\n---\n" source)))
  (send d set-position (+ 17 (car (at-text "First"))))
  (collapse-section! d)
  (check-equal? (length (folds d)) 1)
  (define backup (string-append "---\ntitle: Backup\n---\n" (string-replace source "First" "Restored")))
  (send d restore-text! backup 0)
  (send b set-modified #t) (pump)
  (check-equal? (text-of d) backup)
  (check-equal? (folds d) '() "the folded text was replaced: nothing is left folded")
  (check-equal? (fm d) (list 'closed 21 "▸ Backup") "the front matter closed again, summarized from the backup")
  (for ([p (in-range (string-length backup))])
    (send d set-position p)
    (check-false (inside-fold? d (caret d))))
  (send d undo)
  (check-equal? (text-of d) (string-append "---\ntitle: T\n---\n" source))
  (check-equal? (fm d) (list 'closed 16 "▸ T"))
  (kill-buffer! b))

;; ---- front matter (the front-matter cases) ----------------------------------------------

(define fmt "---\ntitle: My Note\ntags: [alpha, beta]\nauthor: Someone Else\n---")
(define fsource (string-append fmt "\n# Heading\n\nBody with needle.\n"))

(test-case "the summary is title · tags"
  (check-equal? (front-matter-summary '(("title" . "My Note") ("tags" "a" "b"))) "My Note · a, b")
  (check-equal? (front-matter-summary '(("title" . "Only"))) "Only")
  (check-equal? (front-matter-summary '(("tags" "x"))) "x")
  (check-equal? (front-matter-summary '(("author" . "Me"))) "Front matter"))

(test-case "a note starting with an unclosed --- (no fields) still opens: no raise, text kept, summary reads Front matter"
  (check-equal? (front-matter-summary #f) "Front matter")
  (for ([text (list "---\ntitle: never closed\n\nBody text.\n" "---\n")])
    (define-values (b d) (note text))
    (check-equal? (text-of d) text)
    (check-not-exn (lambda () (state d)))
    (check-not-exn (lambda () (fm d)))
    (kill-buffer! b)))

(test-case "a note with front matter opens with the one-line summary; not an edit"
  (define-values (b d) (note fsource))
  (check-equal? (fm d) (list 'closed (string-length fmt) "▸ My Note · alpha, beta"))
  (check-equal? (text-of d) fsource)
  (check-false (send d is-modified?))
  (check-false (send d can-undo?))
  (define p (make-temporary-file "rackmac-f2-fm-~a.md"))
  (send b save-to! p)                          ; the tab writes the file (wave 3, K)
  (check-equal? (file->bytes p) (string->bytes/utf-8 fsource))
  (delete-file p)
  (send (view d) select-all!)
  (check-equal? (send (view d) selected-text) fsource "copy sees the whole block")
  (kill-buffer! b))

(test-case "a click opens the block and a click on its ▾ --- closes it again"
  (define-values (b d) (note fsource))
  (click-at! (view d) 0)
  (check-equal? (fm d) '(open))
  (check-equal? (caret d) (string-length fmt) "the caret after the block")
  (check-false (inside-fold? d 10) "the rest of the block is ordinary text")
  (click-at! (view d) 0)
  (check-equal? (fm d) (list 'closed (string-length fmt) "▸ My Note · alpha, beta"))
  (check-equal? (text-of d) fsource)
  (check-false (send d is-modified?) "opening and closing are not edits")
  (check-false (send d can-undo?))
  (kill-buffer! b))

(test-case "editing inside the opened block re-summarizes it when it closes"
  (define-values (b d) (note fsource))
  (click-at! (view d) 0)
  (send d insert " Two" (cdr (at-text "My Note" fsource)))
  (check-equal? (fm d) '(open) "still open while editing")
  (click-at! (view d) 0)
  (check-equal? (fm d) (list 'closed (+ 4 (string-length fmt)) "▸ My Note Two · alpha, beta"))
  (kill-buffer! b))

(test-case "Find opens a closed block"
  (define-values (b d) (note fsource))
  (define m (at-text "Someone" fsource))
  (run-hook 'reveal-range d (car m) (cdr m))
  (check-equal? (fm d) '(open))
  (send d set-position (car m) (cdr m))
  (check-equal? (cons (send d get-start-position) (send d get-end-position)) m)
  (kill-buffer! b))

(test-case "a block being typed stays open under the caret; breaking its fences makes it text"
  (define-values (b d) (note "\n# Title\n"))
  (check-false (fm d))
  (send d set-position 0)
  (send d insert "---\ntitle: Fresh\n---")                     ; typed at the caret: it ends in the block
  (check-false (fm d) "the caret is at the block's end: it stays text")
  (send d set-position 10)
  (check-false (fm d) "the caret is in the block: it stays text")
  (send d set-position (string-length (text-of d)))
  (check-equal? (car (fm d)) 'closed "the caret left: it closes")
  (define-values (c e) (note fsource))
  (click-at! (view e) 0)
  (send e delete (- (string-length fmt) 3) (string-length fmt))   ; the closing fence
  (check-false (fm e) "no block, no fold")
  (kill-buffer! b) (kill-buffer! c))

(test-case "a note without front matter, and one whose first block is not front matter"
  (define-values (b d) (note "# Just a heading\n\nBody\n"))
  (check-false (fm d))
  (define-values (c e) (note "text\n---\ntitle: x\n---\n"))
  (check-false (fm e))
  (kill-buffer! b) (kill-buffer! c))

(test-case "folds of sections and front matter coexist"
  (define-values (b d) (note fsource))
  (send d set-position (car (at-text "Body" fsource)))
  (collapse-section! d)
  (check-equal? (length (folds d)) 1)
  (check-equal? (car (fm d)) 'closed)
  (click-at! (view d) 0)
  (check-equal? (fm d) '(open))
  (check-equal? (length (folds d)) 1 "the section stays folded")
  (check-equal? (text-of d) fsource)
  (kill-buffer! b))

(test-case "the View menu's commands fold in the engine; Collapse All and Expand All are there too"
  (define-values (b d) (note source))
  (for ([c '(collapse-section expand-section collapse-all-sections expand-all-sections)])
    (check-true (command-enabled? (find-command c)) (format "~a applies to a note in the engine" c)))
  (send d set-position (car (at-text "First")))
  (run-command 'collapse-section)
  (check-equal? (folds d) (list (cons (cdr (at-text "# One")) (- (car (at-text "# Two")) 1))))
  (run-command 'expand-section)
  (check-equal? (folds d) '())
  (run-command 'collapse-all-sections)
  (check-equal? (length (folds d)) 2)
  (run-command 'expand-all-sections)
  (check-equal? (folds d) '())
  (check-false (send d can-undo?))
  (check-false (send d is-modified?))
  (kill-buffer! b))


(test-case "the fold field's unfold-effect: overlapping folds and the exact one go, others stay; a spec is kept"
  (define s0 (make-editor-state "0123456789abcdefghij" #:extensions (list fold-extension)))
  (define (fx s . es) (apply-transaction s (make-transaction s #:effects es)))
  (define s1 (fx s0 (effect fold-effect (cons 2 5)) (effect fold-effect (list 8 12 'mine)) (effect fold-effect (cons 15 18))))
  (check-equal? (state-folds s1) (vector (cons 2 5) (cons 8 12) (cons 15 18)))
  (check-equal? (for/list ([d (in-list (decoration-set->list (state-field-ref s1 fold-field)))]) (decoration-spec d))
                '(fold mine fold))
  (check-equal? (state-folds (fx s1 (effect unfold-effect (cons 10 11)))) (vector (cons 2 5) (cons 15 18)) "a range inside one")
  (check-equal? (state-folds (fx s1 (effect unfold-effect (cons 5 8)))) (vector (cons 2 5) (cons 8 12) (cons 15 18)) "touching is not overlapping")
  (check-equal? (state-folds (fx s1 (effect unfold-effect (cons 2 5)))) (vector (cons 8 12) (cons 15 18)) "exactly one")
  (check-equal? (state-folds (fx s1 (effect unfold-effect (cons 0 20)))) (vector) "all of them"))

;; ---- the gutter's triangles and the clicks' transactions (the follow-up on F0b) -----------------

(define (disclosures d) (state-section-disclosures (state d)))
(define (sized-view doc) (new text-view-rally% [parent hidden] [doc doc] [font (engine-view-font)] [decorated? #t]
                              [fixed-size (cons 700 500)]))
;; The point in v's gutter beside the line that starts at line-pos, or #f when nothing is drawn there.
(define (gutter-point v line-pos)
  (for*/first ([y (in-range 0 500 2)] [x (in-range 0 (send v get-x-inset) 2)]
               #:when (let-values ([(sp pos) (send v gutter-at x y)]) (and sp (= pos line-pos))))
    (list x y)))
(define (gutter-click! d line-pos)
  (define v (sized-view (send (view d) get-doc)))
  (define xy (or (gutter-point v line-pos) (error 'gutter-click! "no triangle beside ~a" line-pos)))
  (send v on-event (new fake-mouse-event% [event-type 'left-down] [x (car xy)] [y (cadr xy)] [left-down #t]))
  (send v on-event (new fake-mouse-event% [event-type 'left-up] [x (car xy)] [y (cadr xy)]))
  (send v on-event (new fake-mouse-event% [event-type 'leave] [x 0] [y 0]))   ; stops the view's modifier poll
  (send v detach!))

(define one (car (at-text "# One")))
(define child (car (at-text "## Child")))
(define two (car (at-text "# Two")))

(test-case "a triangle beside each heading with a section: ▾ open, ▸ folded; none for an empty section"
  (define-values (b d) (note source))
  (check-equal? (disclosures d) (list (cons one 'open) (cons child 'open) (cons two 'open)))
  (define v (sized-view (send (view d) get-doc)))
  (check-not-false (gutter-point v one) "drawn in the gutter beside the heading")
  (check-false (gutter-point v (car (at-text "First"))) "not beside a body line")
  (send v detach!)
  (send d set-position (car (at-text "Child body")))
  (collapse-section! d)
  (check-equal? (disclosures d) (list (cons one 'open) (cons child 'closed) (cons two 'open)))
  (kill-buffer! b)
  (define-values (b2 d2) (note "# Empty\n# Next\n\nbody\n"))
  (check-equal? (disclosures d2) (list (cons (string-length "# Empty\n") 'open)))
  (kill-buffer! b2))

(test-case "a heading inside a folded section has no triangle (it shares the fold's row)"
  (define-values (b d) (note source))
  (send d set-position 2)
  (collapse-section! d)
  (check-equal? (disclosures d) (list (cons one 'closed) (cons two 'open)))
  (expand-section! d)
  (check-equal? (disclosures d) (list (cons one 'open) (cons child 'open) (cons two 'open)))
  (kill-buffer! b))

(test-case "a click on the triangle folds, and a click on it again unfolds; not an edit"
  (define-values (b d) (note source))
  (send d set-position (car (at-text "needle")))
  (gutter-click! d one)
  (check-equal? (folds d) (list (cons (cdr (at-text "# One")) (- two 1))))
  (check-equal? (caret d) (cdr (at-text "# One")) "the caret was in the section: out of it, before the fold")
  (check-equal? (disclosures d) (list (cons one 'closed) (cons two 'open)))
  (gutter-click! d one)
  (check-equal? (folds d) '())
  (check-equal? (disclosures d) (list (cons one 'open) (cons child 'open) (cons two 'open)))
  (gutter-click! d child)
  (check-equal? (folds d) (list (cons (cdr (at-text "## Child")) (- two 1))) "the child's own section")
  (check-false (send d can-undo?) "no undo step")
  (check-false (send d is-modified?))
  (check-equal? (text-of d) source)
  (kill-buffer! b))

(test-case "the triangles follow an edit above them, Undo, Collapse All and a heading edited away"
  (define-values (b d) (note source))
  (send d insert "Intro.\n\n" 0)
  (define n (string-length "Intro.\n\n"))
  (check-equal? (map car (disclosures d)) (list (+ one n) (+ child n) (+ two n)))
  (send d undo)
  (check-equal? (map car (disclosures d)) (list one child two))
  (collapse-all-sections! d)
  (check-equal? (disclosures d) (list (cons one 'closed) (cons two 'closed)))
  (expand-all-sections! d)
  (check-equal? (map cdr (disclosures d)) '(open open open))
  (send d delete two (+ two 2))                                ; "# Two" -> "Two"
  (check-equal? (map car (disclosures d)) (list one child))
  (kill-buffer! b))

(test-case "a selection that only moves keeps the set itself (no relayout), front matter or not"
  (for ([text (list source (string-append "---\ntitle: T\n---\n\n" source))])
    (define-values (b d) (note text))
    (define (set-now) (cdr (assq (quote md-folds) (state-decorations (state d)))))
    (define s0 (set-now))
    (send d set-position (- (string-length text) 3))
    (send d set-position (- (string-length text) 5))
    (check-eq? (set-now) s0 (substring text 0 3))
    (kill-buffer! b)))

(test-case "a click on a fold or the front matter needs no open document: its transaction is the click's"
  (define s0 (make-engine-state (string-append "---\ntitle: T\n---\n\n" source) #:kind 'markdown))
  (define doc (make-shared-doc (apply-transaction s0 (structure-provider-transaction s0 markdown-structure-provider))))
  (define off (string-length "---\ntitle: T\n---\n\n"))
  (check-equal? (state-front-matter (shared-doc-state doc)) (list 'closed 16 "▸ T"))
  (define v (sized-view doc))
  (define (click! pos)
    (define xy (point-over v pos))
    (send v on-event (new fake-mouse-event% [event-type 'left-down] [x (car xy)] [y (cadr xy)] [left-down #t]))
    (send v on-event (new fake-mouse-event% [event-type 'left-up] [x (car xy)] [y (cadr xy)])))
  (click! 0)
  (check-equal? (state-front-matter (shared-doc-state doc)) (list 'open) "opened")
  (doc-dispatch! doc (fold-section-transaction (shared-doc-state doc) (+ off 2)))
  (define start (car (car (state-section-folds (shared-doc-state doc)))))
  (click! start)
  (check-equal? (state-section-folds (shared-doc-state doc)) '() "the … opens")
  (check-equal? (sel-range-head (selection-main (editor-state-selection (shared-doc-state doc)))) start)
  (send v on-event (new fake-mouse-event% [event-type (quote leave)] [x 0] [y 0]))
  (send v detach!))

(test-case "show on hover: only the triangle of the heading under the pointer is drawn; not an edit"
  (define-values (b d) (note source))
  (define v (sized-view (send (view d) get-doc)))
  (define (move! x y) (send v on-event (new fake-mouse-event% [event-type 'motion] [x x] [y y])))
  (define (shown) (for/list ([dec (in-list (decoration-set->list (cdr (assq 'md-folds (state-decorations (state d))))))]
                             #:when (and (pair? (decoration-spec dec)) (eq? (car (decoration-spec dec)) 'section-disclosure))
                             #:when (caddr (decoration-spec dec)))
                    (decoration-from dec)))
  (check-equal? (shown) '() "nothing drawn while the pointer is elsewhere")
  (define g-one (gutter-point v one))
  (define g-child (gutter-point v child))
  (define g-body (list (car g-one) (cadr (or (for*/first ([y (in-range 0 500 2)]
                                                          #:when (let ([p (send v position-at (+ (send v get-x-inset) 20) y)])
                                                                   (= (text-offset->line (editor-state-text (state d)) p)
                                                                      (text-offset->line (editor-state-text (state d)) (car (at-text "First"))))))
                                               (list 0 y))))))
  (move! (+ (send v get-x-inset) 30) (cadr g-one))
  (check-equal? (state-section-hover (state d)) one "over the heading's text")
  (check-equal? (shown) (list one) "its triangle alone")
  (move! (car g-body) (cadr g-body))
  (check-false (state-section-hover (state d)) "over a body line: none")
  (move! (car g-child) (cadr g-child))
  (check-equal? (shown) (list child) "over the gutter beside a heading")
  (send d insert "x" (car (at-text "Two body")))
  (check-equal? (shown) (list child) "an edit elsewhere keeps it")
  (send v on-event (new fake-mouse-event% [event-type 'leave] [x 0] [y 0]))
  (check-equal? (shown) '() "the pointer left the view")
  (move! (car g-one) (cadr g-one))
  (send v on-event (new fake-mouse-event% [event-type 'left-down] [x (car g-one)] [y (cadr g-one)] [left-down #t]))
  (send v on-event (new fake-mouse-event% [event-type 'left-up] [x (car g-one)] [y (cadr g-one)]))
  (check-equal? (map car (folds d)) (list (cdr (at-text "# One"))) "a click where it shows folds")
  (check-equal? (state-section-disclosures (state d)) (list (cons one 'closed) (cons two 'open)) "the x went in after # Two")
  (check-equal? (shown) (list one) "still under the pointer, now ▸")
  (check-equal? (send d can-undo?) #t "the one Undo step is the typed x, not the hover")
  (send d undo)
  (check-false (send d can-undo?))
  (send v on-event (new fake-mouse-event% [event-type 'leave] [x 0] [y 0]))   ; stops the view's modifier poll
  (send v detach!)
  (kill-buffer! b))

;; ---- the Source view (the Source-view cases) ----

;; A case kept for an engine gap: it compiles (so a rename is caught) but does not run, and says so.
(define-syntax-rule (gap-test-case name gap body ...)
  (begin (void (lambda () body ...))
         (eprintf "SKIPPED (engine gap: ~a): ~a\n" gap name)))

(test-case "the Source view keeps the text, is not an edit, and Formatted brings the note back"
  (define-values (b d) (note fsource))
  (set-current-buffer! b)
  (send d set-position (car (at-text "needle" fsource)))
  (collapse-section! d)
  (set-markdown-view! b 'source)
  (check-equal? (text-of d) fsource "the text is the source")
  (check-false (send d is-modified?))
  (set-markdown-view! b 'formatted)
  (check-equal? (length (folds d)) 1 "the fold is still there")
  (check-equal? (text-of d) fsource)
  (kill-buffer! b))

;; Was a gap (#575): md-engine-folds.rkt's provider draws nothing in the Source view (the old editor's Source view
;; showed everything); the field keeps its folds for Formatted (the case above).
(test-case "the Source view shows everything: nothing replaced, no fold to make"
  (define-values (b d) (note fsource))
  (set-current-buffer! b)
  (send d set-position (car (at-text "needle" fsource)))
  (collapse-section! d)
  (set-markdown-view! b 'source)
  (define-values (units specs) (state-replaces (state d)))
  (check-equal? (vector-length units) 0 "nothing is replaced in the Source view")
  (check-false (collapse-section! d) "no folds in the Source view")
  (kill-buffer! b))

