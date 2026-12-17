#lang racket/base
;; The seam (docs/TEXT-ENGINE-DESIGN.md, Phase 0; rackmac/buffer-api.rkt): the buffer functions of
;; rackmac/api read and change text, keep one undo step, refuse what the document refuses, and move
;; markers through every edit, a random sequence checked against a plain-string model included; a
;; folded note is edited through them without opening the fold (M3 did not hold); a document is asked
;; by capability, not by class; and the table of core hooks matches every `run-hook` in rackmac/.
;;
;; The seam functions come from rackmac/api only. The folded note needs the app's Markdown view, so
;; that part also requires the modules that build one, as tests/front-matter-fold-test.rkt does.
(require "no-front.rkt")   ; first: GUI tests must never take keyboard focus
(require rackunit racket/class racket/gui/base racket/list racket/string racket/file racket/runtime-path
         (except-in "../rackmac/api.rkt" attach-document! detach-document!)
         (only-in "../rackmac/editor.rkt" new-text%-tab!)
         (submod "../rackmac/buffer-api.rkt" test-internals)
         (only-in "../rackmac/document.rkt" document-supports?)
         (only-in "../rackmac/document-view.rkt" attach-document! detach-document!)
         (only-in "../rackmac/frame.rkt" make-main-frame)
         (only-in "../rackmac/md-view.rkt" set-markdown-view!)
         (only-in "../rackmac/md-fold.rkt" fold-snips collapse-section! expand-section!)
         (only-in "../rackmac/md-front-matter.rkt" front-matter-snip-at)
         "../rackmac/commands.rkt" "../rackmac/md-style.rkt"
         "../rackmac/lang-table.rkt" "../rackmac/lang-docx.rkt")   ; the model-owned tabs below

(define-runtime-path core-dir "../rackmac")
(define-runtime-path docx-corpus "../rackmac-docx/tests/corpus")
(define f (make-main-frame))

;; the text% half of the seam (code Languages' tabs); the app's own tabs are engine tabs (G2)
(define (text-tab s #:mode [mode 'text-mode])
  (define b (new-text%-tab! "seam.txt" #:mode mode))
  (send b insert s)
  (send b clear-undos)
  (send b set-modified #f)
  (send b set-position 0)
  b)

;; ---- reading ---------------------------------------------------------------------------------

(test-case "length, substrings, the selection and lines numbered from 1"
  (define b (text-tab "one\ntwo\nthree"))
  (check-true (text-buffer? b))
  (check-equal? (buffer-length b) 13)
  (check-equal? (buffer-substring 4 7 b) "two")
  (check-equal? (buffer-line-count b) 3)
  (check-equal? (buffer-position->line 0 b) 1)
  (check-equal? (buffer-position->line 5 b) 2)
  (check-equal? (buffer-line-start 3 b) 8)
  (check-equal? (buffer-line-end 2 b) 7)
  (set-buffer-selection! 4 7 b)
  (check-equal? (call-with-values (lambda () (buffer-selection b)) list) '(4 7))
  (check-false (buffer-path b))
  (check-false (buffer-read-only-reason b)))

(test-case "out-of-range positions and lines are errors that name the function"
  (define b (text-tab "abc"))
  (check-exn #rx"buffer-substring" (lambda () (buffer-substring 2 9 b)))
  (check-exn #rx"buffer-line-start" (lambda () (buffer-line-start 5 b)))
  (check-exn exn:fail:contract? (lambda () (replace-range! -1 0 "x" b)))   ; the contract, blaming the caller
  (check-exn exn:fail:contract? (lambda () (make-marker 0 b #:side 'middle))))

;; ---- changing --------------------------------------------------------------------------------

(test-case "replace-range! is one undo step and says it was made"
  (define b (text-tab "Hello world"))
  (check-true (replace-range! 6 11 "there" b))
  (check-equal? (buffer-string b) "Hello there")
  (check-true (send b is-modified?))
  (send b undo)
  (check-equal? (buffer-string b) "Hello world" "one undo takes back the deletion and the insertion")
  (check-true (replace-range! 5 5 "," b))
  (check-equal? (buffer-string b) "Hello, world"))

(test-case "call-with-edit-group makes several edits one undo step"
  (define b (text-tab "a b c"))
  (call-with-edit-group (lambda () (replace-range! 0 1 "A" b) (replace-range! 4 5 "C" b)) b)
  (check-equal? (buffer-string b) "A b C")
  (send b undo)
  (check-equal? (buffer-string b) "a b c"))

(test-case "a refused edit returns #f and changes nothing"
  (define b (text-tab "fixed"))
  (send b set-read-only! "A test says so.")
  (check-equal? (buffer-read-only-reason b) "A test says so.")
  (check-false (replace-range! 0 5 "moved" b))
  (check-equal? (buffer-string b) "fixed")
  (send b set-read-only! #f)
  (send b lock #t)                                               ; derived text: locked, no reason
  (check-false (replace-range! 0 0 "x" b))
  (send b lock #f))

;; ---- which buffers, by capability ------------------------------------------------------------

(test-case "a tab whose document a model owns is refused, and asked by capability"
  (define b (text-tab "derived"))
  (check-true (document-supports? b 'text))
  (define model (new (class object% (super-new))))
  (check-false (document-supports? model 'text) "no document-capabilities method: no capabilities")
  (attach-document! b model)
  (check-false (text-buffer? b))
  (check-exn #rx"owned by a model" (lambda () (buffer-length b)))
  (detach-document! b)
  (check-true (text-buffer? b))
  (check-exn #rx"a buffer" (lambda () (buffer-length "not a buffer"))))

;; ---- the selection of any tab ----------------------------------------------------------------

(test-case "buffer-selection-or-false: a text tab gives its positions; a model-owned tab gives #f, no error"
  (define b (text-tab "one\ntwo\nthree"))
  (check-equal? (buffer-selection-or-false b) (cons 0 0))
  (set-buffer-selection! 4 7 b)
  (check-equal? (buffer-selection-or-false b) (cons 4 7))
  ;; the functions above refuse a tab a model owns; this one answers #f
  (attach-document! b (new (class object% (super-new))))
  (check-false (buffer-selection-or-false b))
  (check-exn exn:fail:contract? (lambda () (buffer-selection-start b)))
  (detach-document! b)
  (check-equal? (buffer-selection-or-false b) (cons 4 7))
  (check-false (buffer-selection-or-false "not a buffer"))
  (check-exn exn:fail:contract? (lambda () (buffer-selection-or-false))))

(test-case "buffer-selection-or-false on a real .docx tab and a real CSV tab: #f"
  (define dir (make-temporary-file "seam-~a" 'directory))
  (define docx (build-path dir "contract.docx"))
  (copy-file (build-path docx-corpus "pandoc-contract.docx") docx)
  (define csv (build-path dir "grid.csv"))
  (display-to-file "a,b\n1,2\n" csv)
  (define d (open-file! docx))
  (define c (open-file! csv))
  (check-false (text-buffer? d))
  (check-false (text-buffer? c))
  (check-false (buffer-selection-or-false d))
  (check-false (buffer-selection-or-false c))
  (kill-buffer! d)
  (kill-buffer! c)
  (delete-directory/files dir))

;; ---- markers ---------------------------------------------------------------------------------

(test-case "markers move with insertions and deletions, and honour their side"
  (define b (text-tab "0123456789"))
  (define m5 (make-marker 5 b))
  (define before (make-marker 3 b #:side 'before))
  (define after (make-marker 3 b #:side 'after))
  (replace-range! 3 3 "abc" b)                                   ; insert exactly at 3
  (check-equal? (marker-position before) 3)
  (check-equal? (marker-position after) 6)
  (check-equal? (marker-position m5) 8)
  (replace-range! 2 9 "" b)                                      ; delete around all three
  (check-equal? (map marker-position (list before after m5)) '(2 2 2))
  (check-eq? (marker-buffer m5) b)
  (check-eq? (marker-side after) 'after)
  (delete-marker! m5)
  (check-false (marker-position m5))
  (replace-range! 0 0 "zz" b)
  (check-false (marker-position m5) "a deleted marker stays deleted"))

(test-case "Undo and Redo move markers like any edit"
  (define b (text-tab "abcdef"))
  (define m (make-marker 4 b))
  (replace-range! 0 0 "XY" b)
  (check-equal? (marker-position m) 6)
  (send b undo)
  (check-equal? (marker-position m) 4)
  (send b redo)
  (check-equal? (marker-position m) 6))

(test-case "map-position: the rule every marker follows"
  ;; insertion of 3 at 5
  (check-equal? (map-position 4 'before 5 5 3) 4)
  (check-equal? (map-position 5 'before 5 5 3) 5)
  (check-equal? (map-position 5 'after 5 5 3) 8)
  (check-equal? (map-position 6 'before 5 5 3) 9)
  ;; deletion of 5..8
  (check-equal? (map-position 7 'after 5 8 0) 5)
  (check-equal? (map-position 8 'before 5 8 0) 5)
  (check-equal? (map-position 9 'before 5 8 0) 6)
  ;; a replacement of 5..8 by 2 characters
  (check-equal? (map-position 8 'before 5 8 2) 7)
  (check-equal? (map-position 10 'before 5 8 2) 9))

(test-case "random edits agree with a plain-string model, markers included"
  (define rng (vector->pseudo-random-generator (vector 1 2 3 4 5 6)))
  (define (rand n) (if (zero? n) 0 (random n rng)))
  (for ([run (in-range 20)])
    (define b (text-tab "The quick brown fox\njumps over\nthe lazy dog.\n"))
    (define model (buffer-string b))
    (define ms (for/list ([i (in-range 6)])
                 (define p (rand (add1 (string-length model))))
                 (define side (if (even? i) 'before 'after))
                 (list (make-marker p b #:side side) p side)))
    (for ([step (in-range 40)])
      (define n (string-length model))
      (define s (rand (add1 n)))
      (define e (min n (+ s (rand 6))))
      (define ins (list-ref '("" "x" "yz\n" "long insert") (rand 4)))
      (check-true (replace-range! s e ins b))
      ;; the model: text%'s primitives are a deletion then an insertion
      (set! ms (for/list ([m (in-list ms)])
                 (define p1 (map-position (cadr m) (caddr m) s e 0))
                 (list (car m) (map-position p1 (caddr m) s s (string-length ins)) (caddr m))))
      (set! model (string-append (substring model 0 s) ins (substring model e)))
      (check-equal? (buffer-string b) model (format "run ~a step ~a: text" run step))
      (for ([m (in-list ms)])
        (check-equal? (marker-position (car m)) (cadr m) (format "run ~a step ~a: marker" run step))))
    ;; then undo everything: the text comes back, and every marker stays inside it
    (let loop () (when (send b can-do-edit-operation? 'undo) (send b undo) (loop)))
    (check-equal? (buffer-string b) "The quick brown fox\njumps over\nthe lazy dog.\n")
    (for ([m (in-list ms)])
      (check-true (<= 0 (marker-position (car m)) (buffer-length b))))))

;; ---- a folded note (what Matters' finding M3 was about) --------------------------------------

(define fm "---\ntitle: My Note\nmatter: Old\n---")
(define note-source (string-append fm "\n# Heading\n\nBody one.\n\n# Second\n\nMore.\n"))
;; text%'s fold snips: a text% Markdown tab (the engine's folds keep the text whole by design:
;; tests/text-engine-f2-folds-test.rkt).
(define (folded-note)
  (define b (new-text%-tab! "fm.md" #:mode 'markdown-mode))
  (send b insert note-source)
  (set-markdown-view! b 'formatted)
  (send b clear-undos)
  (send b set-modified #f)
  (send b set-position 0)
  (set-current-buffer! b)
  (define fr (new frame% [label "fm"] [width 700] [height 500]))
  (new editor-canvas% [parent fr] [editor b])
  (send fr reflow-container)
  b)
(define (at b rx) (caar (regexp-match-positions rx (buffer-string b))))
(define (summary b) (let ([s (front-matter-snip-at b)]) (and s (list (send s get-state) (send s get-label)))))

(test-case "a closed front-matter block is in buffer-string and edits without opening"
  (define b (folded-note))
  (check-equal? (summary b) '(closed "▸ My Note") "the block opens closed")
  (check-equal? (buffer-string b) note-source "the folded block's text is there, not a placeholder")
  (define i (at b #rx"Old"))
  (check-true (replace-range! i (+ i 3) "New" b))
  (check-regexp-match #rx"matter: New" (buffer-string b))
  (check-equal? (car (summary b)) 'closed "the fold stays closed")
  (define t (at b #rx"My Note"))
  (replace-range! t (+ t 7) "Renamed" b)
  (check-equal? (summary b) '(closed "▸ Renamed") "and re-summarizes")
  (send b undo)
  (send b undo)
  (check-equal? (buffer-string b) note-source)
  (check-false (send b is-modified?))
  (check-false (send b can-do-edit-operation? 'undo)))

(test-case "folding and unfolding a section moves no marker; an edit inside a section fold opens it"
  (define b (folded-note))
  (define m (make-marker (at b #rx"More") b))
  (define where (marker-position m))
  (collapse-section! b (at b #rx"# Heading"))
  (check-equal? (length (fold-snips b)) 2)
  (check-equal? (marker-position m) where "a fold is not an edit")
  (expand-section! b (at b #rx"# Heading"))
  (check-equal? (marker-position m) where)
  (collapse-section! b (at b #rx"# Heading"))
  (define j (at b #rx"Body one"))
  (check-true (replace-range! j (+ j 8) "Body ONE" b))
  (check-regexp-match #rx"Body ONE" (buffer-string b))
  (check-equal? (length (fold-snips b)) 1 "the section opened; the front matter stayed folded")
  (check-equal? (marker-position m) where "the same length, so the marker after it did not move"))

;; ---- the Phase 0b functions ---------------------------------------------------------------------

(test-case "caret, selection, typing and line helpers work without a send"
  (define b (text-tab "one\ntwo\nthree"))
  (set-buffer-selection! 5 5 b)
  (check-equal? (list (buffer-selection-start b) (buffer-selection-end b)) '(5 5))
  (check-equal? (buffer-line-text 2 b) "two")
  (set-buffer-selection! 1 6 b)
  (let-values ([(a z) (buffer-selected-lines b)]) (check-equal? (list a z) '(1 2)))
  (set-buffer-selection! 0 4 b)
  (let-values ([(a z) (buffer-selected-lines b)])
    (check-equal? (list a z) '(1 1) "a selection ending at the start of a line does not count that line"))
  (goto-line! 3 b)
  (check-equal? (buffer-selection-start b) 8)
  (goto-line! 99 b)
  (check-equal? (buffer-selection-start b) 8 "clamped to the last line")
  (replace-selection! "X" b)
  (check-equal? (buffer-substring 8 9 b) "X")
  (check-equal? (buffer-selection-start b) 9 "the caret ends after the text")
  (insert-text "Y" b)
  (check-equal? (buffer-substring 8 10 b) "XY")
  (move-caret! 'left #f 'word b)
  (check-equal? (buffer-selection-start b) 8)
  (move-caret! 'right #t 'line b)
  (check-equal? (buffer-selection-end b) (buffer-length b) "extends to the end of the line")
  (delete-selection! b)
  (check-equal? (buffer-substring 0 (buffer-length b) b) "one\ntwo\n"
                "the rest of the line was deleted")
  (check-exn exn:fail:contract? (lambda () (buffer-line-text 0 b))))

(test-case "word wrap and whole-text replacement"
  (define b (text-tab "abc"))
  (set-buffer-word-wrap! #t b)
  (check-true (buffer-word-wrap? b))
  (set-buffer-word-wrap! #f b)
  (check-false (buffer-word-wrap? b))
  (set-buffer-text! "Help text" b)
  (check-equal? (buffer-substring 0 (buffer-length b) b) "Help text")
  (check-false (buffer-modified? b))
  (check-equal? (buffer-selection-start b) 0)
  (check-false (replace-range! 0 1 "h" b) "the page is read-only: the edit is refused"))

(test-case "the API's plain functions are under contracts too"
  (check-exn exn:fail:contract? (lambda () (run-command "not-a-symbol")))
  (check-exn exn:fail:contract? (lambda () (add-hook! 'text-edited 5)))
  (check-exn exn:fail:contract? (lambda () (set-font-size! "big")))
  (check-exn exn:fail:contract? (lambda () (eval-string 'x))))

;; ---- the hook table --------------------------------------------------------------------------

(test-case "every hook the core runs is in the table, and every entry is run somewhere"
  (define ran
    (remove-duplicates
     (for*/list ([p (in-directory core-dir)]
                 #:when (regexp-match? #rx"[.]rkt$" (path->string p))
                 #:unless (regexp-match? #rx"/compiled/" (path->string p))
                 [m (in-list (regexp-match* #px"\\(run-hook '([a-z!?-]+)" (file->string p) #:match-select cadr))])
       (string->symbol m))))
  (for ([h (in-list ran)])
    (check-not-false (memq h (hook-names)) (format "~a is run by the core but not in rackmac/hook-names.rkt" h)))
  (for ([h (in-list (hook-names))])
    (check-not-false (memq h ran) (format "~a is in the table but nothing runs it" h)))
  (check-true (hook-public? 'text-edited))
  (check-false (hook-public? 'paint-document))
  (check-regexp-match #rx"^\\(buffer start old-end new-length\\)" (hook-description 'text-edited))
  (check-false (hook-description 'no-such-hook)))
