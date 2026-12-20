#lang racket/base
;; The seam (docs/TEXT-ENGINE-DESIGN.md, Phase 0; rackmac/buffer-api.rkt): the buffer functions of
;; rackmac/api read and change text, keep one undo step, refuse what the document refuses, and move
;; markers through every edit, a random sequence checked against a plain-string model included; a
;; document is asked
;; by capability, not by class; and the table of core hooks matches every `run-hook` (and `run-launch-point!`) in rackmac/.
;;
;; The seam functions come from rackmac/api only. Tabs are the engine's (G2).
(require "no-front.rkt")   ; first: GUI tests must never take keyboard focus
(require "isolated-home.rkt")   ; second: before any ../rackmac module reads a setting
(require rackunit racket/class racket/gui/base racket/list racket/string racket/file racket/runtime-path
         (except-in "../rackmac/api.rkt" attach-document! detach-document!)
         "marker-model.rkt"
         (only-in "../rackmac/document.rkt" document-supports?)
         (only-in "../rackmac/text-engine/document.rkt" engine-document-of)
         (only-in "../rackmac/document-view.rkt" attach-document! detach-document!)
         (only-in "../rackmac/ext/markdown/md-engine-folds.rkt" state-front-matter)
         (only-in "../rackmac/ext/markdown/lang-markdown-engine.rkt")
         (only-in "../rackmac/frame.rkt" make-main-frame)
         "../rackmac/ext/base/commands.rkt" (only-in "engine-test-language.rkt" gap-test-case)
         "../rackmac/ext/tables/lang-table.rkt" "../rackmac/ext/word/lang-docx.rkt")   ; the model-owned tabs below
(require (only-in racket/path path-only)
         (only-in "../rackmac/hook-names.rkt" core-hooks)
         (only-in "../rackmac/owner.rkt" make-extension current-extension unload-extension!))

(define-runtime-path core-dir "../rackmac")
(define-runtime-path docx-corpus "../rackmac-docx/tests/corpus")
(define f (make-main-frame))

;; A tab with text in it: the app's own tabs are engine tabs (G2), so the seam reads and changes the engine.
(define (text-tab s #:mode [mode 'text-mode])
  (new-buffer! "seam.txt" #:mode mode #:text s))
(define (undo! b) (send (engine-document-of b) undo))
(define (redo! b) (send (engine-document-of b) redo))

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
  (undo! b)
  (check-equal? (buffer-string b) "Hello world" "one undo takes back the deletion and the insertion")
  (check-true (replace-range! 5 5 "," b))
  (check-equal? (buffer-string b) "Hello, world"))

(test-case "call-with-edit-group makes several edits one undo step"
  (define b (text-tab "a b c"))
  (call-with-edit-group (lambda () (replace-range! 0 1 "A" b) (replace-range! 4 5 "C" b)) b)
  (check-equal? (buffer-string b) "A b C")
  (undo! b)
  (check-equal? (buffer-string b) "a b c"))

(test-case "a refused edit returns #f and changes nothing"
  (define b (text-tab "fixed"))
  (send b set-read-only! "A test says so.")
  (check-equal? (buffer-read-only-reason b) "A test says so.")
  (check-false (replace-range! 0 5 "moved" b))
  (check-equal? (buffer-string b) "fixed")
  (send b set-read-only! #f)
  (check-true (replace-range! 0 0 "x" b) "and edits again once the reason is cleared"))

;; ---- which buffers, by capability ------------------------------------------------------------

(test-case "a tab whose document a model owns is refused, and asked by capability"
  (define b (text-tab "derived"))
  (check-true (document-supports? (buffer-document b) 'text) "the tab's engine document is text")
  (define model (new (class object% (super-new))))
  (check-false (document-supports? model 'text) "no document-capabilities method: no capabilities")
  (attach-document! b model)
  (check-false (text-buffer? b))
  (check-exn #rx"owned by a model" (lambda () (buffer-length b)))
  (check-exn #rx"a buffer" (lambda () (buffer-length "not a buffer"))))

;; GAP: detach-document! on an engine tab leaves the tab on its own empty, locked text%, not on the
;; engine document it had before attach. `(text-buffer? b)` would pass on that leftover text%, so the
;; case states what must hold and does not run.
(gap-test-case "detaching a model from an engine tab gives back the tab's engine text"
  "detach-document! leaves the tab on its empty text%, not its engine document"
  (define b (text-tab "derived"))
  (attach-document! b (new (class object% (super-new))))
  (detach-document! b)
  (check-true (text-buffer? b))
  (check-equal? (buffer-string b) "derived" "the engine text, not the leftover text%"))

;; ---- a folded note ---------------------------------------------------------------------------
;; What Matters' finding M3 was about: a closed front matter edited through the seam. The engine's
;; folds keep the text whole, so the seam sees and edits all of it (tests/text-engine-f2-folds-test.rkt
;; has the other fold cases).
(define fm-text "---\ntitle: My Note\ntags: [alpha]\n---")
(define (folded-note! text)
  (define p (make-temporary-file "seam-fm-~a.md"))
  (display-to-file text p #:exists 'truncate)
  (define b (open-file! p))
  (set-current-buffer! b)
  b)
(define (fm-of b) (state-front-matter (send (engine-document-of b) get-state)))

(test-case "a closed front matter is read whole through the seam, and reading is not an edit"
  (define b (folded-note! (string-append fm-text "\n# Heading\n")))
  (check-equal? (car (fm-of b)) 'closed)
  (check-equal? (buffer-substring 0 (string-length fm-text) b) fm-text)
  (check-false (buffer-modified? b)))

(test-case "an edit inside a closed front matter keeps it closed and re-summarises it"
  (define b (folded-note! (string-append fm-text "\n# Heading\n")))
  (check-true (replace-range! 18 18 " Two" b))
  (check-equal? (car (fm-of b)) 'closed "still closed")
  (check-equal? (caddr (fm-of b)) "▸ My Note Two · alpha" "with the new summary"))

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
  (check-false (buffer-selection-or-false "not a buffer"))
  (check-exn exn:fail:contract? (lambda () (buffer-selection-or-false))))

;; GAP: after detach-document! the engine tab's selection is not given back (the tab is on its own text%).
(gap-test-case "buffer-selection-or-false after detach gives the engine selection again"
  "detach-document! leaves the tab on its empty text%, so the (4 . 7) selection is lost"
  (define b (text-tab "one\ntwo\nthree"))
  (set-buffer-selection! 4 7 b)
  (attach-document! b (new (class object% (super-new))))
  (detach-document! b)
  (check-equal? (buffer-selection-or-false b) (cons 4 7)))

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
  (undo! b)
  (check-equal? (marker-position m) 4)
  (redo! b)
  (check-equal? (marker-position m) 6))

(test-case "the marker model: the rule every marker follows"
  ;; insertion of 3 at 5
  (check-equal? (marker-model-position 4 'before 5 5 3) 4)
  (check-equal? (marker-model-position 5 'before 5 5 3) 5)
  (check-equal? (marker-model-position 5 'after 5 5 3) 8)
  (check-equal? (marker-model-position 6 'before 5 5 3) 9)
  ;; deletion of 5..8
  (check-equal? (marker-model-position 7 'after 5 8 0) 5)
  (check-equal? (marker-model-position 8 'before 5 8 0) 5)
  (check-equal? (marker-model-position 9 'before 5 8 0) 6)
  ;; a replacement of 5..8 by 2 characters
  (check-equal? (marker-model-position 8 'before 5 8 2) 7)
  (check-equal? (marker-model-position 10 'before 5 8 2) 9))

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
      ;; the model: a replacement is a deletion then an insertion
      (set! ms (for/list ([m (in-list ms)])
                 (define p1 (marker-model-position (cadr m) (caddr m) s e 0))
                 (list (car m) (marker-model-position p1 (caddr m) s s (string-length ins)) (caddr m))))
      (set! model (string-append (substring model 0 s) ins (substring model e)))
      (check-equal? (buffer-string b) model (format "run ~a step ~a: text" run step))
      (for ([m (in-list ms)])
        (check-equal? (marker-position (car m)) (cadr m) (format "run ~a step ~a: marker" run step))))
    ;; then undo everything: the text comes back, and every marker stays inside it
    (let loop () (when (send (engine-document-of b) can-undo?) (undo! b) (loop)))
    (check-equal? (buffer-string b) "The quick brown fox\njumps over\nthe lazy dog.\n")
    (for ([m (in-list ms)])
      (check-true (<= 0 (marker-position (car m)) (buffer-length b))))))

;; ---- a folded note ---------------------------------------------------------------------------
;; What Matters' finding M3 was about (a folded front matter or section edited through the seam
;; without opening) was the fold snips of the editor before the engine. The engine's folds keep the text whole by design
;; (the text is never swapped for a placeholder), so there is nothing to open: tests/text-engine-f2-folds-test.rkt.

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
  (check-exn exn:fail:contract? (lambda () (add-hook! 'text-changed 5)))
  (check-exn exn:fail:contract? (lambda () (set-font-size! "big")))
  (check-exn exn:fail:contract? (lambda () (eval-string 'x))))

;; ---- the hook table --------------------------------------------------------------------------

(define (rkt-files dir)
  (for/list ([p (in-directory dir)]
             #:when (regexp-match? #rx"[.]rkt$" (path->string p))
             #:unless (regexp-match? #rx"/compiled/" (path->string p)))
    p))
(define (hooks-run-in files)
  (remove-duplicates
   (for*/list ([p (in-list files)]
               [m (in-list (regexp-match* #px"\\(run-(?:hook|launch-point!) '([a-z!?-]+)" (file->string p) #:match-select cadr))])
     (string->symbol m))))
(define (hooks-declared-in files)
  (remove-duplicates
   (for*/list ([p (in-list files)]
               [m (in-list (regexp-match* #px"\\(declare-hook! '([a-z!?-]+)" (file->string p) #:match-select cadr))])
     (string->symbol m))))
(define core-hook-names (map car core-hooks))
(define ext-dir (build-path core-dir "ext"))
(define ext-folders   ; each built-in's folder, or its single file
  (for/list ([p (in-list (directory-list ext-dir #:build? #t))]
             #:unless (regexp-match? #rx"/compiled$" (path->string p)))
    (if (directory-exists? p) (rkt-files p) (list p))))

(test-case "every hook the core runs is in the core's table, and every entry is run somewhere"
  (define core-files (filter (lambda (p) (not (regexp-match? #rx"/ext/" (path->string p)))) (rkt-files core-dir)))
  (define ran-by-core (hooks-run-in core-files))
  (define ran-anywhere (hooks-run-in (rkt-files core-dir)))
  (for ([h (in-list ran-by-core)])
    (check-not-false (memq h core-hook-names) (format "~a is run by the core but not in rackmac/hook-names.rkt" h)))
  (for ([h (in-list core-hook-names)])
    (check-not-false (memq h ran-anywhere) (format "~a is in the table but nothing runs it" h)))
  (check-true (hook-public? 'text-changed))
  (check-false (hook-public? 'text-edited) "gone with text% (wave 3, K): the engine carries positions through its change sets")
  (check-false (hook-public? 'document-attached))
  (check-false (memq 'paint-document (hook-names)) "text%'s paint hooks went with it (wave 3, K)")
  (check-regexp-match #rx"^\\(buffer\\)" (hook-description 'text-changed))
  (check-false (hook-description 'no-such-hook)))

(test-case "hardening item 2: each built-in declares the hooks only it runs, and runs each hook it declares"
  (for ([files (in-list ext-folders)])
    (define ran (hooks-run-in files))
    (define declared (hooks-declared-in files))
    (for ([h (in-list ran)] #:unless (memq h core-hook-names))
      (check-not-false (memq h declared)
                       (format "~a is run in ~a but neither in the core's table nor declared there with declare-hook!"
                               h (path-only (car files)))))
    (for ([h (in-list declared)])
      (check-not-false (memq h ran) (format "~a is declared in ~a but nothing there runs it" h (path-only (car files)))))))

(test-case "hardening item 2: a declared hook is in the table while its extension is loaded, and gone after"
  (define e (make-extension "hook-declaring-test"))
  (parameterize ([current-extension e])
    (declare-hook! 'seam-test-hook '(buffer) "a hook a test extension runs" #:public? #f))
  (check-not-false (memq 'seam-test-hook (hook-names)))
  (check-equal? (hook-description 'seam-test-hook) "(buffer): a hook a test extension runs")
  (check-false (hook-public? 'seam-test-hook))
  (check-equal? (hook-owner 'seam-test-hook) "hook-declaring-test")
  (check-equal? (hook-owner 'text-changed) "the core")
  (unload-extension! e)
  (check-false (memq 'seam-test-hook (hook-names)))
  (check-false (hook-owner 'seam-test-hook))
  (check-exn exn:fail:contract? (lambda () (declare-hook! 'text-changed '() "a core hook")))
  (check-exn exn:fail:contract? (lambda () (declare-hook! "not a symbol" '() "x"))))
