#lang racket/base
;; The text engine in the extension API (docs/TEXT-ENGINE-DESIGN.md §8 Phase 3, plan item 6; #544):
;; markers, decorations and document providers in rackmac/api. The example extensions under
;; docs/examples/ are loaded the way Rackmac loads any extension (eval.rkt's load-extension!, through
;; the public `rackmac/api` collection), and every body that reads or edits text runs twice, on a
;; plain-text file opened with the `text-engine-plain-text` preference off (text%) and on (the new
;; engine): the same calls give the same results, so an extension never asks which engine it is on.
;; Also the Library in rackmac/api (PLATFORM-DESIGN §3 G3): the read-only index queries over a small
;; Library, their contracts, and new-note!.
(require "no-front.rkt")   ; first: GUI tests must never take keyboard focus
(require "isolated-home.rkt")
(require rackunit racket/class racket/file racket/list racket/runtime-path racket/gui/base
         (except-in "../rackmac/api.rkt" setting-set!) (only-in "../rackmac/settings.rkt" setting-set!)
         (only-in "../rackmac/editor.rkt" current-document reload-buffer! new-text%-tab!)
         (only-in "../rackmac/eval.rkt" load-extension!)
         (only-in "../rackmac/owner.rkt" unload-extension!)
         "../rackmac/commands.rkt"
         (only-in "../rackmac/command.rkt" command-checked?)
         (only-in "../rackmac/status.rkt" status-segments status-segment-thunk status-segment-name)
         (only-in "../rackmac/hook.rkt" error-reporter)
         (only-in "../rackmac/library/index.rkt" enable-library-index! disable-library-index! library-index-wait!)
         (only-in "../rackmac/frame.rkt" make-main-frame main-document-view main-frame menu-item-for)
         (only-in "../rackmac/mode.rkt" mode-document-kind)
         (only-in "../rackmac/document-kind.rkt" kind-signature)
         (only-in "../rackmac/lang-markdown-engine.rkt")   ; registers the setting text-engine-markdown
         (only-in "../rackmac/lang-docx.rkt")   ; the Word document Language, for the outline of a .docx
         (only-in "../rackmac/lang-docling.rkt") ; and Docling's, for the outline of a Docling page
         (only-in "../rackmac/ui/panel-view.rkt" panel-view%)
         (only-in "../rackmac/ui/tokens.rkt" token token-hex)
         "../rackmac/lang-plain-text.rkt"
         "../rackmac/extension-marks.rkt"
         "../rackmac/text-engine/document.rkt" "../rackmac/text-engine/view.rkt" "../rackmac/text-engine/ext-marks.rkt"
         (only-in "../rackmac-text/main.rkt" make-transaction apply-transaction make-editor-state state-decorations-in decoration-spec)
         (only-in "../rackmac/headings.rkt" document-headings buffer-headings doc-heading-level doc-heading-start doc-heading-end doc-heading-text)
         (only-in "../rackmac/md-style.rkt" markdown-parser-document)
         (only-in "../rackmac/md-view.rkt" set-markdown-view!)
         "ui-harness.rkt")

;; `rackmac/api` must be this very module, as it is for an extension Rackmac loads (tests/init-test.rkt).
(define-runtime-path root "..")
(current-library-collection-paths (cons root (current-library-collection-paths)))
(define-runtime-path bookmark-example "../docs/examples/bookmark-and-highlights.rkt")
(define-runtime-path kv-example "../docs/examples/key-value-document.rkt")
(define-runtime-path docx-corpus "../rackmac-docx/tests/corpus")
(define-runtime-path docling-fixtures "data/docling")

(define f (make-main-frame))                ; hidden: show is never called
(define (pump [n 3]) (for ([i n]) (sleep/yield 0.01)))
(define dir (make-temporary-file "ext-api-~a" 'directory))
(define counter 0)
(define (engine-on! on?) (setting-set! 'text-engine-plain-text on? #:save? #f))

(define (write-file! name s)
  (define p (build-path dir name))
  (call-with-output-file p (lambda (o) (write-string s o)) #:exists 'truncate)
  p)
;; A tab holding s, opened from a file, in the engine named: 'engine or 'text%.
(define (tab s engine)
  (set! counter (add1 counter))
  (define p (write-file! (format "ext-~a.txt" counter) s))
  (engine-on! (eq? engine 'engine))
  (define b (open-file! p))
  (set-current-buffer! b)
  (engine-on! #f)
  (check-equal? (and (engine-document-of b) #t) (eq? engine 'engine) "the tab is in the engine asked for")
  b)
(define (text b) (buffer-substring 0 (buffer-length b) b))
(define (doc b) (buffer-document b))
(define (undo! b) (send (doc b) undo))
(define (type! b pos str) (replace-range! pos pos str b))
(define (close! b) (send (doc b) set-modified #f) (kill-buffer! b))
(define (can-undo? b)
  (define d (doc b))
  (if (is-a? d engine-document%) (send d can-undo?) (send b can-do-edit-operation? 'undo)))

(define-syntax-rule (both name (engine-id) body ...)
  (for ([engine-id (in-list '(text% engine))])
    (test-case (format "~a (~a)" name engine-id) body ...)))

(define bookmark-ext (load-extension! bookmark-example))
(define kv-ext (load-extension! kv-example))
(test-case "the examples load as extensions do, through rackmac/api alone"
  (check-not-false bookmark-ext)
  (check-not-false kv-ext)
  (for ([c '(example-set-bookmark example-go-to-bookmark example-highlight-selection example-clear-highlights)])
    (check-not-false (find-command c) (format "~a is a command" c))))

;; ---- the bookmark: a marker -------------------------------------------------------------------

(both "the bookmark follows edits before it, and Go to Bookmark comes back to it" (engine)
  (define b (tab "Alpha line.\nBravo line.\nCharlie line.\n" engine))
  (set-buffer-selection! 14 14 b)                 ; in "Bravo"
  (run-command 'example-set-bookmark)
  (check-equal? (buffer-decorations 'example-bookmark-line b) '((12 . 23)) "the bookmarked line is washed")
  (type! b 0 "New first line.\n")                 ; 16 characters before it
  (type! b 30 "!")                                 ; typed exactly at the bookmark (14 + 16): it stays before
  (replace-range! 40 42 "" b)                      ; a deletion after it does not move it
  (set-buffer-selection! 0 0 b)
  (check-true (command-enabled? (find-command 'example-go-to-bookmark)))
  (run-command 'example-go-to-bookmark)
  (check-equal? (call-with-values (lambda () (buffer-selection b)) list) '(30 30))
  (check-equal? (buffer-substring 30 32 b) "!a")
  (close! b))

(both "a marker's side, a deletion around it, and dropping it" (engine)
  (define b (tab "0123456789" engine))
  (define before (make-marker 5 b))
  (define after (make-marker 5 b #:side 'after))
  (type! b 5 "xy")
  (check-equal? (list (marker-position before) (marker-position after)) '(5 7))
  (replace-range! 3 9 "" b)                        ; deletes around both
  (check-equal? (list (marker-position before) (marker-position after)) '(3 3))
  (undo! b)
  (check-true (<= 0 (marker-position before) (buffer-length b)) "undo keeps it inside the text")
  (delete-marker! before)
  (check-false (marker-position before))
  (check-eq? (marker-buffer after) b)
  (check-eq? (marker-side after) 'after)
  (close! b))

;; ---- decorations ------------------------------------------------------------------------------

(both "Highlight Selection Everywhere sets a decoration set; Clear Highlights takes it away" (engine)
  (define b (tab "the cat and the other cat and a cat" engine))
  (set-buffer-selection! 4 7 b)
  (run-command 'example-highlight-selection)
  (check-equal? (buffer-decorations 'example-highlights b) '((4 . 7) (22 . 25) (32 . 35)))
  (check-equal? (buffer-decoration-style 'example-highlights b)
                (decoration-style #:background 'match #:underline 'line #:color 'accent)
                "the style it was registered with")
  (check-equal? (buffer-decoration-names b) '(example-highlights))
  (check-false (send b is-modified?) "setting decorations is not an edit")
  (check-false (can-undo? b) "and makes no undo step")
  (run-command 'example-clear-highlights)
  (check-equal? (buffer-decorations 'example-highlights b) '())
  (check-equal? (buffer-decoration-names b) '())
  (close! b))

(both "decorations map through edits by the rules of a mark" (engine)
  (define b (tab "aaa bbb ccc ddd" engine))
  (set-buffer-decorations! 'm '((4 . 7) (8 . 11) (12 . 15)) b #:style 'match)
  (type! b 4 "X")                                  ; at bbb's start: outside it, moves it on
  (check-equal? (buffer-decorations 'm b) '((5 . 8) (9 . 12) (13 . 16)))
  (type! b 8 "Y")                                  ; at bbb's end: outside it
  (check-equal? (buffer-decorations 'm b) '((5 . 8) (10 . 13) (14 . 17)))
  (type! b 11 "Z")                                 ; inside ccc: it grows
  (check-equal? (buffer-decorations 'm b) '((5 . 8) (10 . 14) (15 . 18)))
  (replace-range! 10 14 "" b)                      ; all of c-Z-cc deleted: dropped
  (check-equal? (buffer-decorations 'm b) '((5 . 8) (11 . 14)))
  (replace-range! 12 13 "" b)                      ; part of ddd: it shrinks
  (check-equal? (buffer-decorations 'm b) '((5 . 8) (11 . 13)))
  (check-equal? (text b) "aaa XbbbY  dd")
  (undo! b)                                        ; undo does not bring a dropped range back, but maps the rest
  (check-equal? (buffer-decorations 'm b) '((5 . 8) (11 . 14)))
  (close! b))

(both "replacements, groups and typing over a selection map the same on both engines" (engine)
  ;; each step: a fresh tab "aaa bbb ccc" with bbb (4 . 7) marked, an edit, the ranges after it, and after Undo
  (define (run edit)
    (define b (tab "aaa bbb ccc" engine))
    (set-buffer-decorations! 'r '((4 . 7)) b)
    (edit b)
    (define after (buffer-decorations 'r b))
    (undo! b)
    (define undone (buffer-decorations 'r b))
    (close! b)
    (list after undone))
  (define results
    (for/list ([edit (list (lambda (b) (replace-range! 4 7 "XYZW" b))          ; exactly over it
                           (lambda (b) (replace-range! 2 5 "QQ" b))            ; over its start
                           (lambda (b) (replace-range! 6 9 "QQ" b))            ; over its end
                           (lambda (b) (replace-range! 7 8 "--" b))            ; starting at its end
                           (lambda (b) (replace-range! 3 4 "--" b))            ; ending at its start
                           (lambda (b) (call-with-edit-group                   ; a group: delete, then type at its edge
                                        (lambda () (replace-range! 3 4 "" b) (type! b 3 "+")) b))
                           (lambda (b) (set-buffer-selection! 4 7 b) (insert-text "new" b)))]) ; typing over it
      (run edit)))
  ;; text% sees a replacement as a deletion and then an insertion; the engine, one change set
  (check-equal? results
                '((() ())                     ; the mark's text was all replaced: dropped, and Undo does not bring it back
                  (((4 . 6)) ((5 . 7)))
                  (((4 . 6)) ((4 . 6)))
                  (((4 . 7)) ((4 . 7)))
                  (((5 . 8)) ((4 . 7)))
                  (((4 . 7)) ((4 . 7)))
                  (() ()))))

(both "a set made inside an edit group is kept through the group's later edits, and the group's undo" (engine)
  (define b (tab "one two three" engine))
  (call-with-edit-group
   (lambda ()
     (type! b 0 ">> ")                             ; "one" now at 3..6, "two" at 7..10
     (set-buffer-decorations! 'g '((7 . 10)) b)
     (check-equal? (buffer-decorations 'g b) '((7 . 10)) "read inside the group")
     (type! b 0 "# "))                             ; after the set: moves it on
   b)
  (check-equal? (text b) "# >> one two three")
  (check-equal? (buffer-decorations 'g b) '((9 . 12)))
  (check-equal? (buffer-substring 9 12 b) "two")
  (undo! b)                                        ; the group is one step; the mark maps back with it
  (check-equal? (text b) "one two three")
  (check-equal? (buffer-decorations 'g b) '((4 . 7)))
  (close! b))

(both "sets are separate by name; setting again replaces; empty ranges make no mark" (engine)
  (define b (tab "abcdefghij" engine))
  (set-buffer-decorations! 'one '((0 . 2)) b)
  (set-buffer-decorations! 'two '((5 . 9) (3 . 3)) b #:style (decoration-style #:underline 'wavy #:color 'error))
  (check-equal? (buffer-decorations 'one b) '((0 . 2)))
  (check-equal? (buffer-decorations 'two b) '((5 . 9)))
  (check-equal? (buffer-decoration-names b) '(one two))
  (set-buffer-decorations! 'one '((6 . 8) (1 . 3)) b)
  (check-equal? (buffer-decorations 'one b) '((1 . 3) (6 . 8)) "replaced, and sorted")
  (check-equal? (buffer-decoration-style 'one b) (decoration-style) "a wash in line-highlight by default")
  (check-equal? (buffer-decoration-style 'two b) (hasheq 'kind 'extension 'underline 'wavy 'color 'error))
  (check-false (buffer-decoration-style 'none b))
  (check-equal? (buffer-decorations 'none b) '())
  (clear-buffer-decorations! 'none b)              ; no such set: nothing
  (clear-buffer-decorations! 'two b)
  (check-equal? (buffer-decoration-names b) '(one))
  (close! b))

(both "wrong arguments are reported against the caller" (engine)
  (define b (tab "short" engine))
  (check-exn exn:fail:contract? (lambda () (set-buffer-decorations! 'x '((2 . 99)) b)))
  (check-exn exn:fail:contract? (lambda () (set-buffer-decorations! 'x '((4 . 2)) b)))
  (check-exn exn:fail:contract? (lambda () (set-buffer-decorations! "x" '() b)))
  (check-exn exn:fail:contract? (lambda () (set-buffer-decorations! 'x '() b #:style (hasheq 'background 'match))))
  (check-exn exn:fail:contract? (lambda () (decoration-style #:underline 'dotted)))
  (check-equal? (buffer-decoration-names b) '() "nothing was set")
  (close! b))

(both "replacing the whole text (a reload) drops every range" (engine)
  (define b (tab "keep these words" engine))
  (set-buffer-decorations! 'r '((0 . 4) (5 . 10)) b)
  (reload-buffer! b)
  (pump)
  (check-equal? (text b) "keep these words")
  (check-equal? (buffer-decorations 'r b) '())
  (close! b))

(test-case "decorations refuse a tab that is not text"
  (define b (open-file! (write-file! "refuse.kv" "a = 1\n")))
  (check-false (text-buffer? b))
  (check-exn exn:fail:contract? (lambda () (set-buffer-decorations! 'x '() b)))
  (check-exn exn:fail:contract? (lambda () (buffer-decorations 'x b)))
  (close! b))

;; ---- drawn ------------------------------------------------------------------------------------

;; text%: the tab's own paint hooks draw a set's wash under the text and its underline over it.
(test-case "on a text% tab a set is drawn: its wash and its underline"
  (with-appearance 'light
    (lambda ()
      (define b (new-text%-tab! "ext-marks-paint"))
      (send b insert "cat cat cat")
      (send b set-modified #f)
      (new editor-canvas% [parent (new frame% [label "ext-marks"])] [editor b])   ; never shown
      (send b set-max-width 400)
      (define (render) (render-bitmap 440 80 (lambda (dc) (send b print-to-dc dc 1)) #:background (token 'surface)))
      (check-false (hash-has-key? (bitmap-colors (render)) (token-hex 'match)) "nothing set: no wash")
      (set-buffer-decorations! 'p '((4 . 7)) b #:style (decoration-style #:background 'match #:underline 'line #:color 'accent))
      (define bm (render))
      (check-true (hash-has-key? (bitmap-colors bm) (token-hex 'match)) "the wash")
      (check-true (hash-has-key? (bitmap-colors bm) (token-hex 'accent)) "the underline")
      (check-false (send b is-modified?) "drawing is never an edit")
      (clear-buffer-decorations! 'p b)
      (check-false (hash-has-key? (bitmap-colors (render)) (token-hex 'match)) "cleared")
      (send b set-modified #f)
      (kill-buffer! b))))

(test-case "paint-underline! draws a straight or a wavy line under each rectangle, and only there"
  (for ([kind '(line wavy)])
    (define bm (render-bitmap 60 20 (lambda (dc) (paint-underline! dc (list (list 5 2 40 12)) (token 'error) kind))
                              #:background (token 'surface)))
    (check-true (hash-has-key? (bitmap-colors bm) (token-hex 'error)) (format "~a: drawn" kind))
    (check-equal? (bitmap-pixel-hex bm 50 5) (token-hex 'surface) (format "~a: nothing past the rectangle" kind))))

;; The engine: the set is the state's extension-marks field, whose provider the view draws.
(define (pixels img)
  (define s (send img get-backing-scale))
  (define pw (inexact->exact (ceiling (* s (send img get-width)))))
  (define ph (inexact->exact (ceiling (* s (send img get-height)))))
  (define buf (make-bytes (* 4 pw ph)))
  (send img get-argb-pixels 0 0 pw ph buf #f #f #:unscaled? #t)
  buf)

(test-case "in the engine a set is `mark` decorations in the state, and the view draws them"
  (define frame (new frame% [label "ext-marks"]))
  (define d (make-shared-doc (make-engine-state "The cat sat on the mat.\n")))
  (define v (new text-view% [parent frame] [doc d] [prose? #t] [fixed-size (cons 500 120)]))
  (define plain (pixels (send v render-frame 500 120 1.0)))
  (define style (decoration-style #:background 'line-highlight))
  (doc-dispatch! d (make-transaction (shared-doc-state d) #:effects (list (ext-marks-set-effect 'e '((4 . 7)) style))))
  (define ms (state-decorations-in (shared-doc-state d) 0 24))
  (check-equal? (map decoration-spec ms) (list style) "the mark's spec is the set's style, not Find's 'match")
  (check-not-equal? (pixels (send v render-frame 500 120 1.0)) plain "the view draws it")
  (doc-dispatch! d (make-transaction (shared-doc-state d) #:effects (list (ext-marks-clear-effect 'e))))
  (check-equal? (pixels (send v render-frame 500 120 1.0)) plain "cleared, the frame is as before"))

;; #544 and #545 together: the engine's view (text-engine/mark-style.rkt) reads an extension's style as
;; it is, so an underline is drawn as an underline in its colour, never as Find's wash.
(test-case "in the engine an extension's underline is drawn in its colour, with no Find wash"
  (with-appearance 'light
    (lambda ()
      (define frame (new frame% [label "ext-marks-underline"]))
      (define d (make-shared-doc (make-engine-state "The cat sat on the mat.\n")))
      (define v (new text-view% [parent frame] [doc d] [prose? #t] [fixed-size (cons 500 120)]))
      (define (colors) (bitmap-colors (send v render-frame 500 120 1.0)))
      (check-false (hash-has-key? (colors) (token-hex 'error)) "nothing set: no underline colour")
      (doc-dispatch! d (make-transaction (shared-doc-state d)
                                         #:effects (list (ext-marks-set-effect 'u '((4 . 7))
                                                                               (decoration-style #:underline 'line #:color 'error)))))
      (define cs (colors))
      (check-true (hash-has-key? cs (token-hex 'error)) "the underline, in the set's colour")
      (check-false (hash-has-key? cs (token-hex 'match)) "not drawn as Find's wash"))))

(test-case "two sets and Find's marks are all given to the view"
  (define s0 (make-engine-state "abcdefghij"))
  (define s1 (apply-transaction s0 (make-transaction s0 #:effects (list (ext-marks-set-effect 'a '((0 . 2)) (decoration-style))
                                          (ext-marks-set-effect 'b '((5 . 7)) (decoration-style #:underline 'wavy))))))
  (check-equal? (length (state-decorations-in s1 0 10)) 2)
  (check-equal? (state-ext-mark-names s1) '(a b))
  (check-false (ext-marks-carry (make-editor-state "x")) "a state without the field carries nothing"))

;; ---- document providers ---------------------------------------------------------------------------

(test-case "a provider written only against rackmac/api: opens, shows its view, saves byte for byte"
  (define p (write-file! "settings.kv" "name = Rackmac\n  # not a pair\ncolour=green\n"))
  (define b (open-file! p))
  (set-current-buffer! b)
  (pump)
  (define d (current-document))
  (check-true (is-a? d basic-document%))
  (check-eq? (basic-document-of b) d)
  (check-true (is-a? d document-view<%>))
  (check-eq? (send b get-mode) 'kv-mode)
  (check-equal? (send d document-text) "name\tRackmac\ncolour\tgreen" "the rows, as text")
  (check-equal? (send b last-position) 0 "the tab holds no copy")
  (check-true (send b is-locked?))
  (check-true (is-a? (main-document-view) panel-view%) "the window shows its described view")
  (check-eq? (send d current-view) (main-document-view))
  (check-equal? (send (send (main-document-view) get-list) row-count) 2)
  (check-false (send b is-modified?))
  (check-false (send d can-do-edit-operation? 'paste))
  (check-true (send d can-do-edit-operation? 'copy))
  ;; the chrome over it: every command's state and every status segment, nothing raised or reported
  (define errors '())
  (parameterize ([error-reporter (lambda (who e) (set! errors (cons (list who (if (exn? e) (exn-message e) e)) errors)))])
    (for ([c (in-list (all-commands))])
      (command-enabled? c)
      (command-checked? c))
    (for ([sg (in-list (status-segments))])
      (with-handlers ([exn:fail? (lambda (e) (set! errors (cons (list (status-segment-name sg) (exn-message e)) errors)))])
        ((status-segment-thunk sg))))
    (run-hook 'current-buffer-changed b)
    (pump))
  (check-equal? errors '() "nothing raised or was reported")
  ;; unchanged, Save writes the file exactly as it was read
  (check-true (save-buffer! b))
  (check-equal? (file->string p) "name = Rackmac\n  # not a pair\ncolour=green\n")
  ;; its action changes the model: modified, the view redrawn, and Save writes the model
  (send (main-document-view) run-action-named! "Sort by Key")
  (check-true (send b is-modified?))
  (check-equal? (send d edit-version) 1)
  (check-equal? (send d document-text) "colour\tgreen\nname\tRackmac")
  (check-true (save-buffer! b))
  (pump)
  (check-false (send b is-modified?) "saved")
  (check-equal? (file->string p) "colour = green\nname = Rackmac\n")
  ;; a tab switch and back keeps the same view; closing releases it
  (define other (tab "other" 'text%))
  (pump)
  (set-current-buffer! b)
  (pump)
  (check-eq? (main-document-view) (send d current-view))
  (close! other)
  (kill-buffer! b)
  (pump)
  (check-false (send d current-view) "released when the tab closed"))

(test-case "a provider's tab that leaves its Language keeps the file's text"
  (define p (write-file! "leave.kv" "b = 2\na = 1\n"))
  (define b (open-file! p))
  (set-current-buffer! b)
  (pump)
  (define d (current-document))
  (send d sort-by-key!)                            ; a change not yet saved
  (send b set-mode! 'text-mode)                    ; as choosing Plain Text does
  (pump)
  (check-false (basic-document-of b) "the document went")
  (check-equal? (send b get-text) "a = 1\nb = 2\n" "the tab holds the file as the codec writes it")
  (check-false (send b is-locked?) "and can be typed in")
  (check-true (send b is-modified?) "still unsaved")
  (check-false (send d current-view) "its view was released")
  (check-true (save-buffer! b))
  (check-equal? (file->string p) "a = 1\nb = 2\n")
  (kill-buffer! b))

(test-case "basic-document%'s defaults: nothing to edit, a version, a read-only reason"
  (define b (new-buffer! "basic"))
  (define d (new basic-document% [tab b] [read-only "Shown for reading."]))
  (check-equal? (send d document-text) "")
  (check-equal? (list (send d get-start-position) (send d get-end-position)) '(0 0))
  (check-false (send d find-string "x"))
  (check-equal? (send d edit-version) 0)
  (check-equal? (send d read-only-reason) "Shown for reading.")
  (check-not-false (send d typing-refusal))
  (send d changed!)
  (check-equal? (send d edit-version) 1)
  (check-true (send d is-modified?))
  (send d set-modified #f)
  (check-false (send d is-modified?))
  (check-true (send b is-locked?) "the tab's own text is locked")
  (send b set-modified #f)
  (kill-buffer! b))

(test-case "the provider names are exported with contracts"
  (check-true (codec? (codec (lambda (b bs) (void)) (lambda (b) #""))))
  (check-exn exn:fail:contract? (lambda () (codec (lambda (b) (void)) (lambda (b) #""))))
  (check-exn exn:fail:contract? (lambda () (attach-document! (new-buffer! "x") 'not-a-document)))
  (check-true (interface? document<%>))
  (check-true (interface? document-view<%>)))

;; ---- a document's structure (TEXT-ENGINE-DESIGN §4.5, §7; S3, #559) ----------------------------------
;; The same queries, the same shapes, on either engine. Nodes are the provider's own values, so the
;; tests compare them by kind and range.

;; A node as (kind (from . to) children...), the whole tree below it.
(define (shape st n)
  (list* (structure-node-kind st n) (structure-node-range st n)
         (for/list ([c (in-list (structure-node-children st n))]) (shape st c))))
(define (tree st) (shape st (structure-root st)))
(define (kinds-at st pos) (for/list ([n (in-list (structure-at st pos))]) (structure-node-kind st n)))
(define (outline st)
  (for/list ([h (in-list (structure-outline st))])
    (list (structure-heading-level h) (structure-heading-from h) (structure-heading-to h) (structure-heading-text h))))

;; An extension's file under dir, loaded as Rackmac loads one.
(define (load-ext! name body)
  (load-extension! (write-file! name (string-append "#lang racket/base\n(require rackmac/api)\n" body))))

(define paras "First para.\nline two\n\nSecond.\n\n\nThird")
(both "paragraphs: root, children, kind, range, structure-at and an empty outline" (engine)
  (define b (tab paras engine))
  (define st (buffer-structure b))
  (check-true (structure? st))
  (check-equal? (structure-provider-name st) 'paragraphs)
  (check-equal? (structure-length st) (string-length paras))
  (check-equal? (tree st) '(document (0 . 37) (paragraph (0 . 20)) (paragraph (22 . 29)) (paragraph (32 . 37))))
  (check-equal? (kinds-at st 24) '(paragraph document))
  (check-equal? (kinds-at st 20) '(paragraph document) "a position at a node's end is inside it")
  (check-equal? (kinds-at st 21) '(document) "a blank line is only the document")
  (check-equal? (kinds-at st 37) '(paragraph document) "the end of the text")
  (check-equal? (structure-outline st) '())
  (check-eq? (buffer-structure b) st "asked again with no edit: the same structure")
  ;; an edit, then Undo: the structure follows the text
  (type! b 22 "Middle.\n\n")
  (check-equal? (tree (buffer-structure b))
                '(document (0 . 46) (paragraph (0 . 20)) (paragraph (22 . 29)) (paragraph (31 . 38)) (paragraph (41 . 46))))
  (type! b 21 "joined")
  (check-equal? (tree (buffer-structure b))
                '(document (0 . 52) (paragraph (0 . 35)) (paragraph (37 . 44)) (paragraph (47 . 52)))
                "a blank line filled joins two paragraphs")
  (undo! b)
  (undo! b)
  (check-equal? (tree (buffer-structure b)) (tree st))
  (when (eq? engine 'engine)
    (check-eq? (state-structure (send (doc b) current-state)) (buffer-structure b) "the state's field"))
  (check-exn exn:fail:contract? (lambda () (structure-at (buffer-structure b) 38)) "past the end")
  (check-exn exn:fail:contract? (lambda () (structure-at 'not-a-structure 0)))
  (check-exn exn:fail:contract? (lambda () (buffer-structure 'not-a-buffer)))
  (close! b))

(test-case "state-structure reads a state's field, and refuses a state with none"
  (check-exn exn:fail:contract? (lambda () (state-structure (make-editor-state "no fields"))))
  (check-exn exn:fail:contract? (lambda () (state-structure "not a state"))))

(define note "# Brief *for* Court\n\nIntro text.\n\n## Facts\n\n- a list item\n  ## not in the outline\n\n> quoted\n\nSetext\n======\n")

(test-case "Markdown on text%: the Formatted view's parse is the structure; the Source view parses again"
  (define b (new-text%-tab! "brief.md" #:mode 'markdown-mode))   ; text%'s views, whatever Markdown opens in
  (send b insert note)
  (set-markdown-view! b 'formatted)
  (send b clear-undos)
  (send b set-modified #f)
  (define parsed (markdown-parser-document b))
  (check-not-false parsed "the Formatted view keeps a parse")
  (define st (buffer-structure b))
  (check-equal? (structure-provider-name st) 'markdown)
  (check-eq? (structure-root st) parsed "it reads markdown-parser-document")
  (check-equal? (outline st)
                (for/list ([h (in-list (document-headings parsed))])
                  (list (doc-heading-level h) (doc-heading-start h) (doc-heading-end h) (doc-heading-text h)))
                "the outline is headings.rkt's")
  (check-equal? (map cadddr (outline st)) '("Brief for Court" "Facts" "Setext"))
  (check-equal? (kinds-at st 25) '(paragraph document))
  (check-equal? (kinds-at st (+ 3 (string-length "# Brief *for* Court\n\nIntro text.\n\n## Facts\n\n")))
                '(paragraph list-item list document))
  (check-equal? (map car (cddr (tree st)))
                '(heading paragraph heading list block-quote heading))
  ;; the Source view: an edit there, and the structure is still the text's
  (set-markdown-view! b 'source)
  (send b insert "# Top\n\n" 0)
  (define st2 (buffer-structure b))
  (check-equal? (map cadddr (outline st2)) '("Top" "Brief for Court" "Facts" "Setext"))
  (check-equal? (cadr (car (outline st2))) 0)
  (send b set-modified #f)
  (kill-buffer! b))

(test-case "the outline of one Markdown note is the same on both engines"
  ;; Markdown does not open in the engine yet (Wave F): an extension gives the engine's plain-text
  ;; Language Markdown's provider, so an engine tab holds the note's Markdown structure field.
  (define md-ext (load-ext! "md-on-engine.rkt" "(register-structure-provider! 'plain-text-engine-mode markdown-structure-provider)\n"))
  (check-not-false md-ext)
  (define e (tab note 'engine))
  (define t (new-text%-tab! "brief.md" #:mode 'markdown-mode))   ; a Markdown note on text%
  (send t insert note)
  (set-markdown-view! t 'formatted)
  (define se (buffer-structure e))
  (define st (buffer-structure t))
  (check-equal? (structure-provider-name se) 'markdown)
  (check-equal? (outline se) (outline st))
  (check-equal? (length (outline se)) 3)
  (check-equal? (tree se) (tree st) "and every node's kind and range")
  (for ([pos (in-range (add1 (string-length note)))])
    (check-equal? (kinds-at se pos) (kinds-at st pos) (format "structure-at ~a" pos)))
  ;; an edit in each: the engine's field updates, text% parses again
  (type! e 0 "# Top\n\n")
  (send t insert "# Top\n\n" 0)
  (check-equal? (outline (buffer-structure e)) (outline (buffer-structure t)))
  (check-equal? (map cadddr (outline (buffer-structure e))) '("Top" "Brief for Court" "Facts" "Setext"))
  ;; and a Markdown note that opens in the engine (text-engine-markdown on) has the same outline
  (define was (setting-ref 'text-engine-markdown))
  (setting-set! 'text-engine-markdown #t #:save? #f)
  (define m (open-file! (write-file! "brief-engine.md" note)))
  (setting-set! 'text-engine-markdown was #:save? #f)
  (check-not-false (engine-document-of m) "a Markdown note in the engine")
  (check-equal? (structure-provider-name (buffer-structure m)) 'markdown)
  (check-equal? (tree (buffer-structure m)) (tree se))
  (type! m 0 "# Top\n\n")
  (check-equal? (outline (buffer-structure m)) (outline (buffer-structure t)))
  (close! m)
  (unload-extension! md-ext)
  (check-equal? (structure-provider-name (buffer-structure e)) 'paragraphs "unloaded: back to paragraphs, in the open tab")
  (close! e)
  (send t set-modified #f)
  (kill-buffer! t))

;; Lines: each non-empty line a 'line node; a line starting "= " is a level-1 heading.
(define lines-ext-source #<<EOS
(define (lines s)
  (let loop ([i 0] [acc '()])
    (define m (regexp-match-positions #rx"[^\n]+" s i))
    (if m (loop (cdar m) (cons (vector 'line (caar m) (cdar m)) acc)) (reverse acc))))
(define lines-provider
  (make-structure-provider 'lines
    #:parse (lambda (s) (vector 'document 0 (string-length s) (lines s) s))
    #:root values
    #:kind (lambda (n) (vector-ref n 0))
    #:range (lambda (n) (cons (vector-ref n 1) (vector-ref n 2)))
    #:children (lambda (n) (if (eq? (vector-ref n 0) 'document) (vector-ref n 3) '()))
    #:outline (lambda (tree)
                (define s (vector-ref tree 4))
                (for/list ([n (in-list (vector-ref tree 3))]
                           #:when (regexp-match? #rx"^= " (substring s (vector-ref n 1) (vector-ref n 2))))
                  (structure-heading 1 (vector-ref n 1) (vector-ref n 2) (substring s (+ 2 (vector-ref n 1)) (vector-ref n 2)))))))
(register-structure-provider! 'text-mode lines-provider)

EOS
  )

(test-case "an extension's provider: open tabs take it at once, on both engines, and lose it on unload"
  (define before (for/list ([engine '(text% engine)]) (tab "= Title\nbody\n\nmore" engine)))
  (for ([b (in-list before)]) (check-equal? (structure-provider-name (buffer-structure b)) 'paragraphs))
  (define ext (load-ext! "lines-structure.rkt" lines-ext-source))
  (check-not-false ext)
  (check-equal? (structure-provider-name (structure-provider-for 'plain-text-engine-mode)) 'lines "through the parent Language")
  (define after (for/list ([engine '(text% engine)]) (tab "= Title\nbody\n\nmore" engine)))
  (for ([b (in-list (append before after))])
    (define st (buffer-structure b))
    (check-equal? (structure-provider-name st) 'lines)
    (check-equal? (tree st) '(document (0 . 18) (line (0 . 7)) (line (8 . 12)) (line (14 . 18))))
    (check-equal? (kinds-at st 9) '(line document))
    (check-equal? (outline st) '((1 0 7 "Title")))
    (type! b 14 "= Next\n")
    (check-equal? (outline (buffer-structure b)) '((1 0 7 "Title") (1 14 20 "Next")) "after an edit")
    (undo! b)
    (check-equal? (outline (buffer-structure b)) '((1 0 7 "Title")) "after Undo"))
  (unload-extension! ext)
  (for ([b (in-list (append before after))])
    (check-equal? (structure-provider-name (buffer-structure b)) 'paragraphs "unloaded, in every open tab")
    (close! b)))

(test-case "the structure exports check their arguments"
  (check-exn exn:fail:contract? (lambda () (make-structure-provider "lines" #:parse values #:root values #:kind values
                                                                    #:range values #:children values)))
  (check-exn exn:fail:contract? (lambda () (register-structure-provider! 'text-mode 'not-a-provider)))
  (check-exn exn:fail:contract? (lambda () (structure-heading 0 0 1 "level 0")))
  (check-true (structure-provider? paragraph-structure-provider))
  (check-equal? (structure-provider-name markdown-structure-provider) 'markdown))

;; ---- document kinds and the outline of any tab (D5a, #560) ------------------------------------------
;; An extension's Language names its kind with define-mode #:kind; active-kind answers it, and so the
;; commands' #:when and the menus follow, through the real command registry and the real menu bar.

(define (menu-titles) (for/list ([m (in-list (send (send (main-frame) get-menu-bar) get-items))]) (send m get-label)))
(define (on-bar? title) (and (member title (menu-titles)) #t))
(define (outline-of b)
  (for/list ([h (in-list (buffer-outline b))])
    (list (structure-heading-level h) (structure-heading-from h) (structure-heading-to h) (structure-heading-text h))))

(both "an extension's #:kind reaches active-kind, the commands' #:when and the menu bar" (engine)
  (check-eq? (mode-document-kind 'kv-mode) 'key-value)
  (define p (write-file! (format "kinds-~a.kv" engine) "b = 2\na = 1\n"))
  (define kv (open-file! p))
  (set-current-buffer! kv)
  (pump)
  (check-eq? (active-kind) 'key-value "the tab answers its Language's kind, not 'text")
  (check-equal? (car (kind-signature)) 'key-value "and the menus' shape follows it")
  (check-true (command-enabled? (find-command 'kv-sort-by-key)) "its #:when passes")
  (check-true (on-bar? "Key-Value") "its menu is on the bar")
  (check-not-false (menu-item-for 'kv-sort-by-key))
  (check-false (on-bar? "Table") "and not another kind's")
  ;; a text tab in front, on either engine: plain text again
  (define t (tab "plain" engine))
  (pump)
  (check-eq? (active-kind) 'text)
  (check-false (command-enabled? (find-command 'kv-sort-by-key)) "off for another kind")
  (check-false (on-bar? "Key-Value") "the menu leaves the bar")
  ;; and back: the command runs on the kind it is for
  (set-current-buffer! kv)
  (pump)
  (check-true (on-bar? "Key-Value"))
  (run-command 'kv-sort-by-key)
  (check-equal? (send (current-document) document-text) "a\t1\nb\t2")
  (close! t)
  (close! kv))

(test-case "#:kind: a child Language inherits it, a Language without one has none, and the old meaning is refused"
  (define ext (load-ext! "memo-kind.rkt" #<<EOS
(define-mode memo-mode #:label "Memo" #:files '("*.memo") #:parent 'text-mode #:kind 'memo)
(define-mode short-memo-mode #:label "Short Memo" #:files '("*.smemo") #:parent 'memo-mode)
EOS
                      ))
  (check-not-false ext)
  (check-eq? (mode-document-kind 'memo-mode) 'memo)
  (check-eq? (mode-document-kind 'short-memo-mode) 'memo "from the parent")
  (check-false (mode-document-kind 'text-mode) "a built-in Language answers through document-kind.rkt's list")
  (define b (open-file! (write-file! "note.smemo" "a memo")))
  (set-current-buffer! b)
  (pump)
  (check-eq? (active-kind) 'memo "a text tab answers its Language's kind too")
  (close! b)
  (unload-extension! ext)
  (check-false (mode-document-kind 'memo-mode) "gone with the extension")
  (check-exn #rx"#:minor\\? #t" (lambda () (register-mode! 'old-minor-mode #:kind 'minor)) "the old #:kind 'minor points to #:minor?")
  (check-exn #rx"leave both out" (lambda () (register-mode! 'old-major-mode #:kind 'major)))
  (check-exn #rx"start screen" (lambda () (register-mode! 'start-kind-mode #:kind 'start)))
  (check-exn exn:fail:contract? (lambda () (register-mode! 'string-kind-mode #:kind "memo"))))

(test-case "document<%> states what core sends: a provider missing a method fails when it is made or attached"
  (for ([m '(begin-edit-sequence end-edit-sequence can-do-edit-operation?)])
    (check-not-false (memq m (interface->method-names document<%>)) (format "~a is in document<%>" m)))
  (check-not-false (memq 'document-outline (interface->method-names document-view<%>)))
  (check-exn #rx"missing|lacks|interface"
             (lambda () (class* object% (document-view<%>) (super-new) (define/public (make-view p) #f)))
             "a class that says it is one but lacks methods is refused when it is made")
  (define half (new (class object% (super-new) (define/public (document-text) "") (define/public (make-view p) #f))))
  (define b (new-buffer! "half"))
  (check-exn #rx"lacks: .*begin-edit-sequence.*can-do-edit-operation\\?.*document-outline"
             (lambda () (attach-document! b half))
             "attach-document! names what is missing")
  (check-exn #rx"must be an object" (lambda () (attach-document! b 'not-a-document)))
  (check-false (basic-document-of b) "nothing was attached")
  (send b set-modified #f)
  (kill-buffer! b))

(test-case "buffer-outline: a provider's tab answers through its document, as a text tab does through its structure"
  ;; the example's provider has no headings
  (define kv (open-file! (write-file! "outline.kv" "k = v\n")))
  (check-equal? (buffer-outline kv) '())
  (close! kv)
  ;; a provider with headings: each "[section]" key is one, positions in its document-text
  (define ext (load-ext! "sections.rkt" #<<EOS
(define sections-document%
  (class basic-document%
    (init-field lines)
    (super-new)
    (define/override (describe-view)
      (panel-list-view #:rows (lambda () (for/list ([l (in-list lines)] [i (in-naturals)]) (panel-row i (list l) l)))))
    (define/override (document-outline)
      (let loop ([ls lines] [pos 0] [acc '()])
        (cond [(null? ls) (reverse acc)]
              [else (define l (car ls))
                    (define m (regexp-match #px"^\\[(.*)\\]$" l))
                    (loop (cdr ls) (+ pos (string-length l) 1)
                          (if m (cons (structure-heading 1 pos (+ pos (string-length l)) (cadr m)) acc) acc))])))))
(define-mode sections-mode #:label "Sections" #:files '("*.sections") #:kind 'sections
  #:codec (codec (lambda (tab bs)
                   (detach-document! tab)
                   (attach-document! tab (new sections-document% [tab tab]
                                              [lines (regexp-split #rx"\n" (bytes->string/utf-8 bs))])))
                 (lambda (tab) #"")))
EOS
                      ))
  (check-not-false ext)
  (define b (open-file! (write-file! "doc.sections" "[One]\nx = 1\n[Two]")))
  (set-current-buffer! b)
  (pump)
  (check-eq? (active-kind) 'sections)
  (check-equal? (outline-of b) '((1 0 5 "One") (1 12 17 "Two")))
  (for ([h (in-list (buffer-outline b))])
    (check-equal? (send (current-document) document-text (structure-heading-from h) (structure-heading-to h))
                  (format "[~a]" (structure-heading-text h))
                  "from and to are offsets in the document's text"))
  (close! b)
  (unload-extension! ext))

(both "buffer-outline of a text tab is its structure's outline, on either engine" (engine)
  (define b (tab "= Title\nbody" engine))
  (check-equal? (buffer-outline b) (structure-outline (buffer-structure b)))
  (close! b)
  (define note (open-file! (write-file! (format "outline-~a.md" engine) "# Brief\n\nText.\n\n## Facts\n")))
  (check-equal? (outline-of note) '((1 0 7 "Brief") (2 16 24 "Facts")))
  (close! note))

(test-case "buffer-outline of a .docx is its document's outline, the same headings the Outline lists"
  (define p (build-path dir "contract.docx"))
  (copy-file (build-path docx-corpus "pandoc-contract.docx") p #t)
  (define b (open-file! p))
  (set-current-buffer! b)
  (pump)
  (check-eq? (active-kind) 'docx)
  (check-equal? (map (lambda (h) (list (structure-heading-level h) (structure-heading-text h))) (buffer-outline b))
                '((1 "Article I Definitions") (1 "Article II Term") (2 "Section 2.01 Commencement") (2 "Section 2.02 Renewal")))
  (check-equal? (outline-of b)
                (for/list ([h (in-list (buffer-headings b))])
                  (list (doc-heading-level h) (doc-heading-start h) (doc-heading-end h) (doc-heading-text h)))
                "the Outline's reader (headings.rkt) and the query agree")
  (close! b))

(test-case "buffer-outline of a Docling page: a text tab whose Language gives its outline, as the Outline lists it"
  (define p (build-path dir "comments.docx.json"))
  (copy-file (build-path docling-fixtures "docx_comments.docx.json") p #t)
  (define b (open-file! p))
  (set-current-buffer! b)
  (pump)
  (check-eq? (active-kind) 'docling)
  (check-equal? (map structure-heading-text (buffer-outline b)) '("Document with Comments"))
  (check-equal? (outline-of b)
                (for/list ([h (in-list (buffer-headings b))])
                  (list (doc-heading-level h) (doc-heading-start h) (doc-heading-end h) (doc-heading-text h)))
                "the Outline's reader (headings.rkt) and the query agree")
  (close! b))

;; ---- the Library index, read-only (G3; M1, M2, M6) ------------------------------------------------

(define lib-dir (make-temporary-file "ext-api-lib-~a" 'directory))
(define (lib-path rel) (path->string (simplify-path (build-path lib-dir rel))))
(define (lib-note! rel text) (display-to-file text (build-path lib-dir rel) #:exists 'truncate) (lib-path rel))

(test-case "with no index open, every query answers empty, never raises"
  (check-false (library-index-ready?))
  (check-equal? (library-index-notes) '())
  (check-false (library-index-note "/nowhere.md"))
  (check-equal? (library-index-note-fields "/nowhere.md") '())
  (check-equal? (library-index-tasks #:state 'open) '())
  (check-equal? (library-index-search "anything") '()))

(define smith (lib-note! "Smith.md" (string-append "---\ntitle: Smith v. Jones\nmatter: Smith v. Jones\n"
                                                   "tags: [client, billing]\nparties:\n  - Smith\n  - Jones\n---\n"
                                                   "# Facts\n\nRetainer signed #Urgent.\n\n## Deadlines\n\n"
                                                   "- [ ] File the answer due 2026-12-20\n- [x] Send the letter\n")))
(define letter (lib-note! "Letter.md" "# Letter\n\nWe act in [[Smith v. Jones]]; see [facts](Smith.md#facts).\nMet 2026-12-01. #billing\n"))
(define plain (lib-note! "Plain.txt" "no front matter, no facts\n"))
(setting-set! 'library-folders (list (path->string lib-dir)))
(enable-library-index! #:file 'memory)
(check-true (library-index-wait!))

(test-case "Library notes: every note, one by path, the Library folders"
  (check-true (library-index-ready?))
  (check-equal? (library-folders) (list (path->string lib-dir)))
  (check-equal? (map index-note-title (library-index-notes)) '("Letter" "Plain.txt" "Smith v. Jones"))
  (define n (library-index-note smith))
  (check-true (index-note? n))
  (check-equal? (list (index-note-path n) (index-note-title n) (index-note-name n)) (list smith "Smith v. Jones" "Smith.md"))
  (check-false (library-index-note (lib-path "Missing.md"))))

(test-case "a note's facts: headings, tags, front-matter fields, links"
  (check-equal? (for/list ([h (library-index-headings smith)]) (list (index-heading-level h) (index-heading-text h) (index-heading-line h)))
                '((1 "Facts" 9) (2 "Deadlines" 13)))   ; lines count the front matter
  (check-equal? (library-index-note-tags smith) '("client" "billing" "Urgent"))
  (check-equal? (library-index-note-fields smith)
                '(("title" . "Smith v. Jones") ("matter" . "Smith v. Jones") ("tags" "client" "billing") ("parties" "Smith" "Jones")))
  (check-equal? (library-index-note-field smith "MATTER") "Smith v. Jones" "a key without regard to case")
  (check-equal? (library-index-note-field smith "parties") '("Smith" "Jones"))
  (check-false (library-index-note-field smith "court"))
  (check-equal? (library-index-note-fields plain) '() "a note with no front matter has no fields")
  (check-equal? (for/list ([l (library-index-links letter)]) (list (index-link-kind l) (index-link-target l) (index-link-heading l)))
                '((wiki "Smith v. Jones" #f) (file "Smith.md#facts" "facts")))   ; the destination as written
  (check-equal? (index-link-resolved (second (library-index-links letter))) smith)
  (check-equal? (remove-duplicates (map index-link-path (library-index-links-to smith))) (list letter) "backlinks, by title and by file"))

(test-case "across the Library: tags, fields, wiki targets, tasks, dates, search"
  (check-equal? (map (lambda (t) (cons (string-foldcase (car t)) (cdr t))) (library-index-all-tags))
                '(("billing" . 2) ("client" . 1) ("urgent" . 1)))
  (check-equal? (map index-note-path (library-index-notes-with-tag "#BILLING")) (list letter smith))
  (check-equal? (map index-note-path (library-index-notes-with-field "matter")) (list smith))
  (check-equal? (map index-note-path (library-index-notes-with-field "Matter" "smith V. JONES")) (list smith) "value without regard to case")
  (check-equal? (map index-note-path (library-index-notes-with-field "parties" "Jones")) (list smith) "a list field matches an item")
  (check-equal? (library-index-notes-with-field "matter" "Acme") '())
  (check-equal? (library-index-field-values "parties") '(("Jones" . 1) ("Smith" . 1)))
  (check-equal? (map index-note-path (library-index-resolve-wiki "smith v. jones")) (list smith))
  (define open-tasks (library-index-tasks #:state 'open))
  (check-equal? (map (lambda (t) (list (index-task-kind t) (index-task-text t) (index-task-due t))) open-tasks)
                '((checkbox "File the answer due 2026-12-20" "2026-12-20")))
  (check-equal? (length (library-index-tasks #:state '(open done) #:path smith)) 2)
  (check-equal? (library-index-tasks #:due-to "2026-12-01") '())
  (check-equal? (map index-date-date (library-index-dates #:from "2026-12-01" #:to "2026-12-31")) '("2026-12-01" "2026-12-20"))
  (check-equal? (map index-hit-path (library-index-search "retainer")) (list smith))
  (check-true (regexp-match? #rx"<Retainer> signed" (index-hit-snippet (car (library-index-search "retainer" #:open "<" #:close ">"))))) 
  (check-equal? (library-index-search-paths "act in" #:phrase? #t) (list letter))
  (check-true (hook-public? 'library-index-changed) "the hook to refresh on is in the public table"))

(test-case "the Library exports carry contracts: a wrong argument is the caller's"
  (check-exn exn:fail:contract? (lambda () (library-index-note 42)))
  (check-exn exn:fail:contract? (lambda () (library-index-notes-with-tag 'billing)))
  (check-exn exn:fail:contract? (lambda () (library-index-note-field smith 'matter)))
  (check-exn exn:fail:contract? (lambda () (library-index-tasks #:state 'pending)))
  (check-exn exn:fail:contract? (lambda () (library-index-tasks #:due-to "12/20/2026")))
  (check-exn exn:fail:contract? (lambda () (library-index-dates #:from 20261201)))
  (check-exn exn:fail:contract? (lambda () (library-index-search "x" #:limit 0)))
  (check-exn exn:fail:contract? (lambda () (new-note! #:text 'not-text)))
  (check-exn #rx"library-index-note" (lambda () (library-index-note 42)) "the error names the function")
  (check-false (with-handlers ([exn:fail:contract? (lambda (e) #f)]) (index-note-path 'not-a-note))))

(test-case "new-note! creates a note in the Library with its text and opens it, asking nothing"
  (define b (new-note! #:text "---\nmatter: Acme\n---\n# Acme intake\n" #:name "Acme: intake"))
  (check-true (text-buffer? b))
  (check-eq? (current-buffer) b)
  (check-equal? (buffer-path b) (build-path lib-dir "Acme intake.md") "the name is made safe for a file")
  (check-equal? (file->string (build-path lib-dir "Acme intake.md")) "---\nmatter: Acme\n---\n# Acme intake\n")
  (define b2 (new-note! #:text "again" #:name "Acme: intake"))
  (check-equal? (buffer-path b2) (build-path lib-dir "Acme intake 1.md") "an existing name is never overwritten")
  (define b3 (new-note!))
  (check-equal? (buffer-path b3) (build-path lib-dir "Untitled 1.md") "no name: New Note's Untitled N")
  (for ([x (list b b2 b3)]) (kill-buffer! x))
  (setting-set! 'library-folders '())
  (check-false (new-note! #:text "nowhere") "no Library folder: #f, and no dialog")
  (setting-set! 'library-folders (list (path->string lib-dir))))

(disable-library-index!)

;; ---- unloading (last: the example's commands are gone after it) -----------------------------------

(test-case "unloading the extension clears its sets in every open tab, on either engine, and removes its commands"
  (define tabs (for/list ([engine '(text% engine)]) (tab "word word" engine)))
  (for ([b (in-list tabs)])
    (set-current-buffer! b)
    (set-buffer-selection! 0 4 b)
    (run-command 'example-highlight-selection)
    (check-equal? (buffer-decorations 'example-highlights b) '((0 . 4) (5 . 9)))
    (set-buffer-decorations! 'not-theirs '((0 . 1)) b))
  (unload-extension! bookmark-ext)
  (for ([b (in-list tabs)])
    (check-equal? (buffer-decorations 'example-highlights b) '() "its set is gone")
    (check-equal? (buffer-decorations 'not-theirs b) '((0 . 1)) "another's set stays")
    (close! b))
  (check-false (find-command 'example-highlight-selection)))
