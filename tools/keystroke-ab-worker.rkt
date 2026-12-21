#lang racket/base
;; One side of tools/keystroke-ab.rkt: the cost of a typed character in a 300 KB note, in one process,
;; measured against the tree it is told to use (the tree's own modules are loaded by path, so the worker
;; can come from a different tree than the code it measures).
;;
;;   racket tools/keystroke-ab-worker.rkt TREE MODE KEYS [N]
;;     MODE plain      a view of the plain text note: insert, bring the caret into view, draw the frame
;;     MODE formatted  the same in the Markdown note's Formatted view (styles, decorations)
;;     MODE carets     N carets in the model alone: one multi-insert transaction applied (no view)
;;
;; Prints one line: "ok MEDIAN-MS MEAN-MS" for KEYS keystrokes after 5 unmeasured ones, or
;; "unsupported REASON" when the tree has no such mode (a missing module or name).
(require racket/class racket/file racket/list racket/path)   ; no window system: the view draws offscreen

(define-values (tree mode keys n)
  (let ([a (current-command-line-arguments)])
    (values (path->complete-path (vector-ref a 0)) (string->symbol (vector-ref a 1))
            (string->number (vector-ref a 2))
            (if (> (vector-length a) 3) (string->number (vector-ref a 3)) 1))))
(define (tree-ref rel name) (dynamic-require (build-path tree rel) name))
;; A module that moved: the first of `rels` that exists in this tree (the A/B runs two trees, one from before the
;; move). Found at none of them is an error, not a skip.
(define (tree-module rels)
  (or (for/first ([r (in-list rels)] #:when (file-exists? (build-path tree r))) r)
      (error 'keystroke-ab-worker "none of ~a in ~a" rels tree)))
;; A binding of a module that moved, taken from where tree-module finds it.
(define (tree-ref* rels name) (tree-ref (tree-module rels) name))
;; A binding of the text model: in Rally's repository now (rally #122), rackmac-text/ in a tree from before that.
(define (text-ref file name) (tree-ref* (list (string-append "rally/rally-text/" file) (string-append "rackmac-text/" file)) name))
(define note-path   ; KAB_NOTE names another note (tools/bench.rkt's large files); the A/B leaves it unset
  (cond [(getenv "KAB_NOTE") => string->path]
        [else (build-path tree "rackmac-markdown" "tests" "fixtures" "notes-300k.md")]))

(define (median xs) (list-ref (sort xs <) (quotient (length xs) 2)))
(define (report times)
  (printf "ok ~a ~a\n" (real->decimal-string (median times) 4)
          (real->decimal-string (/ (apply + times) (length times)) 4)))
(define (unsupported why) (printf "unsupported ~a\n" why) (exit 0))

;; A position a few characters into a paragraph, half way through the note.
(define (prose-position str)
  (let loop ([p (quotient (string-length str) 2)])
    (if (and (> p 2) (char=? (string-ref str (- p 1)) #\newline) (char=? (string-ref str (- p 2)) #\newline)
             (char-alphabetic? (string-ref str (+ p 3))))
        (+ p 3)
        (loop (add1 p)))))

(define (alloc-kb thunk)
  (define b0 (current-memory-use 'cumulative))
  (thunk)
  (/ (- (current-memory-use 'cumulative) b0) 1024.0))
(define (time-ms thunk)
  (collect-garbage 'minor)
  (define t0 (current-inexact-milliseconds))
  (thunk)
  (- (current-inexact-milliseconds) t0))

;; The fixture opens with a bare "---" line, which Markdown reads as the start of front matter that never
;; closes; `front-matter-summary` (md-engine-folds.rkt) then takes `assoc` of #f and the Formatted state cannot
;; be built (found 2026-12-19; a finding for MD-3, not fixed here). The first line is made a heading, so
;; every mode types into the same text, one that builds.
(define (note-text)
  (define t (file->string note-path))
  (if (regexp-match? #rx"^---\n" t) (string-append "# Notes" (substring t 3)) t))

(define (run-view)
  (define open-t0 (current-inexact-milliseconds))   ; reported as "open MS": read, state built, first frame drawn
  (define text (note-text))
  ;; the view on Rally (#793); a tree from before it has only the racket/gui canvas, which needs a window: unsupported
  (define-values (make-shared-doc text-view% make-engine-state sp-tr md-provider)
    (values (tree-ref* '("rackmac/text-engine/view-core.rkt" "rackmac/text-engine/view.rkt") 'make-shared-doc)
            (tree-ref "rackmac/text-engine/view-rally.rkt" 'text-view-rally%)
            (tree-ref "rackmac/text-engine/document.rkt" 'make-engine-state)
            (and (eq? mode 'formatted) (tree-ref "rackmac/text-engine/structure.rkt" 'structure-provider-transaction))
            (and (eq? mode 'formatted) (tree-ref* '("rackmac/ext/markdown/md-structure.rkt" "rackmac/md-structure.rkt" "rackmac/text-engine/structure.rkt")   ; Markdown out of the core
                                                      'markdown-structure-provider))))
  (define apply-transaction (text-ref "state.rkt" 'apply-transaction))
  ;; Find's matches and the misspellings are fields of every note's state in the app; since ENGINE-CUT the engine no
  ;; longer loads them itself, so both trees load the features' own modules and their states carry the same fields.
  ;; Each is looked up at its path before its move into rackmac/ext/ and after it; it prints the path it loaded ("loaded
  ;; ...", not read by keystroke-ab.rkt), so a run on two trees shows they loaded the same modules.
  (for ([rels '(("rackmac/find-highlight.rkt" "rackmac/ext/find/find-highlight.rkt")
                ("rackmac/spell-engine.rkt" "rackmac/ext/spelling/spell-engine.rkt"))])
    (define m (tree-module rels))
    (printf "loaded ~a\n" m)
    (dynamic-require (build-path tree m) #f))
  (when (eq? mode 'formatted)   ; these register Markdown's engine extensions (as the app's requires do)
    (for ([rels '(("rackmac/ext/markdown/lang-markdown-engine.rkt" "rackmac/lang-markdown-engine.rkt")
                  ("rackmac/ext/markdown/md-engine-folds.rkt" "rackmac/text-engine/md-engine-folds.rkt")
                  ("rackmac/ext/markdown/md-engine-styles.rkt" "rackmac/text-engine/md-engine-styles.rkt"))])
      (dynamic-require (build-path tree (tree-module rels)) #f)))
  (define state
    (if (eq? mode 'formatted)
        (let ([s0 (make-engine-state text #:kind 'markdown)]) (apply-transaction s0 (sp-tr s0 md-provider)))
        (make-engine-state text)))
  (define dir (make-temporary-file "keystroke-ab~a" 'directory))
  (define v (new text-view% [parent #f] [doc (make-shared-doc state)] [prose? #t] [font ((tree-ref "rackmac/text-engine/document.rkt" 'engine-view-font))]
                 [decorated? (eq? mode 'formatted)] [resource-dir dir] [fixed-size (cons 1100 800)]))
  (send v render-frame 1100 800 2.0)
  (printf "open ~a\n" (real->decimal-string (- (current-inexact-milliseconds) open-t0) 1))
  (collect-garbage) (collect-garbage)   ; "mem MB": the process's memory with this note open
  (printf "mem ~a\n" (real->decimal-string (/ (current-memory-use) 1048576.0) 1))
  (send v set-caret! (prose-position text)) (send v show-caret!)
  (define (key!) (send v insert-string! "x") (send v show-caret!) (send v render-frame 1100 800 2.0))
  (for ([i 5]) (key!))
  (define times (for/list ([i keys]) (time-ms key!)))
  ;; "alloc KB": what one keystroke allocates, the median. Work counted, not time: the same on any machine of
  ;; one system, so it can be gated where times cannot (tools/bench.rkt --gate, #717)
  (define allocs (for/list ([i keys]) (alloc-kb key!)))
  (printf "alloc ~a\n" (real->decimal-string (median allocs) 1))
  (delete-directory/files dir)
  (report times))

(define (run-carets)
  (define text (note-text))
  (define make-editor-state (text-ref "state.rkt" 'make-editor-state))
  (define apply-transaction (text-ref "state.rkt" 'apply-transaction))
  (define multi-insert (text-ref "multi.rkt" 'multi-insert-transaction))
  (define make-selection (text-ref "markers.rkt" 'make-selection))
  (define caret (text-ref "markers.rkt" 'caret))
  (define len (string-length text))
  (define sel (make-selection (for/list ([i n]) (caret (quotient (* (+ i 1) len) (+ n 2)))) 0))
  (define s0 (let ([s (make-editor-state text)])
               (apply-transaction s ((text-ref "state.rkt" 'make-transaction) s #:selection sel))))
  (define (key! s) (apply-transaction s (multi-insert s "x")))
  (define s5 (for/fold ([s s0]) ([i 5]) (key! s)))
  (define times
    (let loop ([s s5] [i 0] [acc '()])
      (if (= i keys)
          (reverse acc)
          (let* ([out #f] [ms (time-ms (lambda () (set! out (key! s))))])
            (loop out (add1 i) (cons ms acc))))))
  (report times))

(with-handlers ([exn:fail? (lambda (e)
                             (when (getenv "KAB_DEBUG") ((error-display-handler) (exn-message e) e))   ; the stack, for a new tree
                             (unsupported (regexp-replace* #rx"[\r\n]+" (exn-message e) " ")))])
  (unless (file-exists? note-path) (error 'keystroke-ab "no ~a" note-path))
  (case mode
    [(plain formatted) (run-view)]
    [(carets) (run-carets)]
    [else (error 'keystroke-ab "unknown mode ~a" mode)]))
