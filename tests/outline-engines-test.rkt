#lang racket/base
;; The Outline and Move Section / Promote / Demote read the structure queries (S4, #561;
;; docs/TEXT-ENGINE-DESIGN.md §4.5; docs/PLAN-2026-12-13-MERGE-AND-ARCHITECTURE.md §2.3): the same
;; headings and the same edits in the Source and Formatted views of a text% note and on an engine
;; tab, each equal to a fresh parse of the text, with no parse or view check of their own.
;;
;; Four kinds of tab: a Markdown note on text% in its Source and Formatted views (the setting
;; text-engine-markdown off while it opens), a Markdown note in the engine (the setting on), and, as
;; in extension-api-test.rkt, a plain-text engine tab that an extension gives Markdown's structure
;; provider. The tests turn the setting per tab, so they check every kind whatever the default is.
(require "no-front.rkt")   ; first: GUI tests must never take keyboard focus
(require "isolated-home.rkt")
(require rackunit racket/class racket/file racket/list
         "../rackmac/buffer-api.rkt"
         (only-in "../rackmac/settings.rkt" setting-set! setting-ref)
         (only-in "../rackmac/lang-markdown-engine.rkt")   ; registers text-engine-markdown
         (only-in "../rackmac/editor.rkt" open-file! new-buffer! set-current-buffer! kill-buffer! current-buffer)
         (only-in "../rackmac/owner.rkt" make-extension current-extension unload-extension!)
         (only-in "../rackmac/frame.rkt" make-main-frame main-sidebar) "../rackmac/library/sidebar.rkt"
         (only-in "../rackmac/hook.rkt" add-hook! remove-hook!)
         (only-in "../rackmac/md-view.rkt" set-markdown-view!)
         (only-in "../rackmac/md-style.rkt" markdown-parser-document)
         "../rackmac/headings.rkt"
         (only-in "../rackmac/library/outline.rkt" outline-rows-for heading-at-caret row-at-caret empty-outline-text)
         (only-in "../rackmac/ui/outline.rkt" outline-row-label outline-row-level outline-row-data)
         "../rackmac/outline-structure.rkt" "../rackmac/commands.rkt" "../rackmac/lang-plain-text.rkt"
         (only-in "../rackmac/text-engine/document.rkt" engine-document-of)
         (only-in "../rackmac/document-view.rkt" buffer-document)
         (only-in "../rackmac-markdown/main.rkt" parse-document all-extensions))

(define f (make-main-frame))                ; hidden: show is never called
(define dir (make-temporary-file "outline-engines-~a" 'directory))
(define counter 0)

;; The engine's plain-text Language gets Markdown's structure, for this file's tests.
(define md-ext (make-extension "md-structure-on-engine"))
(parameterize ([current-extension md-ext])
  (register-structure-provider! 'plain-text-engine-mode markdown-structure-provider))

;; Runs thunk with the setting text-engine-markdown at on?, then puts it back.
(define (with-md-engine on? thunk)
  (define was (setting-ref 'text-engine-markdown))
  (dynamic-wind (lambda () (setting-set! 'text-engine-markdown on? #:save? #f))
                thunk
                (lambda () (setting-set! 'text-engine-markdown was #:save? #f))))

;; Tabs holding s: 'source and 'formatted are Markdown notes on text% in that view; 'md-engine is a
;; Markdown note in the engine; 'engine is a plain-text engine tab with Markdown's structure.
(define (tab s kind)
  (case kind
    [(md-engine)
     (set! counter (add1 counter))
     (define p (build-path dir (format "note-~a.md" counter)))
     (call-with-output-file p (lambda (o) (write-string s o)) #:exists 'truncate)
     (define b (with-md-engine #t (lambda () (open-file! p))))
     (check-not-false (engine-document-of b) "a Markdown note in the engine")
     (set-current-buffer! b)
     b]
    [(engine)
     (set! counter (add1 counter))
     (define p (build-path dir (format "note-~a.txt" counter)))
     (call-with-output-file p (lambda (o) (write-string s o)) #:exists 'truncate)
     (setting-set! 'text-engine-plain-text #t #:save? #f)
     (define b (open-file! p))
     (setting-set! 'text-engine-plain-text #f #:save? #f)
     (check-not-false (engine-document-of b) "an engine tab")
     (set-current-buffer! b)
     b]
    [else
     (define b (with-md-engine #f (lambda () (new-buffer! "note.md" #:mode 'markdown-mode))))
     (send b insert s)
     (set-markdown-view! b kind)
     (send b clear-undos)
     (send b set-modified #f)
     (set-current-buffer! b)
     b]))
(define kinds '(source formatted engine md-engine))
(define (text b) (buffer-substring 0 (buffer-length b) b))
(define (undo! b) (send (buffer-document b) undo))
(define (close! b) (send (buffer-document b) set-modified #f) (kill-buffer! b))

;; A fresh parse's headings, as (level start end text): what the Outline must show.
(define (fresh-headings s)
  (for/list ([h (in-list (document-headings (parse-document s #:extensions all-extensions)))])
    (list (doc-heading-level h) (doc-heading-start h) (doc-heading-end h) (doc-heading-text h))))
(define (headings b)
  (for/list ([h (in-list (buffer-headings b))])
    (list (doc-heading-level h) (doc-heading-start h) (doc-heading-end h) (doc-heading-text h))))
(define (sidebar-labels) (map outline-row-label (send (send (main-sidebar) get-outline-list) all-rows)))

;; ATX and setext headings, a blank heading, headings nested in a list item and a quote (not in the
;; outline, #413), inline markup, and no final newline.
(define note
  (string-append "Intro\n\n# A *one*\ntext\n\n## A1\n- item\n  ## nested\n\nSetext B\n========\n"
                 "> # quoted\n\n#\n\n## C1\nbody\n\n## C2\nend"))

;; ---- the Outline ------------------------------------------------------------------------------

(test-case "the Outline's headings are a fresh parse's, in both views and on the engine"
  (define want (fresh-headings note))
  (check-equal? (map cadddr want) '("A one" "A1" "Setext B" "" "C1" "C2"))
  (for ([k (in-list kinds)])
    (define b (tab note k))
    (check-equal? (headings b) want (format "~a" k))
    (check-equal? (map outline-row-label (outline-rows-for b))
                  '("A one" "A1" "Setext B" "(untitled heading)" "C1" "C2") (format "~a: rows" k))
    (check-equal? (map outline-row-level (outline-rows-for b)) '(1 2 1 1 2 2))
    ;; the section the caret is in, at every position
    (for ([pos (in-range (add1 (string-length note)))])
      (define h (heading-at-caret b pos))
      (check-equal? (and h (doc-heading-start h))
                    (for/last ([w (in-list want)] #:when (<= (cadr w) pos)) (cadr w))
                    (format "~a: heading-at-caret ~a" k pos)))
    (close! b)))

(test-case "a text% note in the Source view: the Outline reads the text, not the Formatted view's old parse"
  (define b (tab "# One\n" 'formatted))
  (check-not-false (markdown-parser-document b))
  (set-markdown-view! b 'source)
  (send b insert "# Zero\n\n" 0)
  (check-equal? (map cadddr (headings b)) '("Zero" "One"))
  (send b set-modified #f)
  (kill-buffer! b))

(test-case "the sidebar's Outline follows edits: a Formatted-view restyle, an engine edit, a change of view"
  (for ([k (in-list '(formatted engine md-engine source))])
    (define b (tab "# One\n" k))
    (send (main-sidebar) refresh-outline!)
    (check-equal? (sidebar-labels) '("One"))
    (define seen 0)
    (define (note! d) (when (eq? d b) (set! seen (add1 seen))))
    (add-hook! 'headings-changed note!)
    (replace-range! (buffer-length b) (buffer-length b) "\n## Two\n" b)
    (case k
      [(source)
       (check-equal? seen 0 "the Source view of a text% note is not reparsed per keystroke")
       (set-markdown-view! b 'formatted)])
    (remove-hook! 'headings-changed note!)
    (check-true (> seen 0) (format "~a: 'headings-changed ran" k))
    (check-equal? (sidebar-labels) '("One" "Two") (format "~a: the sidebar refreshed" k))
    (close! b)))

(test-case "a tab whose structure is paragraphs has no headings, and its Outline says so"
  (unload-extension! md-ext)
  (define b (tab "# not a heading here\n" 'engine))
  (check-equal? (buffer-headings b) '())
  (check-equal? (map outline-row-label (outline-rows-for b)) (list empty-outline-text))
  (close! b)
  (parameterize ([current-extension md-ext])
    (register-structure-provider! 'plain-text-engine-mode markdown-structure-provider)))

(test-case "the sidebar follows the caret from the rows it holds, the same section heading-at-caret gives"
  (for ([k (in-list kinds)])
    (define b (tab note k))
    (send (main-sidebar) refresh-outline!)
    (define lst (send (main-sidebar) get-outline-list))
    (for ([pos (in-range (add1 (string-length note)))])
      (define h (heading-at-caret b pos))
      (define r (row-at-caret (send lst all-rows) pos))
      (check-equal? (and r (outline-row-data r)) h (format "~a: row-at-caret ~a" k pos))
      (set-buffer-selection! pos pos b)
      (send (main-sidebar) follow-caret!)
      (when h (check-equal? (outline-row-data (send lst get-selected)) h (format "~a: follow-caret! ~a" k pos))))
    (close! b)))

;; ---- Move Section and Promote / Demote ------------------------------------------------------------

;; Runs op on a tab of each kind holding s with the caret (or selection) at from..to, and gives
;; (text caret-start caret-end) per kind, after checking that one Undo restores s.
(define (results s from to op)
  (for/list ([k (in-list kinds)])
    (define b (tab s k))
    (set-buffer-selection! from to b)
    (op b)
    (define-values (ss se) (buffer-selection b))
    (define r (list (text b) ss se))
    (unless (equal? (text b) s)
      (undo! b)
      (check-equal? (text b) s (format "~a: one Undo restores the note" k)))
    (close! b)
    r))
(define (same-everywhere s from to op what)
  (define rs (results s from to op))
  (check-equal? (cadr rs) (car rs) (format "~a at ~a..~a: Formatted = Source" what from to))
  (check-equal? (caddr rs) (car rs) (format "~a at ~a..~a: engine = Source" what from to))
  (check-equal? (cadddr rs) (car rs) (format "~a at ~a..~a: Markdown engine = Source" what from to))
  (car rs))

(test-case "Move Section Down and Up: the same text and caret in both views and on the engine, at every caret position"
  (define s "# A\ntext\n## A1\nmore\n# B\n- x\n  # nested\n\nSetext C\n========\ntail\n# D\nend")
  (for* ([dir (in-list '(up down))] [pos (in-range (add1 (string-length s)))])
    (same-everywhere s pos pos (lambda (b) (move-section! b dir (if (eq? dir 'up) 'move-line-up 'move-line-down)))
                     (format "move ~a" dir))))

(test-case "Move Section's results, pinned"
  (define s "# A\ntext\n# B\n## B1\nmore\n")
  (check-equal? (same-everywhere s 2 2 (lambda (b) (move-section! b 'down 'move-line-down)) "down")
                (list "# B\n## B1\nmore\n# A\ntext\n" 17 17))
  (check-equal? (same-everywhere s 10 10 (lambda (b) (move-section! b 'up 'move-line-up)) "up")
                (list "# B\n## B1\nmore\n# A\ntext\n" 1 1))
  (check-equal? (same-everywhere "# A\ntext\n# B\nmore" 2 2 (lambda (b) (move-section! b 'down 'move-line-down)) "no final newline")
                (list "# B\nmore\n# A\ntext\n" 11 11)))

(test-case "Promote and Demote: the same text and selection in both views and on the engine"
  (define s "# A\ntext\n## B\nC\n-\n###### D\n> ## quoted\nend\n")
  (define n (string-length s))
  (for* ([delta (in-list '(-1 1))]
         [range (in-list (list* (cons 0 n) (cons 5 14) (for/list ([p (in-range (add1 n))]) (cons p p))))])
    (same-everywhere s (car range) (cdr range)
                     (lambda (b) (retarget-headings! b delta (if (= delta 1) 'indent-lines 'outdent-lines)))
                     (if (= delta 1) "demote" "promote")))
  (check-equal? (car (same-everywhere s 0 n (lambda (b) (retarget-headings! b 1 'indent-lines)) "demote all"))
                "## A\ntext\n### B\n### C\n###### D\n> ## quoted\nend\n"
                "every top-level heading but D (already H6); the quoted one is not in the outline"))

(test-case "markdown-structure: a Markdown note and an engine tab with Markdown's structure, not plain text"
  (define t (new-buffer! "plain.txt" #:mode 'text-mode))
  (check-false (markdown-structure t))
  (kill-buffer! t)
  (for ([k (in-list kinds)])
    (define b (tab "# H\n" k))
    (check-not-false (markdown-structure b) (format "~a" k))
    (close! b)))

(unload-extension! md-ext)
