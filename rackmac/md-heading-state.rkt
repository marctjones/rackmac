#lang racket/base
;; Heading keyword states (#294 task-heading-states, docs/REPLAN.md E17.M1). A heading line whose
;; text starts with a configured keyword and a space is already parsed by rackmac-markdown as a
;; `state-keyword` inline (design §2.3; the `md-parser` dependency this issue names). This module
;; is the app-level sibling of the task checkbox (#293, drawn by text-engine/md-engine-inline.rkt): it colors that word by
;; its state and cycles it with Mark Done (⇧⌘U, md-format.rkt), the same shortcut UI-DESIGN's
;; shortcut table gives both. Unlike a checkbox, the word is never a snip -- it stays plain styled
;; text, so save, export and copy see it unchanged (doc-text.rkt walks text and source snips only,
;; and a colored run is neither).
;;
;; The keyword list is the Markdown library's (`heading-keywords`, default TODO WAITING DONE). The
;; setting that changes it, `heading-state-keywords`, is the Library's, which pushes the list in with
;; `set-heading-keywords!`; with Library left out the defaults hold. Markdown's open notes are
;; reparsed on a change through the library's listener (text-engine/md-engine-styles.rkt).
(require racket/list "markdown-lib.rkt")
(provide heading-state-keyword-list heading-keyword-style-role heading-line-at?
         cycle-heading-keyword-edits)

;; The configured words, in order: the first is the "not started" state (colored `error`), the
;; last is "done" (`success`); anything between is "in progress" (`warning`). Kept by this name for
;; library/index.rkt until the Library reads the library's list itself (then part 2 removes it).
(define (heading-state-keyword-list) (heading-keywords))

;; ---- coloring -----------------------------------------------------------------------------

;; `node` is a style run's node (rackmac-markdown/runs.rkt: "a `keyword` run's node is the
;; state-keyword whose value it shows"); text-engine/md-engine-styles.rkt substitutes this role for the plain
;; `keyword` one it gets from style-runs, so `apply-role` there can color it. The `(not i)` fallback
;; only guards a `node` recognized under a list that has since changed (the reparse on the change
;; follows) -- bold with no color, rather than a role this run cannot justify.
(define (heading-keyword-style-role node)
  (define kw (and (state-keyword? node) (state-keyword-keyword node)))
  (define ks (heading-state-keyword-list))
  (define i (and kw (index-of ks kw)))
  (cond
    [(not i) 'keyword]
    [(= i 0) 'keyword-open]
    [(= i (sub1 (length ks))) 'keyword-done]
    [else 'keyword-waiting]))

;; ---- cycling --------------------------------------------------------------------------------

(define (heading-line-at? doc pos) (and (heading? (block-at doc pos)) #t))

;; The heading's first inline node (the `state-keyword` when it has one, else its first text), or
;; #f for an empty heading. Absolute positions: `block-inlines` relocates content-relative ones
;; through the leaf's segments, so this is right even with extra spaces after the `#`s.
(define (heading-first-inline h)
  (define inls (block-inlines h))
  (and (pair? inls) (car inls)))

;; Cycles the heading at `pos`, as one set of edits (md-format.rkt applies them, like
;; toggle-task-at! does for the checkbox): no keyword -> the first configured word; word at index
;; i (i < last) -> the next word; the last word -> no keyword (the word and the one space after it
;; removed). `current` (the word rackmac-markdown actually parsed) is always one `ks` has, because
;; a parse only ever produces a `state-keyword` for a word in the list current at parse time, and
;; the library's listener keeps every open document reparsed against the current list; the fallback below (treat an unrecognized `current` as the last word, so cycling
;; simply drops it) only guards a caller that hands this a document parsed under a different
;; keyword list than the one configured now. No heading at `pos`, or an empty keyword list: no
;; edits.
(define (cycle-heading-keyword-edits doc pos)
  (define h (block-at doc pos))
  (define ks (heading-state-keyword-list))
  (cond
    [(or (not (heading? h)) (null? ks)) '()]
    [else
     (define text (document-text doc))
     (define first (heading-first-inline h))
     (define current (and first (state-keyword? first) (state-keyword-keyword first)))
     (define i (and current (index-of ks current)))
     (cond
       [(not current)
        (define p (if first (inline-start first) (block-end h)))
        ;; An empty heading ("#" alone) has no required space after its marker to land before
        ;; (try-atx only consumes one when there is content to separate it from); a heading with
        ;; content already has it, from the "# " the parser required.
        (define ins (if first (string-append (car ks) " ") (string-append " " (car ks))))
        (list (edit p p ins))]
       [(and i (< i (sub1 (length ks))))
        (list (edit (inline-start first) (inline-end first) (list-ref ks (add1 i))))]
       [else
        (define after
          (if (and (< (inline-end first) (string-length text))
                   (eqv? (string-ref text (inline-end first)) #\space))
              (add1 (inline-end first))
              (inline-end first)))
        (list (edit (inline-start first) after ""))])]))
