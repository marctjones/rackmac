#lang racket/base
;; Heading keyword states (#294 task-heading-states, the old re-plan E17.M1). A heading line whose
;; text starts with a configured keyword and a space is already parsed by rackmac-markdown as a
;; `state-keyword` inline (design §2.3; the `md-parser` dependency this issue names). This module
;; is the app-level sibling of the task checkbox (#293, drawn by text-engine/md-engine-inline.rkt): it colors that word by
;; its state and cycles it with Mark Done (⇧⌘U, md-format.rkt), the same shortcut the old UI design's
;; shortcut table gives both. Unlike a checkbox, the word is never a snip -- it stays plain styled
;; text, so save, export and copy see it unchanged (doc-text.rkt walks text and source snips only,
;; and a colored run is neither).
;;
;; Which words are states is the note's own (#762, docs/OUTLINE-FORMAT.md): its front matter
;; `workflow:`, four groups (open | in progress | done | cancelled), else the built-in TODO | DOING |
;; DONE | CANCELLED. rackmac-markdown reads them on every parse, so a note whose `workflow:` line
;; changes is parsed again by its own edit; there is no setting and nothing to push in.
(require racket/list "../../../rackmac-markdown/main.rkt" "../../../rackmac-markdown/workflow.rkt")
(provide heading-keyword-style-role heading-line-at? document-workflow
         cycle-heading-keyword-edits)

;; The workflow `doc` was parsed under: its front matter's, else the built-in one.
(define (document-workflow doc)
  (define kids (document-children doc))
  (if (and (pair? kids) (front-matter? (car kids)))
      (note-workflow (front-matter-fields (car kids)))
      builtin-workflow))

;; ---- coloring -----------------------------------------------------------------------------
;; By the word's group: open red, in progress amber, done green; cancelled plain bold.

;; `node` is a style run's node (rackmac-markdown/runs.rkt: "a `keyword` run's node is the
;; state-keyword whose value it shows"); text-engine/md-engine-styles.rkt substitutes this role for the plain
;; `keyword` one it gets from style-runs, so `apply-role` there can color it. `wf` is the note's
;; workflow (`document-workflow`), the one its parse used, so every keyword node has a kind.
(define (heading-keyword-style-role node wf)
  (define kw (and (state-keyword? node) (state-keyword-keyword node)))
  (case (and kw (workflow-kind wf kw))
    [(open) 'keyword-open]
    [(in-progress) 'keyword-waiting]
    [(done) 'keyword-done]
    [else 'keyword]))

;; ---- cycling --------------------------------------------------------------------------------

(define (heading-line-at? doc pos) (and (heading? (block-at doc pos)) #t))

;; The heading's first inline node (the `state-keyword` when it has one, else its first text), or
;; #f for an empty heading. Absolute positions: `block-inlines` relocates content-relative ones
;; through the leaf's segments, so this is right even with extra spaces after the `#`s.
(define (heading-first-inline h)
  (define inls (block-inlines h))
  (and (pair? inls) (car inls)))

;; Cycles the heading at `pos`, as one set of edits (md-format.rkt applies them, like
;; toggle-task-at! does for the checkbox), through the note's open, in-progress and done words in
;; order: no keyword -> the first; a word -> the next; the last done word, a cancelled word or one
;; the workflow lacks -> no keyword (the word and the one space after it removed). No heading at
;; `pos`: no edits.
(define (cycle-heading-keyword-edits doc pos)
  (define h (block-at doc pos))
  (define wf (document-workflow doc))
  (define ks (append (workflow-open wf) (workflow-in-progress wf) (workflow-done wf)))
  (cond
    [(not (heading? h)) '()]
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
