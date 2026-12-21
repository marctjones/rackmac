#lang racket/base
;; Enter, Tab and Shift+Tab in Markdown lists (#337, docs/PRODUCT.md, "Two views of a Markdown document" and "Shortcuts"): Enter
;; continues the current bullet, number (renumbering) or checklist item, and ends the list on an
;; empty item; Tab and Shift+Tab indent and outdent a list item.
;;
;; A list item's text is a region (docs/REGION-KEYMAP-DESIGN.md §4): this module provides the
;; `list-item` region's ranges and binds Enter, Tab and Shift+Tab on it, in markdown-mode, so in
;; a list those keys reach these commands ahead of the Language's own (`table-enter`, `table-tab`,
;; `table-shift-tab`, which modes.rkt binds by NAME). Outside a list the Language's commands run,
;; and fall through to the core ones (`newline-and-indent`, `indent-or-insert`, `outdent-lines`).
;; `markdown-indent` and `markdown-outdent` apply only in list text (their #:when), so the palette
;; dims them elsewhere; `markdown-enter` also serves Enter in Formatted headings and quotes, through
;; `table-enter`, so it keeps its fall-through to the plain Newline.
;;
;; They read the note through rackmac/api (md-doc.rkt), so they work on a note in the text
;; engine (G3).
(require "../../buffer-api.rkt" "../../command.rkt" "../../editor.rkt" "md-doc.rkt" "md-view-commands.rkt"
         (only-in "md-view.rkt" markdown-view)
         (only-in "../../buffer.rkt" region-keymap set-region-label!)
         (only-in "../../keymap.rkt" keymap-bind!)
         "../../../rackmac-markdown/main.rkt")

;; Enter in Formatted, where a heading's `## ` and a quote's `> ` are hidden (the old UI design §5.3 (git history)), as a
;; word processor does: at a heading's text start an empty paragraph goes above (the heading
;; stays); in the middle the heading splits into two headings; at its end, the plain Newline (a
;; paragraph). In a quote the new line is in the quote; on an empty quote line, the quote ends.
;; (values edits caret), or #f #f for the plain Newline.
(define (formatted-enter-edits b doc s)
  (define ln (buffer-position->line s b))
  (define ls (buffer-line-start ln b))
  (define le (buffer-line-end ln b))
  (define line (buffer-substring ls le b))
  (define leaf (block-at doc s))
  (define hm (regexp-match #px"^ {0,3}#{1,6}(?:[ \t]+|$)" line))
  (define qm (regexp-match #px"^(?: {0,3}>[ ]?)+" line))
  (cond
    [(and hm (heading? leaf) (not (heading-setext? leaf)) (= (block-start leaf) ls))
     (define plen (string-length (car hm)))
     (define rest (substring line (- (min (max s (+ ls plen)) le) ls)))
     (cond
       [(<= s (+ ls plen)) (values (list (edit ls ls "\n")) (add1 s))]
       [(regexp-match? #px"^[ \t]*$" rest) (values #f #f)]
       [else
        (define prefix (string-append (regexp-replace #px"[ \t]+$" (car hm) "") " "))
        (values (list (edit s s (string-append "\n" prefix))) (+ s 1 (string-length prefix)))])]
    [(and qm (or (paragraph? leaf) (not leaf) (block-quote? leaf)))
     (define q (car qm))
     (cond
       [(regexp-match? #px"^[ \t]*$" (substring line (string-length q)))   ; an empty quote line: end the quote
        (values (list (edit ls le "")) ls)]
       [(paragraph? leaf) (values (list (edit s s (string-append "\n" q))) (+ s 1 (string-length q)))]
       [else (values #f #f)])]
    [else (values #f #f)]))

;; `list-enter-edits` doubles as the "is this position inside a list item's text" test: it
;; returns #f edits exactly when `pos` is outside one (edits.rkt's own contract).
(define (in-list-item? doc pos)
  (define-values (edits caret) (list-enter-edits doc pos))
  (and edits #t))

;; Tab's and Shift+Tab's #:when: an editable note whose selection starts in a list item's text.
(define (markdown-list-editable?)
  (and (markdown-text-editable?)
       (let ([b (current-buffer)])
         (define-values (s e) (selection-range b))
         (in-list-item? (current-md-document b) s))))

;; ---- the list-item region ----------------------------------------------------------------------
;; The range of the list item whose text holds the caret, by list-enter-edits' rule: the innermost
;; block is a list item, or a paragraph or heading directly in one. Not a code block, table or quote
;; inside an item: Enter, Tab and Shift+Tab there keep their own meaning (tests/md-lists-test.rkt
;; checks this against in-list-item? at every position of a set of notes).
(define (list-item-range st nodes pos)
  (define (kind n) (structure-node-kind st n))
  (cond
    [(null? nodes) #f]
    [(eq? (kind (car nodes)) 'list-item) (structure-node-range st (car nodes))]
    [(and (memq (kind (car nodes)) '(paragraph heading))
          (pair? (cdr nodes))
          (eq? (kind (cadr nodes)) 'list-item))
     (structure-node-range st (cadr nodes))]
    [else #f]))

(register-region-provider! 'list-item list-item-range #:mode 'markdown-mode)
(set-region-label! 'list-item "In a list")   ; the Keyboard Shortcuts dialog's heading for these keys
(let ([km (region-keymap 'list-item 'markdown-mode)])
  (keymap-bind! km "Enter" 'markdown-enter)
  (keymap-bind! km "Tab" 'markdown-indent)
  (keymap-bind! km "Shift-Tab" 'markdown-outdent))

(define-command (markdown-enter)
  #:title "Continue List" #:aliases ("list enter" "continue list" "end list")
  #:help "Continue the current list item; on an empty item, end the list."
  #:when markdown-text-editable?
  (define b (current-buffer))
  (cond
    [(not (markdown-text? b)) (run-command 'newline-and-indent)]
    [else
     (define-values (s e) (selection-range b))
     (define doc (current-md-document b))
     (define-values (edits caret)
       (let-values ([(edits caret) (if (= s e) (list-enter-edits doc s) (values #f #f))])
         (if (or edits (not (= s e)) (not (eq? (markdown-view b) 'formatted)))
             (values edits caret)
             (formatted-enter-edits b doc s))))
     (cond
       [edits (apply-md-edits! b edits) (set-buffer-selection! caret caret b)]
       [else (run-command 'newline-and-indent)])]))

(define-command (markdown-indent)
  #:title "Indent List Item" #:aliases ("indent list item" "demote list item")
  #:help "Indent the selected list items one level."
  #:when markdown-list-editable?
  (shift-list-items! indent-list-edits))

(define-command (markdown-outdent)
  #:title "Outdent List Item" #:aliases ("outdent list item" "promote list item")
  #:help "Outdent the selected list items one level."
  #:when markdown-list-editable?
  (shift-list-items! outdent-list-edits))

;; Indent or outdent the list items the selection touches; nothing outside list text (run by name
;; there, as a recording replayed elsewhere does, it leaves the note as it is).
(define (shift-list-items! list-edits)
  (define b (current-buffer))
  (when (markdown-text? b)
    (define-values (s e) (selection-range b))
    (define doc (current-md-document b))
    (when (in-list-item? doc s)
      (define edits (list-edits doc s e))
      (when (pair? edits)
        (define ns (map-position edits s 'after)) (define ne (map-position edits e 'before))
        (apply-md-edits! b edits)
        (set-buffer-selection! ns ne b)))))
