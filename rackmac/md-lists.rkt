#lang racket/base
;; Enter, Tab and Shift+Tab in Markdown lists (#337, docs/UI-DESIGN.md §2.2 and §2.4): Enter
;; continues the current bullet, number (renumbering) or checklist item, and ends the list on an
;; empty item; Tab and Shift+Tab indent and outdent a list item. Bound ahead of the global
;; "Enter"/"Tab"/"Shift-Tab" commands by markdown-mode's own keymap (modes.rkt binds these
;; command NAMES, so it never needs to require this module -- see its comment), so outside a
;; list item, and outside Markdown altogether, they fall through to the existing commands
;; (`newline-and-indent`, `indent-or-insert`, `outdent-lines`) unchanged.
;;
;; They read the note through rackmac/api (md-doc.rkt), so they work on a note in the text
;; engine (G3), whose Language binds the same keys (lang-markdown-engine.rkt).
(require "buffer-api.rkt" "command.rkt" "editor.rkt" "md-doc.rkt" "md-view-commands.rkt"
         (only-in "md-view.rkt" markdown-view)
         "../rackmac-markdown/main.rkt")

;; Enter in Formatted, where a heading's `## ` and a quote's `> ` are hidden (UI-DESIGN §5.3), as a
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
  #:help "Indent the selected list items one level, or the editor's normal Tab elsewhere."
  #:when markdown-text-editable?
  (define b (current-buffer))
  (cond
    [(not (markdown-text? b)) (run-command 'indent-or-insert)]
    [else
     (define-values (s e) (selection-range b))
     (define doc (current-md-document b))
     (cond
       [(in-list-item? doc s)
        (define edits (indent-list-edits doc s e))
        (when (pair? edits)
          (define ns (map-position edits s 'after)) (define ne (map-position edits e 'before))
          (apply-md-edits! b edits)
          (set-buffer-selection! ns ne b))]
       [else (run-command 'indent-or-insert)])]))

(define-command (markdown-outdent)
  #:title "Outdent List Item" #:aliases ("outdent list item" "promote list item")
  #:help "Outdent the selected list items one level, or the editor's normal Shift+Tab elsewhere."
  #:when markdown-text-editable?
  (define b (current-buffer))
  (cond
    [(not (markdown-text? b)) (run-command 'outdent-lines)]
    [else
     (define-values (s e) (selection-range b))
     (define doc (current-md-document b))
     (cond
       [(in-list-item? doc s)
        (define edits (outdent-list-edits doc s e))
        (when (pair? edits)
          (define ns (map-position edits s 'after)) (define ne (map-position edits e 'before))
          (apply-md-edits! b edits)
          (set-buffer-selection! ns ne b))]
       [else (run-command 'outdent-lines)])]))
