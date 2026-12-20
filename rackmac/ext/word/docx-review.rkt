#lang racket/base
;; Track Changes for Word documents (docs/RICH-DOCUMENTS-DESIGN.md §4.4, rd-review-ui #498): the
;; commands, with Word's names, for moving through a document's tracked changes and resolving them, in a
;; toolbar group shown only on a .docx tab, an Edit ▸ Track Changes submenu, and the palette. Docling has
;; no tracked changes in its format, so its pages get no such group. The group is not called "Review":
;; that word names the read-only toggle for code (docs/UI-DESIGN.md §2.7).
;;
;; - Next Change and Previous Change select a change and scroll to it; they work on a read-only tab.
;; - Accept and Reject resolve the change at the selection (every change it touches, or the one around
;;   the caret) through the core (rackmac-docx/ops.rkt `accept`, `reject`), as one undo step, then move to
;;   the next change, as Word's Accept and Move to Next does. Accept All and Reject All resolve every
;;   change. They change the document, so they need a tab that is not read-only: dimmed while it is, the
;;   status bar saying why. Save stays explicit and keeps rd-save's refusals.
;; - Markup: All Markup is the view; Simple Markup, No Markup and Original need a projection per markup
;;   and wait on the owner (#445), so they show dimmed.
;; - Track Changes itself (recording edits as revisions, #497) is the first item of the group and of the
;;   submenu, a checked item (⇧⌘E, as Word's Mac has it) with "Track Changes" in the status bar while on.
(require racket/class racket/list racket/string
         "../../command.rkt" "../../editor.rkt" "../../toolbar.rkt" "../../menu-registry.rkt" "../../hook.rkt" "docx-document.rkt" "../../status.rkt"
         (only-in "docx-format.rkt" docx-keymap)
         (only-in "../../document-kind.rkt" docx-document?)
         (only-in "docx-lib.rkt" projection-suggestions suggestion-start suggestion-end
                  [accept docx-accept] [reject docx-reject]))
(provide docx-changes change-at next-change previous-change
         (struct-out change) markup-choices)

;; ---- the changes, as positions ------------------------------------------------------------------

;; A tracked change in document d: its range of positions, its suggestion, and its range as locators
;; (what the core's accept and reject take).
(struct change (start end suggestion range) #:transparent)

;; d's changes in document order (the projection lists them so), each with positions.
(define (docx-changes d)
  (for*/list ([s (in-list (projection-suggestions (send d get-projection)))]
              [a (in-value (and (suggestion-start s) (send d locator->position (suggestion-start s))))]
              [b (in-value (and (suggestion-end s) (send d locator->position (suggestion-end s))))]
              #:when (and a b))
    (change (min a b) (max a b) s (cons (suggestion-start s) (suggestion-end s)))))

;; The change the selection [s, e] is on: one it overlaps, or one around the caret; #f if none.
(define (change-at d [s (send d get-start-position)] [e (send d get-end-position)])
  (for/first ([c (in-list (docx-changes d))]
              #:when (if (= s e) (<= (change-start c) s (change-end c)) (and (< s (change-end c)) (< (change-start c) e))))
    c))

(define (same? c s e) (and (= (change-start c) s) (= (change-end c) e)))

;; The change after the selection [s, e] (one starting at or after its end, else after its start), or
;; #f when there is none after it.
(define (next-change d s e)
  (define cs (filter (lambda (c) (not (same? c s e))) (docx-changes d)))
  (or (for/first ([c (in-list cs)] #:when (>= (change-start c) e)) c)
      (for/first ([c (in-list cs)] #:when (> (change-start c) s)) c)))
(define (previous-change d s e)
  (define cs (reverse (filter (lambda (c) (not (same? c s e))) (docx-changes d))))
  (or (for/first ([c (in-list cs)] #:when (<= (change-end c) s)) c)
      (for/first ([c (in-list cs)] #:when (< (change-start c) s)) c)))

;; ---- applicability ------------------------------------------------------------------------------

(define (the-docx) (and (docx-document?) (docx-document-of (current-buffer))))   ; not under the start screen
(define (has-changes?) (let ([d (the-docx)]) (and d (pair? (docx-changes d)))))
(define (editable? d) (and d (not (send d read-only-reason))))
(define (can-resolve-here?) (let ([d (the-docx)]) (and (editable? d) (change-at d) #t)))
(define (can-resolve-all?) (let ([d (the-docx)]) (and (editable? d) (pair? (docx-changes d)))))

;; Selects change c in d and brings it into view (the Comments panel follows the selection).
(define (select-change! d c)
  (send d set-position (change-start c) (change-end c))
  (send d take-focus!))

;; ---- moving -------------------------------------------------------------------------------------

(define (go! direction)
  (define d (the-docx))
  (cond
    [(or (not d) (null? (docx-changes d))) (message "This document has no tracked changes.")]
    [else (go-in! d direction)]))
(define (go-in! d direction)
  (define s (send d get-start-position))
  (define e (send d get-end-position))
  (define c (if (eq? direction 'next) (next-change d s e) (previous-change d s e)))
  (define cs (docx-changes d))
  (cond
    [c (select-change! d c)]
    [else                                  ; Word offers to continue from the other end
     (select-change! d (if (eq? direction 'next) (first cs) (last cs)))
     (message (if (eq? direction 'next)
                  "Reached the end of the document; continued from the first change."
                  "Reached the start of the document; continued from the last change."))]))

(define-command (docx-next-change)
  #:title "Next Change" #:icon "arrow-down"
  #:aliases ("next change" "next revision" "next tracked change" "next redline")
  #:help "Select the next tracked change in this Word document."
  #:when has-changes?
  (go! 'next))

(define-command (docx-previous-change)
  #:title "Previous Change" #:icon "arrow-up"
  #:aliases ("previous change" "previous revision" "previous tracked change" "previous redline")
  #:help "Select the previous tracked change in this Word document."
  #:when has-changes?
  (go! 'previous))

;; ---- resolving ----------------------------------------------------------------------------------

;; Runs the core's accept or reject on target in d as one undo step; #t when the document changed.
(define (resolve! d mode target)
  (send d apply-op! (lambda (st) ((if (eq? mode 'accept) docx-accept docx-reject) st target))))

;; Accept or Reject at the selection: every change the selection touches (the change around the caret
;; when nothing is selected), then on to the next change.
(define (resolve-here! mode)
  (define d (the-docx))
  (define c (and d (change-at d)))
  (cond
    [(not c) (message "There is no tracked change at the selection.")]
    [(send d read-only-reason) => (lambda (why) (message "~a" why))]
    [else (resolve-at! d c mode)]))
(define (resolve-at! d c mode)
  (define s (send d get-start-position))
  (define e (send d get-end-position))
  (define target (if (and (< s e) (send d selection-locator)) (send d selection-locator) (change-range c)))
  (define from (min s (change-start c)))
  (when (resolve! d mode target)
    (define next (for/first ([n (in-list (docx-changes d))] #:when (>= (change-start n) from)) n))
    (cond
      [next (select-change! d next)]
      [else (send d set-position from from)
            (message (if (null? (docx-changes d)) "No tracked changes are left in this document."
                         "That was the last change; earlier ones remain."))])))

(define (resolve-all! mode)
  (define d (the-docx))
  (define n (if d (length (docx-changes d)) 0))
  (when (and (> n 0) (not (send d read-only-reason)) (resolve! d mode 'all))
    (message "~a ~a tracked change~a." (if (eq? mode 'accept) "Accepted" "Rejected") n (if (= n 1) "" "s"))))

(define-command (docx-accept-change)
  #:title "Accept" #:icon "check"
  #:aliases ("accept change" "accept revision" "accept and move to next" "accept tracked change")
  #:help "Accept the tracked change at the selection, then go to the next one."
  #:when can-resolve-here?
  (resolve-here! 'accept))

(define-command (docx-reject-change)
  #:title "Reject" #:icon "x"
  #:aliases ("reject change" "reject revision" "reject and move to next" "reject tracked change")
  #:help "Reject the tracked change at the selection, then go to the next one."
  #:when can-resolve-here?
  (resolve-here! 'reject))

(define-command (docx-accept-all)
  #:title "Accept All"
  #:aliases ("accept all changes" "accept all revisions" "accept all tracked changes")
  #:help "Accept every tracked change in this Word document."
  #:when can-resolve-all?
  (resolve-all! 'accept))

(define-command (docx-reject-all)
  #:title "Reject All"
  #:aliases ("reject all changes" "reject all revisions" "reject all tracked changes")
  #:help "Reject every tracked change in this Word document."
  #:when can-resolve-all?
  (resolve-all! 'reject))

;; Track Changes, the recording of edits (rd-track, #497): on, the typing, deleting, Return and formatting
;; the person does are recorded as w:ins, w:del and w:rPrChange by the `author-name` with the time
;; (§3.3); off, they edit the text directly. The state belongs to the document (its tab), is not saved
;; in the file, and starts off; accepting, rejecting and comments are the same either way, as in Word.
;; Dimmed with the tab's typing: it is the mode of editing, so where nothing can be edited there is
;; nothing to record.
(define (can-track?) (let ([d (the-docx)]) (and (editable? d) (not (send d typing-refusal)) #t)))
(define (tracking?) (let ([d (the-docx)]) (and d (send d track-changes?) #t)))
(define-command (docx-track-changes)
  #:title "Track Changes" #:category "Edit" #:keys ("Mod-Shift-e") #:key-keymap docx-keymap
  #:aliases ("track changes" "turn on track changes" "turn off track changes" "record changes" "redline mode")
  #:help "Record your edits in this Word document as tracked changes by you, as Word does; choose it again to edit without recording."
  #:when can-track? #:checked tracking?
  (define d (the-docx))
  (when (and d (can-track?))
    (send d set-track-changes! (not (send d track-changes?)))
    (message (if (send d track-changes?)
                 "Track Changes is on: your edits are recorded as changes by you."
                 "Track Changes is off: your edits are made directly."))))

;; "Track Changes" in the status bar while the document records; a click turns it off.
(add-status-segment! 'track-changes
  (lambda () (and (docx-document?) (tracking?) "Track Changes"))
  #:command 'docx-track-changes
  #:hint "Track Changes is on: your edits are recorded as changes by you. Click to turn it off."
  #:priority 70)

;; ---- markup ---------------------------------------------------------------------------------------

(define markup-choices '(docx-markup-all docx-markup-simple docx-markup-none docx-markup-original))

(define-command (docx-markup-all)
  #:title "All Markup"
  #:aliases ("all markup" "show all markup" "show redline")
  #:help "Show insertions underlined and deletions struck through, in each author's colour."
  #:when the-docx #:checked (lambda () #t)
  (message "All Markup is how Rackmac shows Word documents."))

(define-syntax-rule (define-markup-later name title aliases help)
  (define-command (name)
    #:title title #:aliases aliases
    #:help (string-append help " Not available yet: it waits on a decision about how the view hides text (#445).")
    #:when (lambda () #f)
    (void)))
(define-markup-later docx-markup-simple "Simple Markup" ("simple markup" "clean view")
  "Show the document as it reads with every change accepted, with a mark where changes are.")
(define-markup-later docx-markup-none "No Markup" ("no markup" "final")
  "Show the document as it reads with every change accepted.")
(define-markup-later docx-markup-original "Original" ("original" "original document")
  "Show the document as it read before the changes.")

;; The Markup button's backing command (as md-toolbar.rkt's heading-menu is for the Heading button).
(define-command (docx-markup-menu)
  #:title "Markup" #:aliases ("markup" "display for review" "markup view")
  #:help "Choose how tracked changes are shown: All Markup, Simple Markup, No Markup or Original."
  #:when the-docx
  (message "All Markup is shown; Simple Markup, No Markup and Original are not available yet."))

;; ---- the toolbar group, the menu ----------------------------------------------------------------

(add-toolbar-item! 'docx-track-changes #:group 'track-changes #:mode 'docx-mode #:edits? #t #:label "Track")
(for ([c '(docx-previous-change docx-next-change docx-accept-change docx-reject-change)])
  (add-toolbar-item! c #:group 'track-changes #:mode 'docx-mode
                     #:edits? (and (memq c '(docx-accept-change docx-reject-change)) #t)))
(add-toolbar-item! 'docx-markup-menu #:group 'track-changes #:mode 'docx-mode #:items markup-choices #:label "M▾")
;; The reviewing pane, as Word's Review tab has one: the Comments panel lists every change, with a
;; filter per author (annotation-panel.rkt).
(add-toolbar-item! 'toggle-comments #:group 'track-changes #:mode 'docx-mode)

;; Edit ▸ Track Changes ▸, in a group of its own (60) after Insert Date and New Comment…, on the bar only
;; for a Word document: a group that belongs to one kind (docs/UI-DESIGN.md §2.10.1, #528).
(define menu-groups
  '((docx-track-changes)
    (docx-next-change docx-previous-change)
    (docx-accept-change docx-reject-change docx-accept-all docx-reject-all)
    (docx-markup-all docx-markup-simple docx-markup-none docx-markup-original)))
(define (populate-track-changes! m)
  (for ([g (in-list menu-groups)] [i (in-naturals)])
    (when (> i 0) (new separator-menu-item% [parent m]))
    (for ([name (in-list g)])
      (define c (find-command name))
      (define item
        (if (command-checked c)
            (new checkable-menu-item% [label (command-menu-label name)] [parent m] [checked (command-checked? c)]
                 [callback (lambda (i e) (run-command/safe name))])
            (new menu-item% [label (command-menu-label name)] [parent m]
                 [callback (lambda (i e) (run-command/safe name))])))
      (send item enable (command-enabled? c)))))
(register-submenu! "Track Changes" #:menu "Edit" #:menu-order 60 #:eager? #t populate-track-changes!)
(register-menu-group-scope! "Edit" 6 docx-document?)

(require (only-in racket/gui/base separator-menu-item% menu-item% checkable-menu-item%))
