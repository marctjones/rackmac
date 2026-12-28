#lang rackmac/part
;; What a person does to a Markdown note beside typing: bold, headings, lists, and Enter, which goes on with a list. Each is one step of undo, in both views of the note.
;; rackmac-markdown works out the edits from the note's tree; here they become commands with their menu, keys and buttons.
(require racket/list racket/string rackmac/days rackmac/markdown rackmac/shell rackmac/text "editing.rkt")
(provide add-formatting!)

(define (add-formatting!)
  (register! 'menu 'format (menu-title "F&ormat" 25) #:scope here)
  ;; its name, the group and place in the menu, its keys or #f, title and help
  (define (add! name group order keys title help run)
    (register! 'command name (make-command name run #:title title #:help help #:applies in-note?) #:scope here)
    (register! 'menu-item name (menu-item name 'format group order) #:scope here)
    (when keys (register! 'key-binding (key-chord keys) (invocation-template name '()) #:scope here)))

  (add! 'bold 10 10 "Mod+B" "&Bold" "Makes the selected words bold, or no longer bold." (toggles-style 'strong "Bold"))
  (add! 'italic 10 20 "Mod+I" "&Italic" "Makes the selected words italic, or no longer italic." (toggles-style 'emph "Italic"))
  (add! 'strikethrough 10 30 #f "&Strikethrough" "Strikes the selected words through, or no longer." (toggles-style 'strike "Strikethrough"))
  (add! 'inline-code 10 40 "Mod+Shift+C" "Inline &Code" "Shows the selected words as code, or no longer." (toggles-style 'code "Inline Code"))

  (add! 'heading-1 20 10 "Mod+Alt+1" "Heading &1" "Makes the selected lines headings of the first level." (sets-heading 1 "Heading 1"))
  (add! 'heading-2 20 20 "Mod+Alt+2" "Heading &2" "Makes the selected lines headings of the second level." (sets-heading 2 "Heading 2"))
  (add! 'heading-3 20 30 "Mod+Alt+3" "Heading &3" "Makes the selected lines headings of the third level." (sets-heading 3 "Heading 3"))
  (add! 'body-text 20 40 "Mod+Alt+0" "Body &Text" "Makes the selected headings ordinary text." (sets-heading 0 "Body Text"))

  (add! 'bulleted-list 30 10 "Mod+Shift+8" "B&ulleted List" "Makes the selected lines a bulleted list, or ordinary text again." (toggles-list 'bullet "- " "Bulleted List"))
  (add! 'numbered-list 30 20 "Mod+Shift+7" "&Numbered List" "Makes the selected lines a numbered list, or ordinary text again." (toggles-list 'ordered "1. " "Numbered List"))
  (add! 'checklist 30 30 "Mod+Shift+L" "Check&list" "Makes the selected lines a list with checkboxes, or ordinary text again." (toggles-list 'task "- [ ] " "Checklist"))
  (add! 'quote-lines 30 40 "Mod+Shift+9" "&Quote" "Makes the selected lines a quotation, or ordinary text again." (changes-lines md:toggle-quote-edits "> " "Quote"))
  (add! 'indent-item 40 20 "Mod+]" "Inc&rease List Level" "Moves the selected items of a list one level in." (changes-lines md:indent-list-edits "" "Increase List Level"))
  (add! 'outdent-item 40 30 "Mod+[" "D&ecrease List Level" "Moves the selected items of a list one level out." (changes-lines md:outdent-list-edits "" "Decrease List Level"))

  (for ([button (in-list '((bold text-bold 10) (italic text-italic 20) (bulleted-list text-bullet-list 30)))])
    (register! 'toolbar-item (first button) (toolbar-item (first button) (second button) 30 (third button)) #:scope here))
  (register! 'menu-item 'context-bold (menu-item 'bold 'context 30 10) #:scope here)
  (register! 'menu-item 'context-italic (menu-item 'italic 'context 30 20) #:scope here)
  (register! 'line-break 'markdown next-item #:scope here))

;; ---- edits ------------------------------------------------------------------------------------------

;; The edits, and what is selected after them, from and to; with #f that moves with the text.
(define (changed! ctx edits from to label)
  (unless (null? edits)
    (change! ctx edits #:label label)
    (when from (select! ctx from to))))

(define ((toggles-style kind label) ctx)
  (define-values (from to) (selected ctx))
  (define-values (edits new-from new-to) (md:toggle-emphasis-edits (tree-in ctx) from to kind))
  (changed! ctx edits new-from new-to label))

;; edits-for: (tree from to) -> edits of the lines selected. mark: what an empty line gets, for which a tree has nothing.
(define ((changes-lines edits-for mark label) ctx)
  (define-values (from to) (selected ctx))
  (define found (edits-for (tree-in ctx) from to))
  (define caret? (= from to))
  (define edits
    (if (and (null? found) caret? (string=? (string-trim (line-at (context-value ctx) from)) "") (not (string=? mark "")))
        (list (md:edit from from mark))
        found))
  (define at (and caret? (md:map-position edits from 'after)))
  (changed! ctx edits at at label))
(define (line-at value position)
  (define text (document-text value))
  (rope-line-string text (rope-offset->line text position)))

(define (sets-heading level label)
  (changes-lines (lambda (tree from to) (md:set-heading-level-edits tree from to level))
                 (if (zero? level) "" (string-append (make-string level #\#) " ")) label))
(define (toggles-list kind mark label)
  (changes-lines (lambda (tree from to) (md:toggle-list-edits tree from to kind)) mark label))

;; ---- Enter ------------------------------------------------------------------------------------------

;; A line break in a list begins the next item, or ends the list where the item is empty. Only a line that may be in a list is looked at in the tree.
(define may-be-item #px"^(?:[ \t>]*(?:[-+*]|[0-9]{1,9}[.)])(?:[ \t]|$)|[ \t]+[^ \t])")
(define (next-item record place)
  (define value (document-record-value record))
  (define-values (item-edits caret)
    (if (regexp-match? may-be-item (line-at value place)) (md:list-enter-edits (parsed value) place) (values #f #f)))
  (define due (if item-edits (due-edits value place) '()))
  (and item-edits
       (line-break (for/list ([e (in-list (append due item-edits))]) (list (md:edit-start e) (md:edit-end e) (md:edit-text e)))
                   (+ caret (for/sum ([e (in-list due)]) (- (string-length (md:edit-text e)) (- (md:edit-end e) (md:edit-start e)))))
                   "New List Item")))
;; A day typed in words becomes a date when the line of a task is finished: `due friday`.
(define (due-edits value place)
  (define line (line-at value place))
  (define at (- place (string-length line)))           ; where the line starts, when the place is its end
  (define ends? (and (>= at 0) (string=? (rope-ref-string (document-text value) at place) line)))
  (define new (and ends? (regexp-match? #px"^[ \t>]*(?:[-+*]|[0-9]{1,9}[.)])[ \t]+\\[[ /]\\]" line) (due-in-numbers line (today))))
  (if new (for/list ([e (in-list (line-edits (outline-item 1 at (parse-item-line line) builtin-workflow '() '() '()) (parse-item-line new)))]) (apply md:edit e)) '()))
