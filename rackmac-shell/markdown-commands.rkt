#lang racket/base
;; What a person does to a Markdown note beside typing: bold, headings, lists, and Enter, which goes on with a list. Each is one
;; step of undo, in both views of the note. rackmac-markdown works out the edits from the note's tree; here they become commands
;; with their menu, keys and buttons.
(provide add-markdown-commands!)
(require racket/list racket/string
         (only-in "../rally/rally/editor.rkt" rope-line-string rope-offset->line rope-ref-string sel-range-from sel-range-to selection-cursor
                  selection-main selection-single)
         (except-in "../rackmac-kernel/main.rkt" register! define-command) "markdown-as-shell.rkt" (prefix-in md: "../rackmac-markdown/main.rkt")
         (only-in "../rackmac-kernel/part/text.rkt" document-text)
         (only-in "commands.rkt" edit-document! text-edits-type) "menus.rkt" "workspace.rkt" "markdown-parse.rkt"
         (only-in "../rackmac-markdown/outline.rkt" builtin-workflow outline-item parse-item-line) (only-in "date-words.rkt" due-in-numbers today) (only-in "note-tasks.rkt" line-edits))

(define here (in-kind 'markdown))
(define (in-note? ctx)
  (and (context-view ctx) (context-record ctx) (eq? (document-record-kind (context-record ctx)) 'markdown)))

;; ---- edits --------------------------------------------------------------------------

(define (view-now ctx) (view-of (context-workspace ctx) (context-view ctx)))
(define (selected ctx)
  (define range (selection-main (or (view-state-selection (view-now ctx)) (selection-cursor 0))))
  (values (sel-range-from range) (sel-range-to range)))
(define (plain e) (list (md:edit-start e) (md:edit-end e) (md:edit-text e)))

;; The edits, and the view's selection after them; with #f the one there is moves with the text.
(define (changed ctx edits selection label)
  (unless (null? edits)
    (edit-document! ctx (map plain edits) #:label label)
    (when selection (arrange! (view-change (context-view ctx) (with-view (view-now ctx) #:selection selection))))))

(define (toggle-style ctx kind label)
  (define-values (from to) (selected ctx))
  (define-values (edits new-from new-to) (md:toggle-emphasis-edits (parsed (context-value ctx)) from to kind))
  (changed ctx edits (selection-single new-from new-to) label))

;; edits-for: (tree from to) -> edits of the lines selected. mark: what an empty line gets, for which a tree has nothing.
(define (change-lines ctx edits-for mark label)
  (define-values (from to) (selected ctx))
  (define value (context-value ctx))
  (define found (edits-for (parsed value) from to))
  (define edits
    (if (and (null? found) (= from to) (string=? (string-trim (line-at value from)) "") (not (string=? mark "")))
        (list (md:edit from from mark))
        found))
  (changed ctx edits (and (= from to) (selection-cursor (md:map-position edits from 'after))) label))
(define (line-at value position)
  (define text (document-text value))
  (rope-line-string text (rope-offset->line text position)))

(define (set-heading ctx level label)
  (change-lines ctx (lambda (tree from to) (md:set-heading-level-edits tree from to level))
                (if (zero? level) "" (string-append (make-string level #\#) " ")) label))
(define (toggle-list ctx kind mark label)
  (change-lines ctx (lambda (tree from to) (md:toggle-list-edits tree from to kind)) mark label))

;; ---- the commands -----------------------------------------------------------------------------------

(define (add-markdown-commands!)
(void (register! 'menu 'format (menu-title "F&ormat" 25) #:scope here))

;; A command of the Format menu: its name, the group and place there, its keys or #f, title and help.
(define-syntax-rule (define-format-command (name argument ...) group order keys title help body)
  (begin
    (define-command (name argument ...) #:title title #:help help #:applies in-note? #:scope here body)
    (void (register! 'menu-item 'name (menu-item 'name 'format group order) #:scope here))
    (when keys (void (register! 'key-binding (key-chord keys) (invocation-template 'name '()) #:scope here)))))

(define-format-command (bold) 10 10 "Mod+B" "&Bold" "Makes the selected words bold, or no longer bold."
  (toggle-style ctx 'strong "Bold"))
(define-format-command (italic) 10 20 "Mod+I" "&Italic" "Makes the selected words italic, or no longer italic."
  (toggle-style ctx 'emph "Italic"))
(define-format-command (strikethrough) 10 30 #f "&Strikethrough" "Strikes the selected words through, or no longer."
  (toggle-style ctx 'strike "Strikethrough"))
(define-format-command (inline-code) 10 40 "Mod+Shift+C" "Inline &Code" "Shows the selected words as code, or no longer."
  (toggle-style ctx 'code "Inline Code"))

(define-format-command (heading-1) 20 10 "Mod+Alt+1" "Heading &1" "Makes the selected lines headings of the first level."
  (set-heading ctx 1 "Heading 1"))
(define-format-command (heading-2) 20 20 "Mod+Alt+2" "Heading &2" "Makes the selected lines headings of the second level."
  (set-heading ctx 2 "Heading 2"))
(define-format-command (heading-3) 20 30 "Mod+Alt+3" "Heading &3" "Makes the selected lines headings of the third level."
  (set-heading ctx 3 "Heading 3"))
(define-format-command (body-text) 20 40 "Mod+Alt+0" "Body &Text" "Makes the selected headings ordinary text."
  (set-heading ctx 0 "Body Text"))

(define-format-command (bulleted-list) 30 10 "Mod+Shift+8" "B&ulleted List" "Makes the selected lines a bulleted list, or ordinary text again."
  (toggle-list ctx 'bullet "- " "Bulleted List"))
(define-format-command (numbered-list) 30 20 "Mod+Shift+7" "&Numbered List" "Makes the selected lines a numbered list, or ordinary text again."
  (toggle-list ctx 'ordered "1. " "Numbered List"))
(define-format-command (checklist) 30 30 "Mod+Shift+L" "Check&list" "Makes the selected lines a list with checkboxes, or ordinary text again."
  (toggle-list ctx 'task "- [ ] " "Checklist"))
(define-format-command (quote-lines) 30 40 "Mod+Shift+9" "&Quote" "Makes the selected lines a quotation, or ordinary text again."
  (change-lines ctx md:toggle-quote-edits "> " "Quote"))
(define-format-command (indent-item) 40 20 "Mod+]" "Inc&rease List Level" "Moves the selected items of a list one level in."
  (change-lines ctx md:indent-list-edits "" "Increase List Level"))
(define-format-command (outdent-item) 40 30 "Mod+[" "D&ecrease List Level" "Moves the selected items of a list one level out."
  (change-lines ctx md:outdent-list-edits "" "Decrease List Level"))

(for ([button (in-list '((bold text-bold 10) (italic text-italic 20) (bulleted-list text-bullet-list 30)))])
  (void (register! 'toolbar-item (first button) (toolbar-item (first button) (second button) 30 (third button)) #:scope here)))
(void (register! 'menu-item 'context-bold (menu-item 'bold 'context 30 10) #:scope here)
      (register! 'menu-item 'context-italic (menu-item 'italic 'context 30 20) #:scope here))

;; ---- Enter ------------------------------------------------------------------------------------------

;; Typing in a note is the shell's edit-text but for one thing: a line break in a list begins the next item, or ends the list
;; where the item is empty. Only a line that may be in a list is looked at in the tree.
(define may-be-item #px"^(?:[ \t>]*(?:[-+*]|[0-9]{1,9}[.)])(?:[ \t]|$)|[ \t]+[^ \t])")
(define-command (edit-text [edits text-edits-type] [version number-type #:optional])
  #:title "Type" #:help "Changes the text as it was typed, pasted or deleted, and goes on with a list at Enter."
  #:applies in-note? #:scope here
  (let*-values ([(now) (document-record-version (context-record ctx))]
                [(value) (context-value ctx)]
                [(place) (and (or (not version) (= version now)) (line-break-place edits))]
                [(item-edits caret)
                 (if (and place (regexp-match? may-be-item (line-at value place)))
                     (md:list-enter-edits (parsed value) place)
                     (values #f #f))]
                [(due) (if item-edits (due-edits value place) '())])
    (if item-edits
        (changed ctx (append due item-edits) (selection-cursor (+ caret (for/sum ([e (in-list due)]) (- (string-length (md:edit-text e)) (- (md:edit-end e) (md:edit-start e))))))
                 "New List Item")
        (edit-document! ctx edits #:base (or version now) #:label "Typing" #:typing? #t))))
;; A day typed in words becomes a date when the line of a task is finished: `due friday`.
(define (due-edits value place)
  (define line (line-at value place))
  (define at (- place (string-length line)))           ; where the line starts, when the place is its end
  (define ends? (let ([text (document-text value)]) (and (>= at 0) (string=? (rope-ref-string text at place) line))))
  (define new (and ends? (regexp-match? #px"^[ \t>]*(?:[-+*]|[0-9]{1,9}[.)])[ \t]+\\[[ /]\\]" line) (due-in-numbers line (today))))
  (if new (for/list ([e (in-list (line-edits (outline-item 1 at (parse-item-line line) builtin-workflow '() '() '()) (parse-item-line new)))]) (apply md:edit e)) '()))
;; Where a single line break is put in, when that is all the edits do.
(define (line-break-place edits)
  (and (= (length edits) 1) (equal? (rest (first edits)) (list (first (first edits)) "\n")) (first (first edits))))
(void))
