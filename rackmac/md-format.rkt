#lang racket/base
;; Formatting commands for notes (#335, docs/UI-DESIGN.md §2.3-2.4): Bold, Italic, Inline Code,
;; Strikethrough, Insert Link, Heading 1-3, Body Text, Bulleted/Numbered/Checklist, Quote and
;; Mark Done. Office shortcuts; toggle semantics on the selection or the word at the caret,
;; computed by rackmac-markdown/edits.rkt and applied as one undo step (md-doc.rkt). They work
;; the same in the Formatted and Markdown Source views (md-doc.rkt's `current-md-document`), and
;; only apply to prose documents (`#:when markdown-text-editable?`), which is also what shows the
;; Format menu (frame.rkt hides an otherwise-empty top menu; see rebuild-menus!). They read and edit
;; the note through rackmac/api (md-doc.rkt), so they work on a note in the
;; text engine (G3; markdown-text-editable?).
(require racket/class "buffer-api.rkt" (only-in racket/gui/base get-text-from-user)
         racket/string
         "command.rkt" "editor.rkt" "hook.rkt" "md-doc.rkt" "md-view-commands.rkt" "document-kind.rkt" "frame.rkt"
         "md-heading-state.rkt" (only-in "md-view.rkt" markdown-view) "../rackmac-markdown/main.rkt")
(provide md-link-prompt)

;; ---- inline: bold, italic, inline code, strikethrough -----------------------------------------

;; A Language whose documents have inline formatting of their own (a Docling page: runs with
;; flags and links) names a procedure in the local `inline-format`, (document kind) -> void, kind
;; 'strong 'emph 'strike or 'link; Bold, Italic, Strikethrough and Insert Link run it there.
(define (inline-formatter [b (current-buffer)]) (send b local-ref 'inline-format #f))
(define (has-formatting? [b (current-buffer)])
  (and (document-open?) (or (markdown-text? b) (inline-formatter b)) #t))
(define (formattable? [b (current-buffer)]) (and (has-formatting? b) (editable-document?)))
;; The Format menu belongs to documents that have formatting: it stays on the bar, dimmed, while one of
;; them is read-only, and is off it for plain text, code, a .docx and the start screen (UI-DESIGN §2.10).
(register-menu-scope! "Format" has-formatting?)

(define (toggle-emphasis! kind)
  (define b (current-buffer))
  (cond
    [(inline-formatter b) => (lambda (f) (f b kind))]
    [(markdown-text? b)
    (define-values (s e) (selection-range b))
    (define-values (edits ns ne) (toggle-emphasis-edits (current-md-document b) s e kind))
    (apply-md-edits! b edits)
    (set-buffer-selection! ns (max ns ne) b)]))

(define-command (toggle-bold)
  #:title "Bold" #:menu "Format" #:menu-order 10 #:keys ("Mod-b")
  #:aliases ("bold" "strong")
  #:help "Make the selection, or the word at the cursor, bold."
  #:when formattable?
  (toggle-emphasis! 'strong))

(define-command (toggle-italic)
  #:title "Italic" #:menu "Format" #:menu-order 11 #:keys ("Mod-i")
  #:aliases ("italic" "emphasis")
  #:help "Make the selection, or the word at the cursor, italic."
  #:when formattable?
  (toggle-emphasis! 'emph))

(define-command (toggle-inline-code)
  #:title "Inline Code" #:menu "Format" #:menu-order 12 #:keys ("Shift-Mod-c")
  #:aliases ("inline code" "code span" "code formatting")
  #:help "Format the selection, or the word at the cursor, as inline code."
  #:when markdown-text-editable?
  (toggle-emphasis! 'code))

(define-command (toggle-strikethrough)
  #:title "Strikethrough" #:menu "Format" #:menu-order 13
  #:aliases ("strikethrough" "strike through" "cross out")
  #:help "Cross out the selection, or the word at the cursor."
  #:when formattable?
  (toggle-emphasis! 'strike))

;; ---- link ---------------------------------------------------------------------------------
;; The library has no wrap-link operation (it needs no parse-tree awareness): the selection (or
;; nothing, at a bare caret) becomes `[text](|)`, the cursor left inside the empty URL, as Word's
;; Insert Hyperlink does when nothing is selected. On an existing link (the caret inside it, or
;; a selection within it) it edits that link instead, as Word's ⌘K on a hyperlink does: its URL
;; is selected for typing over (the cursor goes inside an empty one); an autolink `<url>` has its
;; URL selected, a reference link `[text][label]` its label.

;; The innermost link containing [s, e) (a caret strictly inside, or a selection within it).
(define (link-around doc s e)
  (define leaf (block-at doc s))
  (define (kids x)
    (cond [(emph? x) (emph-children x)] [(strong? x) (strong-children x)] [(strike? x) (strike-children x)]
          [(link? x) (link-children x)] [(image? x) (image-children x)] [else '()]))
  (and leaf (leaf-block? leaf)
       (let loop ([xs (block-inlines leaf)] [found #f])
         (for/fold ([found found]) ([x (in-list xs)])
           (define hit? (and (link? x) (<= (inline-start x) s) (<= e (inline-end x))
                             (if (= s e) (< (inline-start x) s (inline-end x)) #t)))
           (loop (kids x) (if hit? x found))))))

;; The range to select in link `l` for editing it.
(define (link-edit-range l)
  (define (tok role) (for/first ([t (in-list (inline-tokens l))] #:when (eq? (token-role t) role)) t))
  (cond
    [(tok 'link-dest) => (lambda (t) (cons (token-start t) (token-end t)))]
    [(tok 'link-dest-open) => (lambda (t) (cons (token-end t) (token-end t)))]
    [(eq? (link-kind l) 'autolink)
     (define ts (filter (lambda (t) (eq? (token-role t) 'autolink-bracket)) (inline-tokens l)))
     (if (= (length ts) 2) (cons (token-end (car ts)) (token-start (cadr ts))) (cons (inline-start l) (inline-end l)))]
    [(tok 'link-label) => (lambda (t) (cons (add1 (token-start t)) (sub1 (token-end t))))]
    [else (cons (inline-start l) (inline-end l))]))


;; Formatted hides a link's URL, so there Insert Link asks for the address, as Word does: the
;; current one (or "") is offered; the answer is a string, "" to remove the link, or #f to leave
;; it. A parameter so tests answer it.
(define md-link-prompt
  (make-parameter (lambda (current) (get-text-from-user "Insert Link" "Address:" #f (or current "")))))

;; The range of a link's visible text.
(define (link-text-range l)
  (define kids (link-children l))
  (cond
    [(pair? kids) (cons (inline-start (car kids)) (inline-end (car (reverse kids))))]
    [(eq? (link-kind l) 'autolink) (link-edit-range l)]
    [else (cons (add1 (inline-start l)) (add1 (inline-start l)))]))

;; Insert Link in Formatted: on a link, a new address replaces its URL ("" unwraps it to its text);
;; with a selection, the selection becomes the link's text; at a bare caret, the address is both.
;; The caret goes after the link. One undo step.
(define (formatted-insert-link! b s e)
  (define doc (current-md-document b))
  (define l (link-around doc s e))
  (define (txt r) (buffer-substring (car r) (cdr r) b))
  (cond
    [l
     (define dest (link-edit-range l))
     (define kind (link-kind l))
     (define inline-dest? (for/or ([t (in-list (inline-tokens l))]) (memq (token-role t) '(link-dest link-dest-open))))
     (define text-r (link-text-range l))
     (define current (if (or inline-dest? (eq? kind 'autolink)) (txt dest) #f))
     (define answer ((md-link-prompt) current))
     (when answer
       (define url (string-trim answer))
       (define label (txt text-r))
       (define-values (edits end)
         (cond
           [(string=? url "")                                   ; remove the link, keep its text
            (values (list (edit (inline-start l) (inline-end l) label)) (+ (inline-start l) (string-length label)))]
           [inline-dest?
            (values (list (edit (car dest) (cdr dest) url)) (+ (inline-end l) (- (string-length url) (- (cdr dest) (car dest)))))]
           [else
            (define new (string-append "[" label "](" url ")"))
            (values (list (edit (inline-start l) (inline-end l) new)) (+ (inline-start l) (string-length new)))]))
       (apply-md-edits! b edits)
       (set-buffer-selection! end end b))]
    [else
     (define answer ((md-link-prompt) ""))
     (define url (and answer (string-trim answer)))
     (when (and url (not (string=? url "")))
       (define label (if (= s e) url (buffer-substring s e b)))
       (define new (string-append "[" label "](" url ")"))
       (apply-md-edits! b (list (edit s e new)))
       (define end (+ s (string-length new)))
       (set-buffer-selection! end end b))]))

(define-command (insert-link)
  #:title "Insert Link…" #:menu "Format" #:menu-order 20 #:icon "link" #:keys ("Mod-k")
  #:aliases ("insert link" "hyperlink" "link" "edit link")
  #:help "Make the selection a link, asking for its address (in Formatted); on a link, change its address. In Markdown Source, wrap the selection with the cursor in the URL."
  #:when formattable?
  (define b (current-buffer))
  (when (inline-formatter b) ((inline-formatter b) b 'link))
  (when (and (markdown-text? b) (not (inline-formatter b)) (eq? (markdown-view b) 'formatted)
             (memq (send b get-mode) '(markdown-engine-mode)))
    (define-values (s e) (selection-range b))
    (formatted-insert-link! b s e))
  (when (and (markdown-text? b) (not (inline-formatter b))
             (not (and (eq? (markdown-view b) 'formatted) (memq (send b get-mode) '(markdown-engine-mode)))))
    (define-values (s e) (selection-range b))
    (define l (link-around (current-md-document b) s e))
    (cond
      [l (define r (link-edit-range l))
         (set-buffer-selection! (car r) (cdr r) b)]
      [else
       (define label (buffer-substring s e b))
       (apply-md-edits! b (list (edit s e (string-append "[" label "](" ")"))))
       (define caret (+ s (string-length label) 3))     ; after "[label](" -- inside the empty URL
       (set-buffer-selection! caret caret b)])))

;; ---- insert a block: horizontal rule, table ---------------------------------------------------
;; (toolbar-menus audit, 2026-10-11; Word and Pages have both under Insert, Notes has a table
;; button.) A block goes on its own lines: after the current line when that line has text, in
;; place of it when it is blank, always with a blank line above -- "---" directly under a
;; paragraph would be a setext heading, not a rule -- and a blank line below unless one is there.
;; Returns the position where the block's text starts, so the caller can place the caret.

(define (line-text* b p)
  (buffer-substring (buffer-line-start (add1 p) b) (buffer-line-end (add1 p) b) b))
(define (blank-line? s) (string=? (string-trim s) ""))

(define (insert-block! b block)
  (define p (sub1 (buffer-position->line (buffer-selection-start b) b)))
  (define ps (buffer-line-start (add1 p) b))
  (define pe (buffer-line-end (add1 p) b))
  (define last-p (sub1 (buffer-line-count b)))
  (define prev-blank? (or (= p 0) (blank-line? (line-text* b (sub1 p)))))
  ;; The current line's own newline already separates the block from the next line, so one more
  ;; makes the blank line below; none when a blank line is already there; one at the document's end.
  (define after (cond [(= p last-p) "\n"]
                      [(blank-line? (line-text* b (add1 p))) ""]
                      [else "\n"]))
  (cond
    [(blank-line? (line-text* b p))
     (define before (if prev-blank? "" "\n"))
     (apply-md-edits! b (list (edit ps pe (string-append before block after))))
     (+ ps (string-length before))]
    [else
     (define before "\n\n")
     (apply-md-edits! b (list (edit pe pe (string-append before block after))))
     (+ pe (string-length before))]))

(define-command (insert-horizontal-rule)
  #:title "Insert Horizontal Rule" #:menu "Format" #:menu-order 21
  #:aliases ("horizontal rule" "horizontal line" "divider" "separator line" "thematic break")
  #:help "Insert a horizontal rule (a line across the page) below the current line."
  #:when markdown-text-editable?
  (define b (current-buffer))
  (when (markdown-text? b)
    (define start (insert-block! b "---"))
    (define caret (+ start 4))              ; the start of the blank line after the rule
    (set-buffer-selection! caret caret b)))

(define table-template "| Column 1 | Column 2 |\n| --- | --- |\n|  |  |")

(define-command (insert-table)
  #:title "Insert Table" #:menu "Format" #:menu-order 22
  #:aliases ("insert table" "new table" "add table" "table")
  #:help "Insert a two-column table below the current line, with the first heading selected."
  #:when markdown-text-editable?
  (define b (current-buffer))
  (when (markdown-text? b)
    (define start (insert-block! b table-template))
    (set-buffer-selection! (+ start 2) (+ start 10) b)))   ; "Column 1" selected: typing names it

;; ---- headings and body text -----------------------------------------------------------------

(define (set-heading! level)
  (define b (current-buffer))
  (when (markdown-text? b)
    (define-values (s e) (selection-range b))
    (define edits (set-heading-level-edits (current-md-document b) s e level))
    (define ns (map-position edits s 'after)) (define ne (map-position edits e 'before))
    (apply-md-edits! b edits)
    (set-buffer-selection! ns (max ns ne) b)))

(define-command (heading-1)
  #:title "Heading 1" #:menu "Format" #:menu-order 30 #:keys/mac ("Mod-Alt-1")
  #:aliases ("heading 1" "heading one" "h1")
  #:help "Make the current paragraph a level 1 heading."
  #:when markdown-text-editable?
  (set-heading! 1))

(define-command (heading-2)
  #:title "Heading 2" #:menu "Format" #:menu-order 31 #:keys/mac ("Mod-Alt-2")
  #:aliases ("heading 2" "heading two" "h2")
  #:help "Make the current paragraph a level 2 heading."
  #:when markdown-text-editable?
  (set-heading! 2))

(define-command (heading-3)
  #:title "Heading 3" #:menu "Format" #:menu-order 32 #:keys/mac ("Mod-Alt-3")
  #:aliases ("heading 3" "heading three" "h3")
  #:help "Make the current paragraph a level 3 heading."
  #:when markdown-text-editable?
  (set-heading! 3))

(define-command (body-text)
  #:title "Body Text" #:menu "Format" #:menu-order 33 #:keys/mac ("Mod-Alt-0")
  #:aliases ("body text" "normal text" "paragraph text" "remove heading")
  #:help "Make the current paragraph plain body text."
  #:when markdown-text-editable?
  (set-heading! 0))

;; ---- lists and quote -------------------------------------------------------------------------

(define (toggle-list! kind)
  (define b (current-buffer))
  (when (markdown-text? b)
    (define-values (s e) (selection-range b))
    (define edits (toggle-list-edits (current-md-document b) s e kind))
    (define ns (map-position edits s 'after)) (define ne (map-position edits e 'before))
    (apply-md-edits! b edits)
    (set-buffer-selection! ns (max ns ne) b)))

(define-command (toggle-bulleted-list)
  #:title "Bulleted List" #:menu "Format" #:menu-order 40 #:keys ("Shift-Mod-8")
  #:aliases ("bulleted list" "bullet list" "bullets")
  #:help "Make the selected lines a bulleted list, or plain paragraphs again."
  #:when markdown-text-editable?
  (toggle-list! 'bullet))

(define-command (toggle-numbered-list)
  #:title "Numbered List" #:menu "Format" #:menu-order 41 #:keys ("Shift-Mod-7")
  #:aliases ("numbered list" "ordered list" "numbering")
  #:help "Make the selected lines a numbered list, or plain paragraphs again."
  #:when markdown-text-editable?
  (toggle-list! 'ordered))

(define-command (toggle-checklist)
  #:title "Checklist" #:menu "Format" #:menu-order 42 #:icon "checklist" #:keys ("Shift-Mod-l")
  #:aliases ("checklist" "to-do list" "task list" "checkbox list")
  #:help "Make the selected lines a checklist, or plain paragraphs again."
  #:when markdown-text-editable?
  (toggle-list! 'task))

(define-command (toggle-quote)
  #:title "Quote" #:menu "Format" #:menu-order 43 #:keys ("Shift-Mod-9")
  #:aliases ("quote" "block quote" "blockquote")
  #:help "Quote the selected lines, or remove one level of quoting."
  #:when markdown-text-editable?
  (define b (current-buffer))
  (when (markdown-text? b)
    (define-values (s e) (selection-range b))
    (define edits (toggle-quote-edits (current-md-document b) s e))
    (define ns (map-position edits s 'after)) (define ne (map-position edits e 'before))
    (apply-md-edits! b edits)
    (set-buffer-selection! ns (max ns ne) b)))

;; ---- task checkbox and heading state ------------------------------------------------------
;; One shortcut, two targets (docs/UI-DESIGN.md's shortcut table): on a list item it toggles the
;; checkbox (#293); on a heading line it cycles the heading keyword instead (#294,
;; md-heading-state.rkt) -- a heading is never a list item, so the two never compete for a caret.

(define-command (mark-done)
  #:title "Mark Done" #:menu "Format" #:menu-order 50 #:icon "check" #:keys ("Shift-Mod-u")
  #:aliases ("mark done" "toggle checkbox" "check off" "mark complete" "cycle heading state")
  #:help "Toggle the checkbox of the current list item, or cycle the keyword of the current heading."
  #:when markdown-text-editable?
  (define b (current-buffer))
  (when (markdown-text? b)
    (define pos (buffer-selection-start b))
    (define doc (current-md-document b))
    (define edits
      (cond
        [(heading-line-at? doc pos)
         (let ([es (cycle-heading-keyword-edits doc pos)]) (apply-md-edits! b es) es)]
        [else                                              ; a checkbox is a decoration, not a snip
         (let ([es (toggle-task-edits doc pos)]) (apply-md-edits! b es) es)]))
    (define np (map-position edits pos 'after))
    (set-buffer-selection! np np b)))

;; The heading keywords are a setting: sync the parameter when it changes. Notes in the engine restyle
;; themselves on 'setting-changed (md-engine-styles.rkt), so nothing is rehighlighted here. Syncs
;; first, rather than trusting md-heading-state.rkt's own same-named hook to have run: hook.rkt's
;; `run-hook` runs same-priority hooks in most-recently-added-first order, which depends on module
;; load order.
(add-hook! 'setting-changed
           (lambda (name . _)
             (when (eq? name 'heading-state-keywords)
               (sync-heading-keywords!))))
