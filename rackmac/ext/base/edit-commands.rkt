#lang racket/base
;; The built-in editing commands: Undo and Redo, Cut, Copy, Paste, Select All, and the line commands
;; (code). Split from commands.rkt so that they need no window system: the app on Rally loads them
;; with racket/gui never loaded (tests/gui-free-test.rkt). commands.rkt requires this module and its
;; helpers; the window's own commands (palette, toolbar, Settings) stay there.
(require racket/class racket/list racket/string
         "../../command.rkt" "../../keymap.rkt" "../../mode.rkt" "../../hook.rkt" "../../editor.rkt" "../../input.rkt"
         "../../list-search.rkt" "../../modes.rkt" "../../owner.rkt" "../../settings.rkt"
         "../../projection.rkt" "../../ui/projection-copy.rkt" "../../document-view.rkt"
         (only-in "../../document.rkt" document-supports?)
         (only-in "../../buffer-api.rkt" call-with-edit-group replace-range! replace-selection! insert-text delete-selection!
                  move-caret! goto-line! set-buffer-text! buffer-word-wrap? set-buffer-word-wrap! buffer-line-text
                  buffer-selected-lines buffer-selection set-buffer-selection! buffer-length buffer-line-count
                  buffer-line-start buffer-line-end buffer-position->line buffer-substring text-engine-buffer?)
         (only-in "../../paste-dispatch.rkt" convert-paste)
         "../../document-kind.rkt")
(provide list-save-note t d ext? typing-allowed? can-edit? runs-in-app? runnable-language? edit-group
         selected-lines line-text insert-at! delete-range!)
(define (t) (current-buffer))
(define (d) (current-document))
(define (ext?) (extending-selection?))

;; rd-surface (docs/RICH-DOCUMENTS-DESIGN.md §4.2): `(t)` is the tab, for what belongs to the file
;; (its path, name, Language, line endings); `(d)` is the document commands edit (document.rkt's
;; document<%>), the one the tab holds (an engine document, or a model's, as in a .docx). Commands
;; that work on lines, words and the caret apply only to a text document: a document with a view of
;; its own handles those keys there. Nothing here computes from a model's positions, so a table,
;; whose selection is cells, gets the same Edit commands. Undo, Redo, Cut and Paste ask the
;; document, whenever it is not read-only (a model keeps its own undo log). Never on the start
;; screen (its placeholder tab is empty), nor in a read-only tab.
;; A document may be editable yet refuse typing: a .docx until rd-view-edit (#448) takes accept, reject and
;; undo through its model but no typed text (its `typing-refusal`). Replace types, so it asks.
(define (typing-allowed?)
  (define doc (d))
  (not (and (object-method-arity-includes? doc 'typing-refusal 0) (send doc typing-refusal))))
(define (can-edit? op)
  (define doc (d))
  (and (editable-document?)
       (if (object-method-arity-includes? doc 'can-do-edit-operation? 1)
           (send doc can-do-edit-operation? op)      ; a .docx: Undo and Copy, never typing yet
           #t)))
;; The list with the keyboard, if any (Copy, Select All, Find and Save act on it first; see Copy
;; below): list-search.rkt's `projection-in-focus`.

;; run-code-only (#288): a code Language is one whose chain includes prog-mode, the mirror of
;; status-defaults.rkt's `prose-mode?` (text-mode). Run Selection/Run Document, Toggle Comment
;; and Indent/Outdent Lines are for code only; a note's Tab and Enter serve lists instead
;; (md-lists-enter, a later issue) and ⌘Return does nothing (Run Selection/Document are not
;; even bound outside a code Language's own keymap -- see #:key-keymap code-keymap below).

;; Run Selection/Run Document evaluate text as Racket in the app's own process. A Language whose
;; documents are programs of a different kind (Scribble, #419) sets the mode local `runs-in-app`
;; to #f, so prose is never evaluated as Racket there; the build for such a Language goes through
;; its own sandboxed Preview (docs/PUBLISHING-DESIGN.md, principle 4). The commands also check this
;; in their bodies, as a second guard (keys honor #:when since #398).
(define (runs-in-app? [b (t)]) (mode-local (send b get-mode) 'runs-in-app #t))
(define (runnable-language? [b (t)]) (and (code-language? b) (not (text-first-file? b)) (runs-in-app? b)))

;; The commands below edit through rackmac/buffer-api.rkt (docs/TEXT-ENGINE-DESIGN.md, Phase 0b), so
;; none of them names a text% method. Lines are numbered from 1 there.
(define-syntax-rule (edit-group b body ...)
  (call-with-edit-group (lambda () body ...) b))

;; The first and last line the selection covers; a selection that ends at the very
;; start of a line does not count that line.
(define (selected-lines b) (buffer-selected-lines b))

(define (line-text b p) (buffer-line-text p b))

(define (insert-at! b str pos) (replace-range! pos pos str b))
(define (delete-range! b start end) (replace-range! start end "" b))

;; ---- editing -------------------------------------------------------------

(define-command (undo)
  #:when (lambda () (can-edit? 'undo))
  #:icon "undo"
  #:aliases ("history" "revert change")
  #:help "Undo the last change."
  #:title "Undo" #:menu "Edit" #:menu-order 10 #:keys ("Mod-z")
  (send (d) undo))

(define-command (redo)
  #:when (lambda () (can-edit? 'redo))
  #:icon "redo"
  #:aliases ("redo change")
  #:help "Redo a change you undid."
  #:title "Redo" #:menu "Edit" #:menu-order 11
  #:keys/mac ("Mod-Shift-z") #:keys/windows ("Ctrl-y" "Ctrl-Shift-z")
  (send (d) redo))

;; Copy, Select All, Find and Save act on the list that has the keyboard, when one has
;; (docs/TEXT-FIRST-SURFACES-DESIGN.md §4): the Library's lists, the outline, a panel. Copy takes its
;; selected rows; Find asks for the words and selects the next row with them; Save is not offered,
;; since a list is not a file. Otherwise they act on the current document.
(define (can-copy?)
  (define doc (d))
  (if (document-supports? doc 'text) (send doc can-do-edit-operation? 'copy) #t))
;; Find, Find Next and Find Previous are Find's (ui/find-bar.rkt); the list half is list-search.rkt.
(define list-save-note "A list is not a file. Use Open as Document to save a copy.")

(define-command (cut)
  #:when (lambda () (can-edit? 'cut))
  #:icon "cut"
  #:aliases ("cut selection")
  #:help "Remove the selected text and put it on the clipboard."
  #:title "Cut" #:menu "Edit" #:menu-order 20 #:keys ("Mod-x")
  (send (d) cut))
(define-command (copy)
  #:when (lambda () (or (and ((projection-in-focus)) #t) (and (document-open?) (can-copy?))))
  #:icon "copy"
  #:aliases ("copy selection")
  #:help "Copy the selected text to the clipboard."
  #:title "Copy" #:menu "Edit" #:menu-order 21 #:keys ("Mod-c")
  (define p ((projection-in-focus)))
  (if p (copy-projection! p) (send (d) copy)))
(define-command (paste)
  #:when (lambda () (can-edit? 'paste))
  #:icon "paste"
  #:aliases ("paste clipboard")
  #:help "Insert the clipboard contents at the cursor."
  #:title "Paste" #:menu "Edit" #:menu-order 22 #:keys ("Mod-v")
  (define b (current-buffer))
  (cond
    ;; an engine tab: the paste converters (a spreadsheet range to a Markdown table, paste-dispatch.rkt)
    ;; are asked here, as buffer%'s do-paste asks them for a text% (G2); one undo step either way
    [(text-engine-buffer? b)
     (call-with-edit-group
      (lambda ()
        ;; the selection goes first, as paste-dispatch.rkt's converters are promised (and text%'s
        ;; do-paste does): a converter reads the text around the caret, not the text being replaced
        (define-values (s e) (buffer-selection b))
        (when (< s e) (replace-range! s e "" b) (set-buffer-selection! s s b))
        (define converted (convert-paste b s))
        (cond [converted (replace-range! s s converted b)
                         (let ([end (+ s (string-length converted))]) (set-buffer-selection! end end b))]
              [else (send (d) paste)]))
      b)]
    [else (send (d) paste)]))
(define-command (select-all)
  #:when (lambda () (or (and ((projection-in-focus)) #t) (document-open?)))
  #:icon "select-all"
  #:aliases ("select everything")
  #:help "Select the whole document."
  #:title "Select All" #:menu "Edit" #:menu-order 23 #:keys ("Mod-a")
  (define p ((projection-in-focus)))
  (cond [p (when (is-a? p list-projection<%>) (send p projection-select-all!))]
        [(text-document?) (set-buffer-selection! 0 (buffer-length (d)) (d))]
        [else (send (d) select-all)]))
(define-command (select-line)
  #:when text-document?
  #:icon "select-all"
  #:aliases ("select current line")
  #:help "Select the current line."
  #:title "Select Line" #:menu "Edit" #:menu-order 24 #:keys ("Mod-l")
  (define b (t))
  (define-values (p1 p2) (selected-lines b))
  (set-buffer-selection! (buffer-line-start p1 b)
                         (min (buffer-length b) (add1 (buffer-line-end p2 b))) b))

;; Code only, as docs/UI-DESIGN.md §2.7 says: a note has no line numbers to go to (the status
;; bar's Ln/Col segment, which opens this, already shows for code documents only).
(define-command (goto-line [n (ask-number "Line" #:min 1 #:max (lambda () (buffer-line-count (t)))
                                          #:describe "a line number")])
  #:when code-language?
  #:icon "goto"
  #:aliases ("jump to line" "line number" "go to line")
  #:help "Move the cursor to a line number."
  #:title "Go to Line…" #:menu "Edit" #:menu-order 34 #:keys ("Ctrl-g")
  (goto-line! n))

;; Lines --------------------------------------------------------------------
;; The code editor's line commands. They are the last group of the Edit menu (menu-order 80+),
;; after the groups a note writer uses (Find, Spelling, Insert Date, the text tools), and the
;; ones that mean nothing in a note are `#:when editable-code?`: shown but dimmed there, as the
;; HIG asks ("disable the action instead of hiding it"), their keys inert (#398), and lit again
;; in a Python or Racket file. Move Line Up/Down stay available in notes: ⌥↑/⌥↓ there run Move
;; Section Up/Down (outline-structure.rkt), which fall through to these off a heading line.

(define-command (toggle-comment)
  #:when editable-code?
  #:icon "comment"
  #:aliases ("uncomment")
  #:help "Turn the selected lines into comments, or back into code."
  #:title "Toggle Comment" #:menu "Edit" #:menu-order 80 #:keys ("Mod-/")
  #:doc "Comment or uncomment the selected lines using the mode's comment syntax."
  (define b (t))
  (define cs (send b local-ref 'comment-start #f))
  (cond
    [(not cs) (message "No comment syntax for ~a" (mode-display-name (send b get-mode)))]
    [else
     (define-values (p1 p2) (selected-lines b))
     (define lines (for/list ([p (in-range p1 (add1 p2))]) p))
     (define nonblank (filter (lambda (p) (not (string=? (string-trim (line-text b p)) ""))) lines))
     (define all-commented?
       (and (pair? nonblank)
            (for/and ([p nonblank]) (string-prefix? (string-trim (line-text b p) #:right? #f) cs))))
     (define indent
       (if (null? nonblank) 0
           (apply min (for/list ([p nonblank])
                        (define txt (line-text b p))
                        (- (string-length txt) (string-length (string-trim txt #:right? #f)))))))
     (edit-group b
       (for ([p (in-list (reverse lines))])       ; bottom-up so earlier positions stay valid
         (define start (buffer-line-start p b))
         (define txt (line-text b p))
         (cond
           [(string=? (string-trim txt) "") (void)]      ; leave blank lines alone
           [all-commented?
            (define lead (- (string-length txt) (string-length (string-trim txt #:right? #f))))
            (define after (+ start lead (string-length cs)))
            (define space? (and (< after (buffer-line-end p b))
                                (string=? (buffer-substring after (add1 after) b) " ")))
            (delete-range! b (+ start lead) (if space? (add1 after) after))]
           [else (insert-at! b (string-append cs " ") (+ start indent))])))]))

(define-command (duplicate-line)
  #:when editable-code?
  #:icon "duplicate"
  #:aliases ("copy line" "duplicate")
  #:help "Copy the current line (or the selected lines) just below."
  #:title "Duplicate Line" #:menu "Edit" #:menu-order 81 #:keys ("Mod-Shift-d")
  (define b (t))
  (define-values (p1 p2) (selected-lines b))
  (define a (buffer-line-start p1 b))
  (define e (buffer-line-end p2 b))
  (define block (buffer-substring a e b))
  (edit-group b (insert-at! b (string-append "\n" block) e))
  (set-buffer-selection! (+ e 1) (+ e 1) b))

(define-command (delete-line)
  #:when editable-code?
  #:icon "delete-line"
  #:aliases ("remove line" "delete this line")
  #:help "Delete the current line (or the selected lines)."
  #:title "Delete Line" #:menu "Edit" #:menu-order 82 #:keys ("Mod-Shift-k")
  (define b (t))
  (define-values (p1 p2) (selected-lines b))
  (define last (buffer-line-count b))
  (define a (buffer-line-start p1 b))
  (define e (buffer-line-end p2 b))
  (edit-group b
    (cond [(< p2 last) (delete-range! b a (add1 e))]
          [(> p1 1) (delete-range! b (sub1 a) e)]
          [else (delete-range! b a e)])))

(define (move-lines! dir)
  (define b (t))
  (define-values (p1 p2) (selected-lines b))
  (define last (buffer-line-count b))
  (define-values (s e) (buffer-selection b))
  (define a (buffer-line-start p1 b))
  (define z (buffer-line-end p2 b))
  (define block (buffer-substring a z b))
  (cond
    [(and (= dir 1) (< p2 last))
     (define c (buffer-line-end (add1 p2) b))
     (define next (buffer-substring (add1 z) c b))
     (edit-group b
       (delete-range! b a c)
       (insert-at! b (string-append next "\n" block) a))
     (define shift (add1 (string-length next)))
     (set-buffer-selection! (+ s shift) (+ e shift) b)]
    [(and (= dir -1) (> p1 1))
     (define ps (buffer-line-start (sub1 p1) b))
     (define prev (buffer-substring ps (sub1 a) b))
     (edit-group b
       (delete-range! b ps z)
       (insert-at! b (string-append block "\n" prev) ps))
     (define shift (add1 (string-length prev)))
     (set-buffer-selection! (- s shift) (- e shift) b)]))

(define-command (move-line-up)
  #:icon "arrow-up"
  #:aliases ("swap line up")
  #:help "Move the current line up by one."
  #:title "Move Line Up" #:menu "Edit" #:menu-order 83 #:keys ("Alt-Up") #:when editable-code?
  (move-lines! -1))
(define-command (move-line-down)
  #:icon "arrow-down"
  #:aliases ("swap line down")
  #:help "Move the current line down by one."
  #:title "Move Line Down" #:menu "Edit" #:menu-order 84 #:keys ("Alt-Down") #:when editable-code?
  (move-lines! 1))

(define (indent-string b) (send b local-ref 'indent-string "  "))

(define-command (indent-or-insert)
  #:when text-document?
  #:aliases ("tab" "insert tab" "indent")
  #:help "Indent the selected lines, or insert an indent at the cursor."
  #:title "Insert Indent" #:keys ("Tab")
  #:doc "Tab: indent the selected lines, or insert the mode's indent at the cursor."
  (define b (t))
  (define-values (p1 p2) (selected-lines b))
  (if (> p2 p1)
      (indent-selected-lines!)
      (replace-selection! (indent-string b) b)))

(define (indent-selected-lines!)
  (define b (t))
  (define-values (p1 p2) (selected-lines b))
  (edit-group b
    (for ([p (in-range p2 (sub1 p1) -1)])
      (unless (string=? (line-text b p) "")
        (insert-at! b (indent-string b) (buffer-line-start p b))))))

(define-command (indent-lines)
  #:when editable-code?
  #:icon "indent"
  #:aliases ("indent region")
  #:help "Indent the selected lines."
  #:title "Indent Lines" #:menu "Edit" #:menu-order 85 #:keys ("Mod-]")
  (indent-selected-lines!))

(define-command (outdent-lines)
  #:when editable-code?
  #:icon "outdent"
  #:aliases ("unindent" "dedent")
  #:help "Remove one level of indent from the selected lines."
  #:title "Outdent Lines" #:menu "Edit" #:menu-order 86 #:keys ("Mod-[" "Shift-Tab")
  (define b (t))
  (define ind (indent-string b))
  (define-values (p1 p2) (selected-lines b))
  (edit-group b
    (for ([p (in-range p2 (sub1 p1) -1)])
      (define start (buffer-line-start p b))
      (define txt (line-text b p))
      (cond [(string-prefix? txt ind) (delete-range! b start (+ start (string-length ind)))]
            [(string-prefix? txt "\t") (delete-range! b start (add1 start))]
            [else
             (define n (min (string-length ind) (- (string-length txt) (string-length (string-trim txt #:right? #f)))))
             (when (> n 0) (delete-range! b start (+ start n)))]))))

(define-command (newline-and-indent)
  #:when text-document?
  #:aliases ("newline" "return" "enter")
  #:help "Start a new line that keeps the current indentation."
  #:title "Newline and Indent" #:keys ("Enter")
  #:doc "Insert a newline that keeps the current line's indentation."
  (define b (t))
  (define-values (sel-start sel-end) (buffer-selection b))
  (define p (buffer-position->line sel-start b))
  (define txt (line-text b p))
  (define lead (car (regexp-match #px"^[ \t]*" txt)))
  (edit-group b
    (replace-range! sel-start sel-end (string-append "\n" lead) b)))

;; Motion (Shift extends the selection automatically; see input.rkt) ----------

(define-command (word-left)
  #:when text-document?
  #:aliases ("previous word")
  #:help "Move the cursor to the start of the previous word."
  #:title "Word Left" #:keys/mac ("Alt-Left") #:keys/windows ("Ctrl-Left")
  (move-caret! 'left (ext?) 'word (t)))
(define-command (word-right)
  #:when text-document?
  #:aliases ("next word")
  #:help "Move the cursor to the end of the next word."
  #:title "Word Right" #:keys/mac ("Alt-Right") #:keys/windows ("Ctrl-Right")
  (move-caret! 'right (ext?) 'word (t)))
(define-command (line-start)
  #:when text-document?
  #:aliases ("home")
  #:help "Move the cursor to the start of the line."
  #:title "Line Start" #:keys ("Home") #:keys/mac ("Mod-Left")
  (move-caret! 'left (ext?) 'line (t)))
(define-command (line-end)
  #:when text-document?
  #:aliases ("end")
  #:help "Move the cursor to the end of the line."
  #:title "Line End" #:keys ("End") #:keys/mac ("Mod-Right")
  (move-caret! 'right (ext?) 'line (t)))
(define-command (doc-start)
  #:when text-document?
  #:aliases ("top of document")
  #:help "Move the cursor to the start of the document."
  #:title "Document Start" #:keys/mac ("Mod-Up") #:keys/windows ("Ctrl-Home")
  (define b (t))
  (if (ext?)
      (let-values ([(s e) (buffer-selection b)]) (set-buffer-selection! 0 e b))
      (set-buffer-selection! 0 0 b)))
(define-command (doc-end)
  #:when text-document?
  #:aliases ("bottom of document")
  #:help "Move the cursor to the end of the document."
  #:title "Document End" #:keys/mac ("Mod-Down") #:keys/windows ("Ctrl-End")
  (define b (t))
  (if (ext?)
      (let-values ([(s e) (buffer-selection b)]) (set-buffer-selection! s (buffer-length b) b))
      (set-buffer-selection! (buffer-length b) (buffer-length b) b)))
(define-command (page-up)
  #:when text-document?
  #:aliases ("previous page")
  #:help "Move up by one screen."
  #:title "Page Up" #:keys ("PageUp")
  (move-caret! 'up (ext?) 'page (t)))
(define-command (page-down)
  #:when text-document?
  #:aliases ("next page")
  #:help "Move down by one screen."
  #:title "Page Down" #:keys ("PageDown")
  (move-caret! 'down (ext?) 'page (t)))

(define (delete-by! dir kind)
  (define b (t))
  (let-values ([(s e) (buffer-selection b)])
    (when (= s e) (move-caret! dir #t kind b)))
  (delete-selection! b))

(define-command (delete-word-back)
  #:when text-document?
  #:aliases ("delete previous word")
  #:help "Delete the word before the cursor."
  #:title "Delete Word Back" #:keys/mac ("Alt-Backspace") #:keys/windows ("Ctrl-Backspace")
  (delete-by! 'left 'word))
(define-command (delete-word-forward)
  #:when text-document?
  #:aliases ("delete next word")
  #:help "Delete the word after the cursor."
  #:title "Delete Word Forward" #:keys/mac ("Alt-Delete") #:keys/windows ("Ctrl-Delete")
  (delete-by! 'right 'word))
(define-command (delete-to-line-start)
  #:when text-document?
  #:aliases ("delete to start of line")
  #:help "Delete from the cursor back to the start of the line."
  #:title "Delete to Line Start" #:keys/mac ("Mod-Backspace")
  (delete-by! 'left 'line))

