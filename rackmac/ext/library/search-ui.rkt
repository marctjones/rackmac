#lang racket/base
;; Search Library (#306 lib-search): Edit > Search Library… (⇧⌘F; Xcode and VS Code's find in
;; project). A window with one box and the notes that match, grouped by note with the lines that
;; matched; Enter opens the selected note with the match selected. The query is
;; search.rkt's: words and "phrases", `tag:` or `#tag`, `folder:`, `due:`, `TODO` and `DONE`.
;;
;; Keyboard: type; Down and Up (from the box, or in the list) move through the lines; Return opens
;; the selected one (a note's title row opens its first match); Esc closes. The window is
;; `ask-library-search`, a parameter, so tests answer it without a window. The window is a
;; `dialog%` holding Rackmac's own controls (docs/TEXT-ENGINE-DESIGN.md §8, "The chrome", step 4):
;; a text field, a list and a status line; the keys are the dialog's, as in picker.rkt.
(require racket/class "../../buffer-api.rkt"
         racket/gui/base racket/list racket/string
         "search.rkt" "index.rkt" "folders.rkt"
         "../../../rally/host/gui/list.rkt" "../../../rally/host/gui/text-field.rkt" "../../../rally/host/gui/simple.rkt"
         (only-in "../../../rally/look.rkt" focus-margin) (only-in "../../ui/layout.rkt" list-inset)
         "../../command.rkt" "../../editor.rkt" "../../owner.rkt" "../../document-view.rkt")
(provide ask-library-search open-search-hit! search-rows (struct-out search-row) make-search-dialog (struct-out hit))

;; Where Enter goes: a note and the match in it.
(struct hit (path pos len) #:transparent)
;; One line of the list: its text and what Enter does on it (a `hit`, or #f for "nothing found").
(struct search-row (label hit) #:transparent)

(define notes-shown 30)         ; notes whose lines are read and listed; the rest only counted
(define lines-per-note 3)

;; The list for `q`: per note a title row, then its matching lines "12  the line", and the number
;; of notes found. Pure apart from reading the notes it lists.
(define (search-rows q #:index [idx (current-library-index)])
  (define why (and (not (string=? (string-trim q) "")) (search-query-problem q)))
  (define results (if why '() (search-library q #:index idx)))
  (define rows
    (append*
     (for/list ([r (in-list results)] [i (in-range notes-shown)])
       (define ms (result-matches r q #:index idx #:limit lines-per-note))
       (cons (search-row (search-result-title r)
                         (hit (search-result-path r) (if (pair? ms) (search-match-pos (car ms)) 0)
                              (if (pair? ms) (search-match-len (car ms)) 0)))
             (for/list ([m (in-list ms)])
               (search-row (format "      ~a   ~a" (search-match-line m) (clip (search-match-text m) 90))
                           (hit (search-result-path r) (search-match-pos m) (search-match-len m))))))))
  (define summary
    (cond [why why]
          [(string=? (string-trim q) "") "Type to search every note in your Library."]
          [(null? results) "No notes match."]
          [(= (length results) 1) "1 note"]
          [else (format "~a notes~a" (length results) (if (> (length results) notes-shown) (format ", the first ~a shown" notes-shown) ""))]))
  (values rows summary))

(define (clip s n) (if (> (string-length s) n) (string-append (substring s 0 (- n 1)) "…") s))

;; Builds the window, unshown: (values dialog get-result), where get-result is the `hit` Return
;; chose, or #f. `search-dialog` shows it; tests drive it without showing it.
(define (make-search-dialog initial)
  (define result #f)
  (define shown '())
  (define lb #f)
  (define status #f)
  (define (refresh!)
    (define-values (rows summary) (search-rows (send tf get-value)))
    (set! shown rows)
    (send lb set (if (null? rows) '("") (map search-row-label rows)))
    (send lb set-selection (and (pair? rows) 0))
    (send status set-label summary))
  (define (choose!)
    (define i (send lb get-selection))
    (define row (and i (< i (length shown)) (list-ref shown i)))
    (when (and row (search-row-hit row))
      (set! result (search-row-hit row))
      (send dlg show #f)))
  (define (move! d)
    (define n (length shown))
    (when (> n 0)
      (send lb set-selection (max 0 (min (sub1 n) (+ d (or (send lb get-selection) 0)))))))
  ;; The keys are the dialog's, taken before the focused control sees them: from the box or the list.
  (define dlg
    (new (class dialog%
           (super-new)
           (define/override (on-subwindow-char receiver e)
             (case (send e get-key-code)
               [(down) (move! 1) #t] [(up) (move! -1) #t]
               [(#\return #\newline numpad-enter) (choose!) #t]
               [(escape) (send this show #f) #t]
               [else (super on-subwindow-char receiver e)])))
         [label "Search Library"] [parent (ui-parent)] [width 640] [height 460] [border 8] [spacing 4]))
  (define tf
    (new text-field-control% [parent dlg] [label #f] [init-value initial]
         [callback (lambda (t e) (when (eq? (send e get-event-type) 'text-field) (refresh!)))]))
  (set! lb (new list-control% [parent dlg] [choices '("")] [horiz-margin focus-margin]
                [callback (lambda (l e) (when (eq? (send e get-event-type) 'list-box-dclick) (choose!)))]))
  (set! status (new label-control% [parent dlg] [label ""] [stretch? #t] [role 'text-2]
                      [horiz-margin (+ focus-margin list-inset)]))
  (refresh!)
  (values dlg (lambda () result) tf lb status))

;; (initial-query) -> (hit or #f). The real window.
(define (search-dialog initial)
  (define-values (dlg result tf lb status) (make-search-dialog initial))
  (queue-callback (lambda () (send tf focus)))   ; first focus in the box, once the modal dialog is up
  (send dlg show #t)
  (result))

(define ask-library-search (make-parameter search-dialog))

;; Opens the note of `h` with the match selected (the caret at the line when it is a task).
(define (open-search-hit! h)
  (define b (open-file! (hit-path h)))      ; #f: Rackmac can't open it, and said so
  (set-current-buffer! b)
  (when (and b (text-buffer? b))
    (define pos (min (hit-pos h) (buffer-length b)))
    (set-buffer-selection! pos (min (buffer-length b) (+ pos (hit-len h))) b)))

(define-command (library-search)
  #:icon "search"
  #:aliases ("search library" "search notes" "find in library" "find in notes" "search all notes" "find in project")
  #:help "Search the words, tags, folders and due dates of every note in your Library."
  #:title "Search Library…" #:menu "Edit" #:menu-order 35 #:keys ("Mod-Shift-f")
  #:doc "Type words, \"a phrase\", tag:name, folder:name, due:week, TODO or DONE. Enter opens the note at the match."
  (cond
    [(null? (library-folder-paths))
     (message "Add a folder of notes to your Library to search it.")]
    [else
     (define h ((ask-library-search) ""))
     (when h (open-search-hit! h))]))
