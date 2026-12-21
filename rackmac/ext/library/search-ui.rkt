#lang racket/base
;; Search Library (#306 lib-search): Edit > Search Library… (⇧⌘F; Xcode and VS Code's find in
;; project). A window with one box and the notes that match, grouped by note with the lines that
;; matched; Enter opens the selected note with the match selected. The query is
;; search.rkt's: words and "phrases", `tag:` or `#tag`, `folder:`, `due:`, `TODO` and `DONE`.
;;
;; Keyboard: type; Down and Up move through the lines; Return opens the selected one (a note's title
;; row opens its first match); Esc closes. The window is the picker's (picker.rkt, a Rally window, so
;; no racket/gui), with the rows made from the query as it changes and the summary in its footer. It
;; is `ask-library-search`, a parameter, so tests answer it without a window.
(require racket/class "../../buffer-api.rkt" racket/list racket/string
         "search.rkt" "index.rkt" "folders.rkt"
         (only-in "../../picker.rkt" pick)
         "../../command.rkt" "../../editor.rkt" "../../owner.rkt" "../../document-view.rkt")
(provide ask-library-search open-search-hit! search-rows (struct-out search-row) search-window (struct-out hit))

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

;; The window: the picker (picker.rkt, a Rally window) with no fixed items. What is typed is the query,
;; and the rows are search-rows' for it, made again as the query changes; the footer is the summary.
;; Returns the `hit` Return chose, or #f.
(define (search-window initial)
  (define last-summary "Type to search every note in your Library.")
  (define (rows-for q)
    (define-values (rows summary) (search-rows q))
    (set! last-summary summary)
    (for/list ([r (in-list rows)] #:when (search-row-hit r))
      (list (search-row-label r) "" (search-row-hit r))))
  (pick "Search Library" '()
        #:initial initial
        #:columns '("")
        #:cells (lambda (it) '())
        #:rank (lambda (q items) (rows-for q))
        #:footer (lambda (it q) (if (string=? (string-trim q) "") "Type to search every note in your Library." last-summary))
        #:no-match (lambda (q) "No notes match.")
        #:width 640 #:height 460))

(define ask-library-search (make-parameter search-window))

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
