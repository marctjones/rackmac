#lang racket/base
;; Matters: the first first-party extension (docs/PLATFORM-DESIGN.md, step 2).
;;
;; A matter is a group of notes about one client matter, named by a `matter:` field in each
;; note's YAML front matter. This extension lists the matters and the notes under each in a
;; panel, starts a new note for a matter, and sets the matter of the open note.
;;
;; Written the way an outside author would write it: it requires rackmac/api and Racket's own
;; libraries and nothing else (the loader refuses any other rackmac module, and tests/matters-test.rkt
;; checks the imports too). Where the API could not do what was needed, the workaround is
;; marked "API gap M<n>" and recorded in docs/PLATFORM-DESIGN.md, "Findings from Matters".
(require racket/list racket/string racket/file racket/path
         (only-in racket/gui/base get-text-from-user)
         "../api.rkt")                        ; an outside extension writes (require rackmac/api)

(provide matter-field
         note-matter note-title scan-matters matter-names
         set-matter-text new-note-text
         set-matter! new-note-for-matter!
         current-matter-prompt)

(declare-extension! #:name "Matters" #:version "0.1" #:requires-api 1
                    #:doc "Group notes by the matter: field in their front matter.")

;; ---- settings -------------------------------------------------------------------------------

(define-setting matters-field
  #:contract (lambda (v) (and (string? v) (regexp-match? #px"^[A-Za-z][A-Za-z0-9_-]*$" v)))
  #:default "matter"
  #:doc "The front-matter field that names a note's matter."
  #:category "Matters"
  #:label "Matter field")

(define (matter-field) (setting-ref 'matters-field))

;; ---- reading front matter (API gap M2: no front-matter reader in rackmac/api) ----------------

(define (lines-of text) (regexp-split #rx"\r?\n" text))

;; The front-matter lines of `text` (between the opening and closing "---"), or #f.
(define (front-matter-lines text)
  (define ls (lines-of text))
  (and (pair? ls) (regexp-match? #px"^---[ \t]*$" (car ls))
       (let loop ([rest (cdr ls)] [acc '()])
         (cond [(null? rest) #f]
               [(regexp-match? #px"^(---|\\.\\.\\.)[ \t]*$" (car rest)) (reverse acc)]
               [else (loop (cdr rest) (cons (car rest) acc))]))))

(define (unquote-value v)
  (define s (string-trim v))
  (cond [(regexp-match #px"^\"(.*)\"$" s)
         => (lambda (m) (regexp-replace* #px"\\\\([\"\\\\])" (cadr m) "\\1"))]
        [(regexp-match #px"^'(.*)'$" s) => (lambda (m) (regexp-replace* #rx"''" (cadr m) "'"))]
        [else s]))

(define (field-line-rx field) (pregexp (string-append "^" (regexp-quote field) "[ \t]*:[ \t]*(.*)$")))

;; The matter a note's text names, or #f.
(define (note-matter text [field (matter-field)])
  (define fm (front-matter-lines text))
  (define v (and fm (for/or ([l (in-list fm)])
                      (define m (regexp-match (field-line-rx field) l))
                      (and m (unquote-value (cadr m))))))
  (and v (not (string=? v "")) v))

;; The first heading, else the file name without its extension.
(define (note-title text path)
  (or (for/or ([l (in-list (take-up-to (lines-of text) 60))])
        (define m (regexp-match #px"^#{1,6}[ \t]+(.+?)[ \t]*#*[ \t]*$" l))
        (and m (cadr m)))
      (path->string (path-replace-extension (file-name-from-path path) #""))))

(define (take-up-to l n) (if (> (length l) n) (take l n) l))

;; ---- finding notes (API gap M1: no Library file listing in rackmac/api) --------------------

(define note-extensions '(#".md" #".markdown"))
(define skipped-dirs '(".git" "node_modules" "compiled" ".svn" ".hg" "__pycache__"))

(define (library-note-files)
  (define folders (let ([v (setting-ref 'library-folders)]) (if (list? v) v '())))
  (remove-duplicates
   (for*/list ([f (in-list folders)] #:when (directory-exists? f)
               [p (in-directory f (lambda (d) (not (member (path->string (file-name-from-path d)) skipped-dirs))))]
               #:when (and (file-exists? p) (member (path-get-extension p) note-extensions)))
     (simplify-path (path->complete-path p)))))

;; The first part of a note is enough to read its front matter.
(define (read-head p)
  (with-handlers ([exn:fail? (lambda (e) #f)])
    (call-with-input-file p (lambda (in) (let ([b (read-bytes 8192 in)]) (if (eof-object? b) "" (bytes->string/utf-8 b #\?)))))))

;; hash: matter name -> list of (cons title path-string), notes in title order. A note open in a
;; tab counts as the tab says (unsaved edits too), not as the file says.
(define (scan-matters)
  (define open (for/hash ([b (in-list (all-buffers))] #:when (send b get-path))
                 (values (simplify-path (path->complete-path (send b get-path))) b)))
  (define groups (make-hash))
  (for ([p (in-list (library-note-files))])
    (define b (hash-ref open p #f))
    (define text (if b (buffer-string b) (read-head p)))
    (define m (and text (note-matter text)))
    (when m
      (hash-update! groups m (lambda (l) (cons (cons (note-title text p) (path->string p)) l)) '())))
  (for/hash ([(m ns) (in-hash groups)])
    (values m (sort ns string-ci<? #:key car))))

(define (matter-names [groups (scan-matters)])
  (sort (hash-keys groups) string-ci<?))

;; ---- writing front matter -----------------------------------------------------------------------

(define (yaml-value v)
  (if (regexp-match? #px"^[\"'#&*!|>%@`\\[\\]{},-]|[:#]\\s|\\s$|^\\s" v)
      (string-append "\"" (regexp-replace* #px"([\"\\\\])" v "\\\\\\1") "\"")
      v))

(define (clean-matter s)
  (define t (string-trim (regexp-replace* #px"\\s+" s " ")))
  (and (not (string=? t "")) t))

;; The edit that gives `text` the matter `name`, as (list start end replacement) over the text's
;; positions, or #f when it cannot be made (a folded front-matter block: API gap M3). Pure.
(define (set-matter-text text name [field (matter-field)])
  (define nl (if (regexp-match? #rx"\r\n" text) "\r\n" "\n"))
  (define new-line (string-append field ": " (yaml-value name)))
  (cond
    [(and (positive? (string-length text)) (char=? (string-ref text 0) (integer->char #xFFFC))) #f]
    [(front-matter-lines text)
     ;; walk the lines with their positions
     (let loop ([pos 0] [ls (lines-of text)] [i 0])
       (define l (car ls))
       (define next (+ pos (string-length l) (string-length nl)))
       (cond
         [(= i 0) (loop next (cdr ls) 1)]
         [(regexp-match? (field-line-rx field) l)
          (list pos (+ pos (string-length l)) new-line)]
         [(regexp-match? #px"^(---|\\.\\.\\.)[ \t]*$" l)          ; the closing fence: add the field before it
          (list pos pos (string-append new-line nl))]
         [else (loop next (cdr ls) (add1 i))]))]
    [else (list 0 0 (string-append "---" nl new-line nl "---" nl))]))

;; The text a new note for `name` starts with.
(define (new-note-text name [field (matter-field)])
  (string-append "---\n" field ": " (yaml-value name) "\n---\n\n"))

;; ---- asking for a matter (API gap M4: no text prompt in rackmac/api) ----------------------------

;; existing-names title -> a matter name, or #f. A parameter so a headless test answers for the person.
(define current-matter-prompt
  (make-parameter
   (lambda (existing title)
     ;; `pick` returns only a listed value, so a name that is not listed is asked for with the
     ;; GUI toolkit's own text prompt.
     (define items (append (for/list ([m (in-list existing)]) (list m "" m))
                           (list (list "New matter…" "" 'new))))
     (define choice (pick title items #:detail-heading ""))
     (cond [(eq? choice 'new) (get-text-from-user title "Matter name:" (ui-parent))]
           [else choice]))))

(define (ask-matter title)
  (define existing (matter-names))
  (define answer ((current-matter-prompt) existing title))
  (and answer (clean-matter answer)))

;; ---- commands ---------------------------------------------------------------------------------

(define (set-matter! name [b (current-buffer)])
  (define text (buffer-string b))                                ; position-aligned with the tab
  (define edit (set-matter-text text name))
  (cond
    [(not edit) (message "This note's front matter is folded. Open it (click the summary line), then try again.") #f]
    [(send b read-only-reason) (message "This note is read-only.") #f]
    [else
     (define-values (start end new) (apply values edit))
     (send b begin-edit-sequence)
     (when (< start end) (send b delete start end))
     (send b insert new start)
     (send b end-edit-sequence)
     #t]))

;; A new note in the Library, through the app's own New Note, then the front matter in it.
(define (new-note-for-matter! name)
  (define before (current-buffer))
  (run-command 'new-note)
  (define b (current-buffer))
  (cond
    [(and (not (eq? b before)) (send b get-path))
     (send b begin-edit-sequence)
     (send b insert (new-note-text name) (send b last-position))
     (send b end-edit-sequence)
     (send b set-position (send b last-position))
     (message "New note for ~a" name)
     b]
    [else #f]))                                                  ; New Note said why (no folder)

(define-command (show-matters)
  #:title "Show Matters"
  #:aliases ("matters" "clients" "client matters")
  #:category "Matters"
  #:help "List your matters and the notes under each."
  #:doc "Open the Matters panel: every matter named in your Library's notes, with its notes under it."
  (set-panel-shown! 'matters #t))

(define-command (hide-matters)
  #:title "Hide Matters"
  #:category "Matters"
  #:help "Close the Matters panel."
  #:when (lambda () (panel-shown? 'matters))
  (set-panel-shown! 'matters #f))

(define-command (new-note-for-matter)
  #:title "New Note for Matter"
  #:aliases ("new matter note" "new client note")
  #:category "Matters"
  #:help "Start a note in your Library for a matter, new or existing."
  #:doc "Choose one of your matters, or name a new one, and start a note in your Library that belongs to it."
  (define name (ask-matter "New Note for Matter"))
  (when name (new-note-for-matter! name)))

(define-command (set-matter)
  #:title "Set Matter for This Note"
  #:aliases ("assign matter" "change matter" "file under matter")
  #:category "Matters"
  #:help "Put this note under a matter."
  #:doc "Choose one of your matters, or name a new one, and write it into this note's front matter. Undo takes it back."
  (define name (ask-matter "Set Matter for This Note"))
  (when name
    (when (set-matter! name) (message "This note is now under ~a" name))))

;; ---- the panel --------------------------------------------------------------------------------

(define (matter-rows)
  (define groups (scan-matters))
  (for/list ([m (in-list (matter-names groups))])
    (define notes (hash-ref groups m))
    (panel-row `(matter ,m)
               (list m (number->string (length notes)))
               `(matter ,m)
               #:children (for/list ([n (in-list notes)])
                            (panel-row `(note ,(cdr n)) (list (car n) "") `(note ,(cdr n) ,m))))))

;; A row's data is (matter NAME) or (note PATH NAME).
(define (data-of r) (and r (panel-row-data r)))
(define (kind-of r) (let ([d (data-of r)]) (and (pair? d) (car d))))
(define (note-row? r) (eq? (kind-of r) 'note))

(define (open-note! r)
  (when (note-row? r)
    (set-current-buffer! (open-file! (cadr (data-of r))))))

(define (new-note-here! r)
  (define d (data-of r))
  (when d (new-note-for-matter! (if (eq? (car d) 'note) (caddr d) (cadr d)))))

(define-panel matters
  #:title "Matters"
  #:place 'right
  #:view (panel-tree-view
          #:columns '("Matter" "Notes")
          #:rows matter-rows
          #:empty "No note has a matter yet. Open a note and choose Set Matter for This Note."
          #:note (lambda ()
                   (and (null? (let ([v (setting-ref 'library-folders)]) (if (list? v) v '())))
                        "Add a Library folder to see its matters."))
          #:detail (lambda (r)
                     (define d (data-of r))
                     (cond [(note-row? r) (cadr d)]
                           [(pair? d) (format "~a: ~a" (matter-field) (cadr d))]
                           [else ""]))
          #:refresh-on '(after-save after-open-file buffers-changed buffer-modified-changed
                         library-changed library-file-changed setting-changed))
  #:actions (list (panel-action "Open" open-note! #:default? #t #:when note-row?)
                  (panel-action "New Note for Matter" new-note-here!)))
