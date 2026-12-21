#lang racket/base
;; Comments edited in a Docling page (docling-view.rkt, docling/sync.rkt, docs/DOCLING-MODE-DESIGN.md
;; §10, dl-comments-edit): added, edited and deleted through the shared annotation API and the Comments
;; panel, as one undo step each, written to the notes layer in Docling's own layout (a comment_section
;; group, the "[author: …, time: …]: " prefix, a reference in the item's `comments`), and read again
;; with their author, initials and time. An unedited comment saves as it was read.
(require "no-front.rkt")   ; first: GUI tests must never take keyboard focus
(require "isolated-home.rkt")
(require rackunit racket/file racket/class racket/list racket/string racket/gui/base racket/runtime-path
         "../rackmac/editor.rkt" "../rackmac/mode.rkt" "../rackmac/modes.rkt" "../rackmac/command.rkt"
         "../rackmac/annotations.rkt" "../rackmac/ext/comments/annotation-panel.rkt" "../rackmac/panels.rkt" "../rackmac/ui/panels-gui.rkt" "../rackmac/panel.rkt"
         "../rackmac/frame.rkt" "../rackmac/date-text.rkt" "../rackmac/settings.rkt" "../rackmac/document.rkt"
         "../rackmac/ext/docling/lang-docling.rkt" "../rackmac/ext/docling/docling-view.rkt" "docling-page-util.rkt"
         "../rackmac/ext/docling/model/json.rkt" "../rackmac/ext/docling/model/model.rkt" "../rackmac/ext/docling/model/sync.rkt"
         "docling-oracle.rkt")

(setting-set! 'author-name "Pat Lee")
(define clock 1790000000)            ; 2026-09-21T14:13:20Z
(current-clock (lambda () clock))
(define f (make-main-frame))

(define dir (make-temporary-file "rackmac-docling-comments-edit~a" 'directory))
(define-runtime-path fixtures "data/docling")
(define (fixture name) (file->string (build-path fixtures name)))
(define (open-text name text)
  (define p (make-temporary-file (string-append "~a-" name) #f dir))
  (call-with-output-file p #:exists 'truncate (lambda (o) (write-string text o)))
  (open-file! p))
(define comments "docx_comments.docx.json")
(define (open) (open-text comments (fixture comments)))
(define (saved b) (string->jdoc (bytes->string/utf-8 (send b file-bytes))))
(define (original) (file->bytes (build-path fixtures comments)))
(define (pos-of b str)
  (define m (regexp-match-positions (regexp-quote str) (page-chars b)))
  (and m (caar m)))
(define par3 "This third paragraph has no comments attached to it.")
(define par1 "This is the first paragraph that has a comment attached to it.")
(define (comment-on b par text)
  (define s (pos-of b par))
  (new-comment! b (add1 s) (+ s 1 (string-length par)) text))
(define (with-text b txt) (findf (lambda (a) (equal? (annotation-text a) txt)) (document-annotations b)))
(define (sound! b) (check-equal? (tree-problems (saved b)) '()))
(define (notes-texts d) (for/list ([t (jref (jdoc-value d) "texts")] #:when (equal? (jref t "content_layer" "") "notes")) (jref t "text")))
(define (note-groups d) (for/list ([g (jref (jdoc-value d) "groups")] #:when (equal? (jref g "label" "") "comment_section")) g))

(test-case "the panel offers add, edit and delete, and no replies, resolving or suggestions"
  (define b (open))
  (check-eq? (annotations-editable b) #t)
  (for ([cap '(add edit delete)]) (check-true (annotation-capable? b cap) (symbol->string cap)))
  (for ([cap '(reply resolve suggest)]) (check-false (annotation-capable? b cap) (symbol->string cap)))
  (define newer (open-text "newer.json" (string-replace (fixture comments) "\"1.10.0\"" "\"1.11.0\"")))
  (check-regexp-match #rx"read-only" (annotations-editable newer))
  (check-exn exn:fail:user? (lambda () (comment-on newer par3 "no")) "a newer schema refuses the change"))

(test-case "a new comment is written in Docling's layout and read back with its author, initials and time"
  (define b (open))
  (define a (comment-on b par3 "Please cite the source."))
  (check-equal? (annotation-text a) "Please cite the source.")
  (check-equal? (length (document-annotations b)) 4)
  (check-equal? (annotation-quote b a) par3 "anchored on the paragraph's text")
  (define d (saved b))
  (check-equal? (tree-problems d) '())
  (check-equal? (length (note-groups d)) 4)
  (define g (last (note-groups d)))
  (check-equal? (jref g "name") "comment-3")
  (check-equal? (jref g "content_layer") "notes")
  (check-equal? (jref (jref g "parent") "$ref") "#/body")
  (define t (docling-item d (jref (car (jref g "children")) "$ref")))
  (check-equal? (jref t "text") "[author: Pat Lee (PL), time: 2026-09-21T14:13:20.000+00:00]: Please cite the source.")
  (check-equal? (jref t "orig") (jref t "text"))
  (check-equal? (jref t "content_layer") "notes")
  (define item (for/first ([x (jref (jdoc-value d) "texts")] #:when (equal? (jref x "text" "") par3)) x))
  (check-equal? (map (lambda (c) (jref c "$ref")) (jref item "comments")) (list (jref g "self_ref")))
  ;; reading the saved file shows it
  (define b2 (open-text comments (bytes->string/utf-8 (send b file-bytes))))
  (define as (document-annotations b2))
  (check-equal? (length as) 4)
  (define a2 (with-text b2 "Please cite the source."))
  (check-equal? (annotation-author a2) "Pat Lee")
  (check-equal? (annotation-time a2) clock)
  (check-equal? (annotation-text a2) "Please cite the source.")
  (check-equal? (annotation-quote b2 a2) par3)
  (define c (last (block-comments (for/first ([x (docling-blocks (saved b2))] #:when (equal? (apply string-append (map run-text (block-runs x))) par3)) x))))
  (check-equal? (comment-initials c) "PL")
  ;; the other comments are as they were
  (check-equal? (take (notes-texts d) 3) (notes-texts (string->jdoc (fixture comments)))))

(test-case "editing keeps the author and time, and touches nothing else"
  (define b (open))
  (define before (send b file-bytes))
  (define a (second (document-annotations b)))
  (edit-annotation! b a "Jane's reworded note.")
  (define d (saved b))
  (check-equal? (check-equal? (tree-problems d) '()) (void))
  (check-equal? (second (notes-texts d))
                (string-replace (second (notes-texts (string->jdoc (fixture comments))))
                                (annotation-text a) "Jane's reworded note."))
  (check-equal? (annotation-text (second (document-annotations b))) "Jane's reworded note.")
  (check-equal? (annotation-author (second (document-annotations b))) "Jane Editor")
  (check-equal? (annotation-time (second (document-annotations b))) (annotation-time a))
  (check-equal? (first (notes-texts d)) (first (notes-texts (string->jdoc (fixture comments)))))
  (check-equal? (third (notes-texts d)) (third (notes-texts (string->jdoc (fixture comments)))))
  ;; an edit back to the original text saves the original file
  (edit-annotation! b (second (document-annotations b)) (annotation-text a))
  (check-equal? (send b file-bytes) before)
  (define (anonymous) (third (document-annotations b)))
  (edit-annotation! b (anonymous) "Still anonymous.")
  (check-equal? (third (notes-texts (saved b))) "[time: 2026-01-04T05:48:07.000+00:00]: Still anonymous." "its prefix, as it was read, is kept"))

(test-case "deleting removes the reference, the group and its text; the file renumbers as Docling does"
  (define b (open))
  (define a (first (document-annotations b)))
  (delete-annotation! b a)
  (check-equal? (length (document-annotations b)) 2)
  (define d (saved b))
  (check-equal? (tree-problems d) '())
  (check-equal? (length (note-groups d)) 2)
  (check-equal? (length (notes-texts d)) 2)
  (check-false (for/or ([t (jref (jdoc-value d) "texts")]) (and (jref t "comments" #f) (pair? (jref t "comments")) (equal? (jref (car (jref t "comments")) "$ref") "#/groups/2"))))
  (define b2 (open-text comments (bytes->string/utf-8 (send b file-bytes))))
  (check-equal? (map annotation-author (document-annotations b2)) '("Jane Editor" "")))

(test-case "add, edit and delete are each one undo step, and undo and redo bring the comments back"
  (define b (open))
  (define a (comment-on b par3 "First draft."))
  (define added (send b file-bytes))
  (edit-annotation! b (find-annotation b (annotation-id a)) "Second draft.")
  (define edited (send b file-bytes))
  (check-not-equal? edited added)
  (send (pg b) undo)
  (check-equal? (send b file-bytes) added)
  (check-true (and (with-text b "First draft.") #t) "undo shows the earlier words")
  (send (pg b) undo)
  (check-equal? (send b file-bytes) (original))
  (check-equal? (length (document-annotations b)) 3 "undo removes the new comment from the panel")
  (send (pg b) redo)
  (check-equal? (send b file-bytes) added)
  (check-equal? (length (document-annotations b)) 4)
  (send (pg b) redo)
  (check-equal? (send b file-bytes) edited)
  (delete-annotation! b (with-text b "Second draft."))
  (check-equal? (send b file-bytes) (original) "added, edited and deleted: the file is as it was read")
  (send (pg b) undo)
  (check-equal? (send b file-bytes) edited)
  (check-equal? (length (document-annotations b)) 4))

(test-case "a new comment survives typing, a structural command and re-rendering"
  (define b (open))
  (comment-on b par3 "Keep me.")
  (send (pg b) insert "Really. " (pos-of b par3))
  (check-true (and (with-text b "Keep me.") #t))
  (define s (pos-of b "Really. This third"))
  (send (pg b) set-position (+ s 12))
  (set-current-buffer! b)
  (run-command 'docling-enter)
  (check-equal? (length (document-annotations b)) 4)
  (docling-rerender! b)
  (check-equal? (length (document-annotations b)) 4)
  (define d (saved b))
  (check-equal? (tree-problems d) '())
  (check-equal? (count (lambda (t) (regexp-match? #rx"Keep me[.]$" t)) (notes-texts d)) 1 "written once")
  (check-equal? (length (note-groups d)) 4))

(test-case "a comment on a paragraph made by Enter is written too"
  (define b (open))
  (set-current-buffer! b)
  (send (pg b) set-position (+ (pos-of b par3) 12))
  (run-command 'docling-enter)
  (define second-half (pos-of b "aragraph has no comments"))
  (new-comment! b (add1 second-half) (+ second-half 9) "On the new item.")
  (define d (saved b))
  (check-equal? (tree-problems d) '())
  (check-equal? (length (note-groups d)) 4)
  (define b2 (open-text comments (bytes->string/utf-8 (send b file-bytes))))
  (check-true (and (with-text b2 "On the new item.") #t)))

(test-case "a comment shared by two items: deleting it from one keeps the group for the other"
  (define d (string->jdoc (fixture comments)))
  (define v (jdoc-value d))
  (define texts* (for/list ([t (jref v "texts")] [i (in-naturals)])
                   (if (= i 3) (jset t "comments" (append (jref t "comments" '()) (list (jobj (list (cons "$ref" "#/groups/0")))))) t)))
  (define b (open-text "shared.json" (jdoc->string (struct-copy jdoc d [value (jset v "texts" texts*)]))))
  (check-equal? (length (document-annotations b)) 4)
  (delete-annotation! b (third (document-annotations b)))   ; the second item's
  (define out (saved b))
  (check-equal? (tree-problems out) '())
  (check-equal? (length (note-groups out)) 3 "still named by the first item")
  (check-equal? (length (document-annotations b)) 3)
  (delete-annotation! b (first (document-annotations b)))
  (check-equal? (length (note-groups (saved b))) 2 "named by nothing now: gone")
  (check-equal? (tree-problems (saved b)) '()))

(test-case "a comment cannot be put on a table or a picture yet"
  (define name "unit_test_formatting.docx.json")
  (define b (open-text name (fixture name)))
  (define tbl (for/first ([p (in-range (add1 (last-paragraph b)))] #:when (let ([i (paragraph-info b p)]) (and i (eq? (hd-kind i) 'table))) ) p))
  (when tbl
    (define s (paragraph-start b tbl))
    (check-exn exn:fail:user? (lambda () (new-comment! b (add1 s) (+ s 2) "x")))))

(test-case "the Comments panel edits and deletes Docling comments, and shows no Reply or Resolve"
  (define b (open))
  (set-current-buffer! b)
  (run-command 'toggle-comments)
  (define v (panel-view-for 'comments))
  (check-false (send v action-shown? "Reply…"))
  (check-false (send v action-shown? "Resolve"))
  (send v select-key! (annotation-id (first (document-annotations b))))
  (check-true (send v action-enabled? "Edit…"))
  (check-true (send v action-enabled? "Delete"))
  (parameterize ([ask-edit-text (lambda (title current) (string-append current " Revised."))])
    (send v run-action-named! "Edit…"))
  (check-regexp-match #rx"Revised[.]$" (annotation-text (first (document-annotations b))))
  (check-regexp-match #rx"Revised[.]$" (first (notes-texts (saved b))))
  (send v select-key! (annotation-id (first (document-annotations b))))
  (send v run-action-named! "Delete")
  (check-equal? (length (document-annotations b)) 2)
  (check-equal? (length (note-groups (saved b))) 2)
  (run-command 'toggle-comments))

(test-case "docling-core accepts the file with added, edited and deleted comments (skipped without it)"
  (cond
    [(docling-core-available?)
     (define b (open))
     (comment-on b par3 "Oracle.")
     (edit-annotation! b (first (document-annotations b)) "Changed.")
     (delete-annotation! b (second (document-annotations b)))
     (check-equal? (validate-with-docling-core (list (bytes->string/utf-8 (send b file-bytes)))) '())]
    [else (displayln "docling-comments-edit-test: docling-core is not installed; the oracle check is skipped.")]))

(test-case "the shared API: a session store edits and deletes; ids stay findable"
  (define t (new-buffer! "Memo" #:mode 'text-mode #:shown? #f #:text "Some words to comment on."))
  (define a (new-comment! t 0 4 "First"))
  (edit-annotation! t a "Changed")
  (check-equal? (annotation-text (first (document-annotations t))) "Changed")
  (delete-annotation! t a)
  (check-equal? (document-annotations t) '()))
