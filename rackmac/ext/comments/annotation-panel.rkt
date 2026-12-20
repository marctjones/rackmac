#lang racket/base
;; The Comments panel (DESIGN.md §1, Shared foundations item 6; docs/TEXT-FIRST-SURFACES-DESIGN.md
;; §7): the one native panel, in the window's right-hand slot, that shows the comments and
;; suggestions of the current document, whatever stores them (rackmac/annotations.rkt). It is a
;; panel description like any extension's (rackmac/panel.rkt): threads are rows, replies are rows
;; under them, and the actions work on the selected thread.
;;
;; Selecting a thread selects its text in the document; moving the caret into commented text
;; selects its thread. A document's tracked changes are suggestions here, so the panel is also the
;; reviewing pane (rd-changes-pane): its filter offers each author's changes, and Accept All by Author
;; and Reject All by Author resolve the selected change's author's. View > Show Comments shows the panel, Edit > New Comment… adds a comment on
;; the selection, and Save Review as Note keeps the review on record as a Markdown note beside
;; the document (the only way a Markdown note's comments outlive the session).
(require racket/class racket/gui/base racket/list racket/string racket/path racket/file
         "../../annotations.rkt" "../../panel.rkt" "../../panels.rkt" "../../command.rkt" "../../editor.rkt" "../../hook.rkt"
         "../../fileio.rkt" (only-in "../../date-text.rkt" date-time-string) "../../document-kind.rkt"
         (only-in "../../buffer-api.rkt" replace-range! set-buffer-selection!) (only-in "../../mode.rkt" find-mode))
(provide ask-reply-text ask-edit-text panel-document save-review-as-note!
         annotation-summary annotation-detail-text)

;; Dialogs that ask something are parameters, so tests answer them. (New Comment declares its
;; argument instead: tests answer it through `call-with-answers`.)
(define ask-reply-text
  (make-parameter (lambda (title) (get-text-from-user title "Reply:" (ui-parent) ""))))
;; (title current-text) -> the new text, or #f
(define ask-edit-text
  (make-parameter (lambda (title current) (get-text-from-user title "Comment:" (ui-parent) current))))

;; The document the panel shows: the current one, or #f when none is open (asking for the
;; current buffer then would make a placeholder document).
(define (panel-document) (and (not (no-document-open?)) (current-buffer)))

;; ---- what a thread says ---------------------------------------------------------------------

(define (first-line s)
  (define l (car (append (string-split s "\n") '(""))))
  (if (> (string-length l) 120) (string-append (substring l 0 119) "…") l))

(define (who s) (if (string=? (string-trim s) "") "No name" s))

;; The list's first column: a comment's first line, or what a suggestion would change (a
;; formatting change says so through its detail, since its text does not change).
(define (annotation-summary doc a)
  (cond
    [(and (eq? (annotation-kind a) 'suggestion) (annotation-detail a)) (first-line (annotation-detail a))]
    [(and (eq? (annotation-kind a) 'suggestion) (eq? (annotation-state a) 'resolved))
     (format "Suggested “~a”" (first-line (annotation-replacement a)))]
    [(eq? (annotation-kind a) 'suggestion)
     (format "Replace “~a” with “~a”" (first-line (or (annotation-quote doc a) ""))
             (first-line (annotation-replacement a)))]
    [(string=? (string-trim (annotation-text a)) "") "(empty comment)"]
    [else (first-line (annotation-text a))]))

(define (state-label a)
  (case (annotation-outcome a)
    [(accepted) "Accepted"]
    [(rejected) "Rejected"]
    [else (case (annotation-state a) [(resolved) "Resolved"] [(outdated) "Outdated"] [else "Open"])]))

(define (when-label secs) (if secs (date-time-string secs) "No date"))

(define (annotation-detail-text doc a)
  (define q (annotation-quote doc a))
  (string-join
   (filter values
           (list (format "~a · ~a · ~a" (who (annotation-author a)) (when-label (annotation-time a))
                         (state-label a))
                 (and q (not (string=? q "")) (format "On “~a”" (first-line q)))
                 (annotation-detail a)
                 (and (eq? (annotation-kind a) 'suggestion) (not (annotation-detail a))
                      (format "Replace with “~a”" (annotation-replacement a)))
                 (and (not (string=? (string-trim (annotation-text a)) "")) (annotation-text a))
                 (and (pair? (annotation-replies a))
                      (string-join (for/list ([r (in-list (annotation-replies a))])
                                     (format "~a, ~a: ~a" (who (reply-author r)) (when-label (reply-time r))
                                             (reply-text r)))
                                   "\n"))))
   "\n"))

;; ---- the panel ------------------------------------------------------------------------------

;; All, Comments, every suggestion and change, then each author's changes.
(define (panel-filters)
  (define d (panel-document))
  (append (list (cons "All" (lambda (r) #t))
                (cons "Comments" (lambda (r) (eq? (annotation-kind (thread r)) 'comment)))
                (cons "Suggestions and changes" (lambda (r) (eq? (annotation-kind (thread r)) 'suggestion))))
          (for/list ([who (in-list (if d (suggestion-authors d) '()))])
            (cons (format "Changes by ~a" (if (string=? (string-trim who) "") "No name" who))
                  (lambda (r) (and (eq? (annotation-kind (thread r)) 'suggestion)
                                   (equal? (annotation-author (thread r)) who)))))))

(define (thread-rows)
  (define d (panel-document))
  (if (not d)
      '()
      (for/list ([a (in-list (document-annotations d))])
        (row (annotation-id a)
             (list (annotation-summary d a)
                   (if (eq? (annotation-state a) 'open)
                       (who (annotation-author a))
                       (format "~a · ~a" (who (annotation-author a)) (state-label a))))
             a
             #:children (for/list ([r (in-list (annotation-replies a))] [i (in-naturals)])
                          (row (list (annotation-id a) i) (list (first-line (reply-text r)) (who (reply-author r)))
                               a))))))

(define (note-line)
  (define d (panel-document))
  (cond
    [(not d) #f]
    [else
     (define e (annotations-editable d))
     (cond
       [(string? e) e]
       [else
        (define as (document-annotations d))
        (define open (count (lambda (a) (eq? (annotation-state a) 'open)) as))
        (if (null? as) "" (format "~a open, ~a resolved or outdated" open (- (length as) open)))])]))

(define (editable? d) (and d (eq? (annotations-editable d) #t)))
;; Editable, and the format can store this action (a Docling comment has no replies or
;; resolved state).
(define (can? d cap) (and (editable? d) (annotation-capable? d cap)))
;; An action the current document's format cannot store is hidden, not only disabled (Track 2's
;; request): a Docling note never shows Reply. With no document open, every button shows.
(define (stores? cap) (lambda () (define d (panel-document)) (or (not d) (annotation-capable? d cap))))
(define (thread r) (and r (row-data r)))
(define (state-of r) (and (thread r) (annotation-state (thread r))))
(define (suggestion? r) (and (thread r) (eq? (annotation-kind (thread r)) 'suggestion)))

(define (with-document proc) (lambda (r) (define d (panel-document)) (when (and d r) (proc d (thread r)))))

(define-panel comments
  #:title "Comments"
  #:place 'right
  #:view (tree-view #:columns '("Comment" "By")
                    #:rows thread-rows
                    #:detail (lambda (r) (define d (panel-document)) (if d (annotation-detail-text d (thread r)) ""))
                    #:note note-line
                    #:empty "No comments yet. Select text, then choose Edit > New Comment…"
                    #:refresh-on '(annotations-changed current-buffer-changed buffers-changed)
                    #:on-select (lambda (r) (define d (panel-document)) (when d (reveal-annotation! d (thread r))))
                    ;; a negotiated .docx can carry hundreds of tracked changes beside a few comments, by
                    ;; several people: one filter per author, asked again for each document
                    #:filters panel-filters)
  #:actions
  (list (panel-action "Reply…"
                      (with-document (lambda (d a)
                                       (define s ((ask-reply-text) "Reply"))
                                       (when (and s (not (string=? (string-trim s) ""))) (reply-to! d a s))))
                      #:when (lambda (r) (and r (can? (panel-document) 'reply)))
                      #:shown? (stores? 'reply))
        (panel-action "Edit…"
                      (with-document (lambda (d a)
                                       (define s ((ask-edit-text) "Edit Comment" (annotation-text a)))
                                       (when (and s (not (string=? (string-trim s) "")) (not (equal? s (annotation-text a))))
                                         (edit-annotation! d a s))))
                      #:when (lambda (r) (and r (eq? (annotation-kind (thread r)) 'comment) (can? (panel-document) 'edit)))
                      #:shown? (stores? 'edit))
        (panel-action "Delete" (with-document delete-annotation!)
                      #:when (lambda (r) (and r (eq? (annotation-kind (thread r)) 'comment) (can? (panel-document) 'delete)))
                      #:shown? (stores? 'delete))
        (panel-action "Resolve" (with-document resolve-annotation!)
                      #:when (lambda (r) (and (eq? (state-of r) 'open) (can? (panel-document) 'resolve)))
                      #:shown? (stores? 'resolve))
        (panel-action "Reopen" (with-document reopen-annotation!)
                      #:when (lambda (r) (and (eq? (state-of r) 'resolved) (can? (panel-document) 'resolve)))
                      #:shown? (stores? 'resolve))
        (panel-action "Accept" (with-document accept-suggestion!)
                      #:when (lambda (r) (define d (panel-document))
                               (and d (suggestion? r) (can-accept? d (thread r)))))
        (panel-action "Reject" (with-document reject-suggestion!)
                      #:when (lambda (r) (and (suggestion? r) (eq? (state-of r) 'open) (editable? (panel-document)))))
        (panel-action "Accept All by Author"
                      (with-document (lambda (d a) (resolve-by-author! d (annotation-author a) 'accept)))
                      #:when (lambda (r) (and (suggestion? r) (eq? (state-of r) 'open) (editable? (panel-document)))))
        (panel-action "Reject All by Author"
                      (with-document (lambda (d a) (resolve-by-author! d (annotation-author a) 'reject)))
                      #:when (lambda (r) (and (suggestion? r) (eq? (state-of r) 'open) (editable? (panel-document)))))
        (panel-action "Save Review as Note"
                      (lambda (r) (define d (panel-document)) (when d (save-review-as-note! d)))
                      #:when (lambda (r) (define d (panel-document)) (and d (pair? (document-annotations d)))))))

;; Moving the caret into commented text selects its thread (without revealing it again). The
;; document's provider says which annotations are under the selection (a .docx view knows its
;; own selection); a model-owned document runs 'status-changed when its selection moves.
(add-hook! 'status-changed
           (lambda ()
             (define v (panel-view-for 'comments))
             (define d (panel-document))
             (when (and v d)
               (define ids (annotation-ids-at-selection d))
               (define sel (send v selected-row))
               (when (and (pair? ids) (not (and sel (member (annotation-id (row-data sel)) ids))))
                 (send v select-key! (car ids))))))

;; ---- Save Review as Note --------------------------------------------------------------------

(define (document-title doc)
  (define p (send doc get-path))
  (define name (if p (path->string (file-name-from-path p)) (send doc get-name)))
  (regexp-replace #rx"[.][^.]*$" name ""))

(define (unused-path dir name)
  (define base (regexp-replace #rx"[.]md$" name ""))
  (let loop ([n 1])
    (define p (build-path dir (if (= n 1) name (format "~a ~a.md" base n))))
    (if (or (file-exists? p) (directory-exists? p)) (loop (add1 n)) p)))

;; Writes the review beside the document as "<title> — Review.md" (never over an existing file),
;; or, for a document that has no file yet, opens it as a new untitled note. Returns the path
;; written, or the new document.
(define (save-review-as-note! doc)
  (define title (document-title doc))
  (define md (review->markdown title (document-annotations doc) (lambda (a) (annotation-quote doc a))))
  (define p (send doc get-path))
  (cond
    [p
     (define target (unused-path (path-only (path->complete-path p)) (review-note-name title)))
     (safe-write-bytes! target (string->bytes/utf-8 md))
     (message "Saved the review as ~a." (path->string (file-name-from-path target)))
     target]
    [else
     ;; a Markdown tab where Markdown files open (G2), a plain one when the Markdown extension is out; the review typed
     ;; into it, so it is unsaved
     ;; and one Undo away
     (define b (new-buffer! (review-note-name title) #:mode (if (find-mode 'markdown-mode) 'markdown-mode 'text-mode)))   ; plain text when Markdown is out
     (replace-range! 0 0 md b)
     (set-buffer-selection! 0 0 b)
     (set-current-buffer! b)
     b]))

;; ---- commands -------------------------------------------------------------------------------

(define-command (toggle-comments)
  #:icon "comment"
  #:aliases ("show comments" "hide comments" "comments" "review comments" "suggestions" "comments panel")
  #:help "Show or hide the comments and suggestions on this document."
  #:when (lambda () (or (panel-shown? 'comments) (document-open?)))   ; closing the panel stays possible
  #:title "Show Comments" #:menu "View" #:menu-order 24
  #:checked (lambda () (panel-shown? 'comments))
  (set-panel-shown! 'comments (not (panel-shown? 'comments))))

(define-command (new-comment [s (ask-text "Comment" #:describe "a comment")])
  #:icon "comment"
  #:aliases ("add comment" "insert comment" "comment on selection" "annotate")
  #:help "Comment on the selected text."
  #:title "New Comment…" #:menu "Edit" #:menu-order 55
  #:when (lambda ()
           (define d (panel-document))
           (and d (let ([sel (annotation-selection d)]) (< (car sel) (cdr sel))) (can? d 'add)))
  (define d (panel-document))
  (when (not (string=? (string-trim s) ""))      ; a blank comment does nothing
    (define sel (annotation-selection d))
    (define a (new-comment! d (car sel) (cdr sel) s))
    (set-panel-shown! 'comments #t)
    (define v (panel-view-for 'comments))
    (when v (send v select-key! (annotation-id a)))))

(define-command (save-review-as-note)
  #:icon "save"
  #:aliases ("save comments" "export comments" "review note" "save review")
  #:help "Save this document's comments and suggestions as a new note beside it."
  #:title "Save Review as Note" #:menu #f
  #:when (lambda () (define d (panel-document)) (and d (pair? (document-annotations d))))
  (save-review-as-note! (panel-document)))
