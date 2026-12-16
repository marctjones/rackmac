#lang racket/base
;; basic-document%: a document provider's starting point (docs/PLATFORM-DESIGN.md §10.3, proposal 2; #544).
;; A Language whose file is not text (a key-value file shown as a table, say) supplies a codec whose load
;; half makes one of these over the extension's own model and attaches it to the tab; frame.rkt then
;; shows its view where the editor goes. It implements document<%> (with the three methods core sends
;; without checking, begin-edit-sequence, end-edit-sequence and can-do-edit-operation?, which the
;; interface states since #560) and document-view<%> (with its outline, none by default), with working
;; defaults, so an extension overrides only what its document does.
;;
;; The view is described, not drawn (owner, 2026-12-13, PLATFORM-DESIGN §10.5 question 6): the
;; extension overrides `describe-view` to return a panel view (panel-table-view, panel-list-view,
;; panel-tree-view or panel-form-view, over its model) and `view-actions` to return panel-actions;
;; Rackmac draws it with its own controls (ui/panel-view.rkt), as it draws a registered panel.
;;
;; The defaults: no selection and no text editing (the selection is the view's row); no undo; the
;; visible text is the view's rows, one per line, cells joined by a tab (what the word count and Find
;; read); Save writes what the Language's codec's save half makes (the tab's file-bytes); the modified
;; flag is kept in step with the tab's, as the table and the .docx documents keep theirs; the edit
;; version counts `changed!` calls. The extension calls `changed!` after it changes its model: the
;; version goes up, the tab is marked modified, the view shows the new rows, and the status bar hears.
;;
;; The tab's own text% stays empty and locked (there is no copy of the document in it), as a tab in
;; the new text engine's is.
(require racket/class racket/gui/base racket/string
         "document.rkt" "document-view.rkt" "panel.rkt" "hook.rkt" (only-in "editor.rkt" message)
         (only-in "ui/panel-view.rkt" panel-view%)
         (only-in "mode.rkt" mode-codec codec-save) (only-in "fileio.rkt" decode-file))
(provide basic-document% basic-document-of)

(define basic-document%
  (class* object% (document-view<%>)
    ;; tab: the buffer% the document is attached to. read-only: #f, or why it cannot be edited
    ;; (the tab's own reason, a binary or a newer file, comes first).
    (init-field tab [read-only #f])
    (super-new)
    (define version 0)
    (define saved-version 0)
    (define forced-modified? #f)
    (define mirroring? #f)
    (define view #f)
    ;; The Language whose codec attached this document (the tab is set to it before its load half runs).
    (define language (and (object-method-arity-includes? tab 'get-mode 0) (send tab get-mode)))
    (define/public (document-language) language)

    (when (object-method-arity-includes? tab 'call-with-write-access 1)
      (send tab call-with-write-access (lambda () (send tab erase)))
      (send tab lock #t))

    ;; ---- what an extension overrides ----
    ;; The view: a panel view description over the model (rows read when the view is made, and after
    ;; each changed!). The default shows no rows.
    (define/public (describe-view) (list-view #:rows (lambda () '())))
    ;; The buttons under it: a list of panel-action, run on the selected row.
    (define/public (view-actions) '())
    ;; The view's heading.
    (define/public (view-title) (send tab get-name))
    ;; What capabilities it claims (document.rkt's document-supports?): none, so the text tools stay off.
    (define/public (document-capabilities) '())

    ;; ---- for the extension ----
    (define/public (get-tab) tab)
    (define/public (current-view) view)
    ;; The model changed: a new edit version, the tab marked modified, the view refreshed.
    (define/public (changed!)
      (set! version (add1 version))
      (note-modified!)
      (refresh-view!))
    ;; The view shows the rows the description gives now (no edit, nothing modified).
    (define/public (refresh-view!) (when view (send view refresh!)))
    (define/public (set-read-only! why) (set! read-only why) (run-hook 'status-changed))

    ;; ---- document<%> ----
    (define/public (get-start-position) 0)
    (define/public (get-end-position) 0)
    (define/public (set-position s [e 'same] . _) (void))
    (define/public (insert str [start 'same] [end 'same] . _) (void))
    (define/public (delete [start 'start] [end 'back] . _) (void))
    (define/public (can-undo?) #f)
    (define/public (can-redo?) #f)
    (define/public (undo) (void))
    (define/public (redo) (void))
    (define/public (find-string str [direction 'forward] [start 'start] [end 'eof] [get-start? #t] [case? #t]) #f)
    ;; The selected row's text, onto the clipboard.
    (define/public (copy [extend? #f] [time 0] . _)
      (define lst (and view (send view get-list)))
      (define t (and lst (send lst projection-selected-text)))
      (when (and (string? t) (not (string=? t "")))
        (send the-clipboard set-clipboard-string t time)
        (run-hook 'text-copied this t)))
    ;; The rows as text, one per line, cells joined by a tab (panel.rkt's view-lines).
    (define/public (document-text [start 0] [end 'eof] #:keep-positions? [keep? #f])
      (define all (string-join (view-lines (describe-view)) "\n"))
      (define e (if (eq? end 'eof) (string-length all) (min end (string-length all))))
      (substring all (max 0 (min start e)) e))
    ;; What Save writes: the codec's save half, through the tab (buffer.rkt's file-bytes). A codec's
    ;; save half must therefore not ask the document for file-bytes.
    (define/public (file-bytes) (send tab file-bytes))
    (define/public (save-to! p)
      (call-with-output-file p (lambda (o) (write-bytes (file-bytes) o)) #:exists 'truncate))
    (define/public (is-modified?) (or forced-modified? (not (= version saved-version))))
    (define/public (set-modified m)
      (if m (set! forced-modified? #t) (note-saved!))
      (note-modified!))
    (define/public (note-saved!) (set! saved-version version) (set! forced-modified? #f))
    (define/public (mark-modified-by-tab!) (unless mirroring? (set! forced-modified? #t)))
    (define (note-modified!)
      (when (object-method-arity-includes? tab 'set-modified 1)
        (set! mirroring? #t)
        (send tab set-modified (is-modified?))
        (set! mirroring? #f))
      (run-hook 'status-changed))
    (define/public (take-focus!) (when view (send view focus)))
    (define/public (edit-version) version)
    (define/public (read-only-reason) (or (send tab read-only-reason) read-only))
    (define/public (typing-refusal) (or (read-only-reason) "This document is edited through its view."))

    ;; Sent without a check by core; no text edits here, so nothing to group.
    (define/public (begin-edit-sequence . _) (void))
    (define/public (end-edit-sequence . _) (void))
    (define/public (can-do-edit-operation? op [recursive? #t])
      (and (memq op '(copy select-all)) #t))

    ;; ---- document-view<%> ----
    (define/public (make-view parent)
      (set! view (new panel-view% [parent parent]
                      [panel (make-document-panel 'document (view-title) (describe-view) (view-actions))]))
      view)
    (define/public (release-view!)
      (when view
        (send view dispose!)
        (set! view #f)))
    (define/public (select-all)
      (define lst (and view (send view get-list)))
      (when lst (send lst projection-select-all!)))
    (define/public (print-document!) (message "Printing is not built for this kind of document."))
    ;; Its headings, for the Outline and rackmac/api's buffer-outline (document-view<%>; #560): a list
    ;; of structure-heading, from and to being offsets in document-text. None by default.
    (define/public (document-outline) '())))

(define (basic-document-of b)
  (define d (buffer-document b))
  (and (is-a? d basic-document%) d))

;; After a save the file on disk is what the document holds.
(add-hook! 'after-save (lambda (b) (define d (basic-document-of b)) (when d (send d note-saved!))))
;; The tab left the Language that attached its document (another Language chosen, Save As under a name
;; another Language claims): the file as that Language's codec writes it goes into the tab's text%, as
;; text, with the modified state, and the document goes; so Save then writes that text, not an empty
;; tab, and nothing is lost. As lang-plain-text.rkt does when a tab leaves the new engine.
(add-hook! 'mode-changed
           (lambda (b)
             (define d (basic-document-of b))
             (when (and d (not (eq? (send b get-mode) (send d document-language))))
               (define c (mode-codec (send d document-language)))
               (define bs (if c ((codec-save c) b) #""))
               (define-values (text enc eol note) (decode-file bs))
               (define modified? (send d is-modified?))
               (send d release-view!)
               (detach-document! b)
               (send b local-set! 'encoding enc)
               (send b local-set! 'eol eol)
               (send b call-with-write-access
                     (lambda () (send b erase) (send b insert text 0) (send b set-position 0)))
               (unless (send b read-only-reason) (send b lock #f))
               (send b clear-undos)
               (send b set-modified modified?)
               (run-hook 'buffers-changed))))       ; frame.rkt shows the canvas in the view's place
;; A tab marked modified from outside (a backup restored) makes its document say so.
(add-hook! 'buffer-modified-changed
           (lambda (b)
             (define d (basic-document-of b))
             (when (and d (send b is-modified?)) (send d mark-modified-by-tab!))))
