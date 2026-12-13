#lang racket/base
;; A plain-text document in the new engine (docs/TEXT-ENGINE-DESIGN.md §8, Phase 3; PLATFORM-DESIGN
;; §10.3): document<%> and document-view<%> over a rackmac-text editor-state, shown in the engine's
;; own view (view.rkt). The state is the one source of truth: the tab (a buffer%) holds no copy of
;; the text, only its path, Language, encoding, line endings, read-only reason and modified flag.
;; What reads a tab's text reads it here, through text-model<%> (document.rkt) and buffer-caret.rkt.
;;
;; As table-document% and docx-document% do, this keeps the tab's modified flag in step (Save,
;; the tab's dot, closing) and hears from the tab when it is marked modified from outside (a
;; backup restored). Unlike them it runs 'text-changed for the tab after each edit, since no
;; text% edit does it: the word count, recovery's autosave and the status bar listen there.
;;
;; The modified state is the undo tree's position: the document is unmodified exactly when the
;; history is at the step that was saved, so undoing back to it clears the dot, as text% does.
(require racket/class racket/gui/base
         "view.rkt" "layout.rkt" "../text-lib.rkt"
         "../document.rkt" "../document-view.rkt" "../hook.rkt" "../fileio.rkt"
         (only-in "../editor.rkt" message)
         (only-in "../theme.rkt" prose-face mono-face font-size)
         (only-in "../input.rkt" event->key)
         (only-in "../keymap.rkt" lookup-key)
         (only-in "../command.rkt" find-command command-enabled? run-command/safe))
(provide engine-document% engine-document-of make-engine-state engine-view-font)

;; A state with the extensions a plain-text document has: undo (typing within 500 ms joins a step)
;; and folds (the view draws them; none are made yet).
(define (make-engine-state str)
  (make-editor-state str #:extensions (list (history-extension) fold-extension)))

;; The font plain text is drawn in: the prose face at the editor's size, or the code face.
(define (engine-view-font #:code? [code? #f])
  (make-font #:size (+ font-size 1) #:face (if code? mono-face prose-face)
             #:family (if code? 'modern 'roman) #:size-in-pixels? #t))

(define (engine-document-of b)
  (define d (buffer-document b))
  (and (is-a? d engine-document%) d))

(define engine-document%
  (class* object% (document-view<%> text-model<%>)
    (super-new)
    ;; tab: the buffer% this document is attached to. state: the editor-state read from the file.
    ;; wrap?: wrap at the prose measure (a note) or not at all (scrolled sideways).
    (init-field tab state [wrap? #t])
    (define sd (make-shared-doc state #:guard (lambda (tr) (edit-allowed?))))
    (define saved-node (history-current (state-history state)))
    (define forced-modified? #f)
    (define mirroring? #f)             ; the tab's flag is being set from here: not the person's doing
    (define version 0)
    (define view #f)

    ;; ---- what the view and the readers use ----
    (define/public (get-tab) tab)
    (define/public (get-shared-doc) sd)
    (define/public (get-state) (shared-doc-state sd))
    (define/public (current-view) view)
    (define/public (document-capabilities) '(text-model))
    (define (st) (shared-doc-state sd))
    (define (txt) (editor-state-text (st)))
    (define (main) (selection-main (editor-state-selection (st))))

    ;; ---- text-model<%> ----
    (define/public (text-length) (editor-state-length (st)))
    (define/public (text-selection) (let ([m (main)]) (cons (sel-range-from m) (sel-range-to m))))
    (define/public (text-position->line pos) (text-offset->line (txt) (max 0 (min pos (text-length)))))
    (define/public (text-line-start line) (text-line->offset (txt) line))

    ;; ---- after every change ----
    (define (on-change old new tr)
      (when (transaction-doc-changed? tr)
        ;; typing joined to the step that was saved changes the text but not the step: the saved
        ;; text is then no step of the history, and no undo returns to it
        (when (and (eqv? saved-node (history-current (state-history new)))
                   (eqv? (history-current (state-history old)) (history-current (state-history new))))
          (set! saved-node #f))
        (set! version (add1 version))
        (note-modified!)
        (run-hook 'text-changed tab))
      (run-hook 'status-changed))
    (doc-watch! sd on-change)
    (define (edit-allowed?)
      (define why (read-only-reason))
      (when why (message "~a" why))
      (not why))

    ;; One edit from outside the view (a command, an extension): the text from s to e replaced by
    ;; str, the caret after it. One undo step.
    (define (replace! s e str #:event [event 'input])
      (define len (text-length))
      (define s* (max 0 (min s len))) (define e* (max s* (min e len)))
      (doc-dispatch! sd (make-transaction (st) #:changes (list (list s* e* str))
                                          #:selection (selection-cursor (+ s* (string-length str)))
                                          #:annotations (list (cons user-event-annotation event)))))
    (define (select! s e)
      (define len (text-length))
      (doc-dispatch! sd (make-transaction (st) #:selection (selection-single (max 0 (min s len)) (max 0 (min e len))))))

    ;; ---- document<%> ----
    (define/public (get-start-position) (sel-range-from (main)))
    (define/public (get-end-position) (sel-range-to (main)))
    (define/public (set-position s [e 'same] . _)
      (select! s (if (number? e) e s))
      (when view (send view show-caret!) (send view refresh)))
    (define/public (insert str [start 'same] [end 'same] . _)
      (define m (main))
      (define s (if (number? start) start (sel-range-from m)))
      (define e (if (number? end) end (if (number? start) start (sel-range-to m))))
      (replace! s e str)
      (void))
    (define/public (delete [start 'start] [end 'back] . _)
      (define m (main))
      (define-values (s e)
        (cond [(number? start) (values start (if (number? end) end (add1 start)))]
              [(not (sel-range-empty? m)) (values (sel-range-from m) (sel-range-to m))]
              [else (values (max 0 (sub1 (sel-range-from m))) (sel-range-from m))]))
      (replace! s e "" #:event 'delete)
      (void))
    (define/public (can-undo?) (history-can-undo? (state-history (st))))
    (define/public (can-redo?) (history-can-redo? (state-history (st))))
    (define/public (undo)
      (define tr (and (edit-allowed?) (undo-transaction (st))))
      (when tr (doc-dispatch! sd tr) (after-command-move!)))
    (define/public (redo)
      (define tr (and (edit-allowed?) (redo-transaction (st))))
      (when tr (doc-dispatch! sd tr) (after-command-move!)))
    (define (after-command-move!) (when view (send view show-caret!) (send view refresh)))

    (define/public (copy [extend? #f] [time 0] . _)
      (define m (main))
      (unless (sel-range-empty? m)
        (define t (document-text (sel-range-from m) (sel-range-to m)))
        ((view-clipboard-writer) t time)
        (run-hook 'text-copied this t)))
    (define/public (cut [extend? #f] [time 0] . _)
      (define m (main))
      (unless (sel-range-empty? m)
        (copy extend? time)
        (replace! (sel-range-from m) (sel-range-to m) "" #:event 'cut)))
    (define/public (paste . _)
      (define t ((view-clipboard-reader)))
      (when (and (string? t) (not (string=? t "")))
        (define m (main))
        (replace! (sel-range-from m) (sel-range-to m) (regexp-replace* #rx"\r\n?" t "\n") #:event 'paste)
        (after-command-move!)))
    (define/public (select-all) (select! 0 (text-length)) (when view (send view refresh)))

    ;; As text%'s: the position of the next match of str from start toward end, or #f.
    (define/public (find-string str [direction 'forward] [start 'start] [end 'eof] [get-start? #t] [case? #t])
      (define text (document-text))
      (define len (string-length text))
      (define m (main))
      (define from (if (eq? start 'start) (if (eq? direction 'forward) (sel-range-to m) (sel-range-from m)) start))
      (define to (if (eq? end 'eof) (if (eq? direction 'forward) len 0) end))
      (define hay (if case? text (string-downcase text)))
      (define needle (if case? str (string-downcase str)))
      (define n (string-length needle))
      (define hit
        (if (eq? direction 'forward)
            (for/first ([i (in-range from (add1 (- to n)))] #:when (string=? (substring hay i (+ i n)) needle)) i)
            (for/first ([i (in-range (- from n) (sub1 to) -1)] #:when (and (>= i 0) (string=? (substring hay i (+ i n)) needle))) i)))
      (and hit (if get-start? hit (+ hit n))))

    (define/public (document-text [start 0] [end 'eof] #:keep-positions? [keep? #f])
      (define len (text-length))
      (define e (if (eq? end 'eof) len (min end len)))
      (text-ref-string (txt) (max 0 (min start e)) e))

    ;; What Save writes: the text, encoded as the file was read (the tab's locals, fileio.rkt).
    (define/public (file-bytes)
      (encode-text (document-text) (send tab local-ref 'encoding 'utf-8) (send tab local-ref 'eol "\n")))
    (define/public (save-to! p)
      (call-with-output-file p (lambda (o) (write-bytes (file-bytes) o)) #:exists 'truncate))

    (define/public (is-modified?)
      (or forced-modified? (not (eqv? (history-current (state-history (st))) saved-node))))
    (define/public (set-modified m) (if m (set! forced-modified? #t) (note-saved!)) (note-modified!))
    ;; After a save: what is on disk is this state.
    (define/public (note-saved!)
      (set! saved-node (history-current (state-history (st))))
      (set! forced-modified? #f))
    (define/public (mark-modified-by-tab!) (unless mirroring? (set! forced-modified? #t)))
    (define (note-modified!)
      (set! mirroring? #t)
      (send tab set-modified (is-modified?))
      (set! mirroring? #f))
    (define/public (edit-version) version)
    (define/public (read-only-reason) (send tab read-only-reason))
    (define/public (typing-refusal) (read-only-reason))
    (define/public (take-focus!) (when view (send view focus)))

    ;; Edits between these are separate undo steps for now (§8: grouping is the plan's).
    (define/public (begin-edit-sequence . _) (void))
    (define/public (end-edit-sequence . _) (void))
    ;; As text%'s, for the Edit commands' #:when (commands.rkt can-edit?).
    (define/public (can-do-edit-operation? op [recursive? #t])
      (cond
        [(memq op '(copy select-all)) #t]
        [(read-only-reason) #f]
        [(eq? op 'undo) (can-undo?)]
        [(eq? op 'redo) (can-redo?)]
        [else #t]))

    ;; ---- document-view<%> ----
    (define (retheme!) (when view (send view appearance-changed!)))
    (define/public (make-view parent)
      (set! view (new text-view% [parent parent] [doc sd] [font (engine-view-font)]
                      [prose? wrap?] [wrap? #f] [on-key route-key]))
      (add-hook! 'theme-changed retheme!)
      view)
    (define/public (release-view!)
      (when view
        (remove-hook! 'theme-changed retheme!)
        (send view detach!)
        (set! view #f)))
    (define/public (print-document!) (message "Printing is not built yet for documents in the new text engine."))

    ;; A key the view does not take (Command, Control or Option with a key that is not a motion):
    ;; Rackmac's command for it in the tab's keymaps, run after this callback returns, as the
    ;; grid and the .docx view do. #t when it was bound.
    (define (route-key e)
      (define k (event->key e))
      (define-values (kind name) (if k (lookup-key (send tab get-keymaps) (list k)) (values #f #f)))
      (cond
        [(eq? kind 'command)
         (queue-callback (lambda () (define c (find-command name)) (when (and c (command-enabled? c)) (run-command/safe name))))
         #t]
        [else #f]))))
