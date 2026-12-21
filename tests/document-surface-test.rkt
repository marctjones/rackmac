#lang racket/base
;; rd-surface (docs/RICH-DOCUMENTS-DESIGN.md §4.2, §8): commands act on `current-document`, which
;; need not be text. A stub document that is not one stands in for a .docx or a table: the
;; Edit commands reach it through document<%> and document-view<%>, the text-only commands do not
;; apply and the palette leaves them out, the window shows its view in the text view's place and
;; releases it when the tab closes. Also Track 3's requests in commands.rkt: Copy, Select All, Find
;; and Save go to a focused list first; Go to Tab and the palette say where a command was defined.
(require "rally-window.rkt")   ; first: Rally's headless host, the app's window on it and its loop
(require "isolated-home.rkt")
(require (only-in "../rackmac/ext/code-languages/lang-code-engine.rkt"))   ; the code Language, so a Racket tab is one
(require (only-in "../rackmac/mode.rkt" find-mode))
(require rackunit racket/class  racket/list racket/string
         "../rackmac/ext/base/commands.rkt" "../rackmac/ext/find/find-bar.rkt" "../rackmac/editor.rkt" "../rackmac/list-search.rkt" "../rackmac/command.rkt"
         "../rackmac/document.rkt" "../rackmac/document-view.rkt" "../rackmac/projection.rkt"
         "../rackmac/ui/projection-copy.rkt" "../rackmac/definition-site.rkt" "../rackmac/hook.rkt"
         "../rackmac/ui/palette.rkt"
         (only-in "../rackmac/text-engine/document.rkt" engine-document-of)
         (only-in "../rally/elements/text-field.rkt" text-field))

;; Its view: one focusable Rally element, as a table's grid is.
(define stub-view%
  (class object%
    (super-new)
    (define el (text-field))
    (define/public (get-element) el)
    (define/public (get-focus-element) el)))

;; A document a model owns, with a selection that is not an offset range (a list of cell names).
(define stub-document%
  (class* object% (document-view<%>)
    (super-new)
    (init-field [read-only #f])
    (field [calls '()] [selection '()] [view #f] [released 0])
    (define (note! . c) (set! calls (cons c calls)))
    (define/public (get-start-position) 0)
    (define/public (get-end-position) 0)
    (define/public (set-position . _) (note! 'set-position))
    (define/public (insert . _) (note! 'insert))
    (define/public (delete . _) (note! 'delete))
    (define/public (undo) (note! 'undo))
    (define/public (redo) (note! 'redo))
    (define/public (cut . _) (note! 'cut))
    (define/public (paste . _) (note! 'paste))
    (define/public (find-string . _) #f)
    (define/public (copy . _) (note! 'copy selection))
    (define/public (document-text . _) "A1\tB1\nA2\tB2")
    (define/public (file-bytes) #"")
    (define/public (save-to! p) (note! 'save-to p))
    (define/public (is-modified?) #f)
    (define/public (set-modified m) (void))
    (define/public (take-focus!) (note! 'focus))
    (define/public (edit-version) 0)
    (define/public (read-only-reason) read-only)
    (define/public (make-view parent) (set! view (new stub-view%)) view)
    (define/public (release-view!) (set! released (add1 released)))
    (define/public (select-all) (set! selection '(A1 B1 A2 B2)) (note! 'select-all))
    (define/public (print-document!) (note! 'print))
    (define/public (begin-edit-sequence . _) (void))
    (define/public (end-edit-sequence . _) (void))
    (define/public (can-do-edit-operation? . _) #t)   ; as when it had none: every Edit command applies
    (define/public (document-outline) '())))

(define f (open-test-window!))                ; hidden: show is never called

(define (open-stub! #:read-only [ro #f])
  (define b (new-buffer! "table.csv"))
  (define d (new stub-document% [read-only ro]))
  (attach-document! b d)
  (set-current-buffer! b)
  (values b d))

(define (enabled? name) (command-enabled? (find-command name)))

(test-case "current-document is the tab's attached document, else the tab"
  (define plain (new-buffer! "note"))      ; an engine tab: its document is the engine's
  (set-current-buffer! plain)
  (check-eq? (current-document) (engine-document-of plain))
  (define-values (b d) (open-stub!))
  (check-eq? (current-buffer) b)
  (check-eq? (current-document) d)
  (kill-buffer! b) (kill-buffer! plain))

(test-case "every command's #:when answers for a document that is not text"
  (define-values (b d) (open-stub!))
  (for ([c (all-commands)])
    (check-not-exn (lambda () (command-enabled? c)) (format "~a" (command-name c))))
  (kill-buffer! b))

(test-case "the Edit commands reach the document; the text ones do not apply"
  (define-values (b d) (open-stub!))
  (for ([n '(copy select-all undo redo cut paste print-document close-tab find)])
    (check-true (enabled? n) (format "~a applies" n)))
  (for ([n '(select-line word-left line-end doc-start page-down delete-word-back indent-or-insert
             newline-and-indent set-line-endings show-encoding toggle-word-wrap zoom-in
             goto-line toggle-comment duplicate-line run-selection set-language)])
    (check-false (enabled? n) (format "~a does not apply" n)))
  (run-command 'select-all)
  (check-equal? (get-field selection d) '(A1 B1 A2 B2) "Select All in the document's own terms")
  (run-command 'copy)
  (check-equal? (car (get-field calls d)) '(copy (A1 B1 A2 B2)))
  (run-command 'undo)
  (check-equal? (car (get-field calls d)) '(undo))
  (run-command 'print-document)
  (check-equal? (car (get-field calls d)) '(print))
  (kill-buffer! b))

(test-case "a read-only model document: Undo, Redo, Cut and Paste are off, Copy is on"
  (define-values (b d) (open-stub! #:read-only "Read-only for now."))
  (for ([n '(undo redo cut paste)]) (check-false (enabled? n) (format "~a" n)))
  (check-true (enabled? 'copy))
  (kill-buffer! b))

(test-case "the palette lists only what applies to a document that is not text"
  (check-not-false (find-mode 'racket-mode) "racket-mode is registered: its Language is required above")
  (define-values (b d) (open-stub!))
  (define names (map caddr (palette-items)))
  (check-not-false (memq 'copy names))
  (check-not-false (memq 'close-tab names))
  (check-false (memq 'select-line names))
  (check-false (memq 'toggle-comment names))
  (check-not-false (memq 'select-line (map caddr (palette-items #:all? #t))) "Explain a Command still lists everything")
  (for ([n names]) (check-true (enabled? n) (format "~a is enabled" n)))
  (kill-buffer! b)
  (define plain (new-buffer! "note" #:mode 'racket-mode))
  (set-current-buffer! plain)
  (check-not-false (memq 'toggle-comment (map caddr (palette-items))) "a code tab still lists every command")
  (kill-buffer! plain))

(test-case "the window shows a document's own view in the text view's place, and releases it on close"
  (define-values (b d) (open-stub!))
  (define view (get-field view d))
  (check-true (is-a? view stub-view%))
  (check-eq? (shown-element) (send view get-focus-element) "the view is shown and takes the keyboard")
  (define plain (new-buffer! "note"))      ; an engine tab shows its own view
  (set-current-buffer! plain)
  (pump!)
  (check-eq? (shown-element) (send (send (engine-document-of plain) current-view) get-element))
  (set-current-buffer! b)
  (pump!)
  (check-eq? (get-field view d) view "the view is kept while its tab is open")
  (check-eq? (shown-element) (send view get-focus-element))
  (check-equal? (get-field released d) 0)
  (kill-buffer! b)
  (check-equal? (get-field released d) 1 "closing the tab releases the view")
  (check-not-eq? (shown-element) (send view get-focus-element))
  (kill-buffer! plain))

(test-case "a reloaded tab shows its new document's view"
  (define-values (b d) (open-stub!))
  (define d2 (new stub-document%))
  (attach-document! b d2)
  (run-hook 'buffers-changed)
  (pump!)
  (check-equal? (get-field released d) 1)
  (check-eq? (shown-element) (send (get-field view d2) get-focus-element))
  (kill-buffer! b))

;; ---- Track 3's requests ------------------------------------------------------------------------

;; A focused list, as the Library's or a panel's.
(define rows-list%
  (class* object% (list-projection<%>)
    (super-new)
    (field [sel #f] [all? #f])
    (define rows '("Acme.md" "Smith memo.md" "Notes.md"))
    (define/public (projection-text) (string-join rows "\n"))
    (define/public (projection-title) "Folders")
    (define/public (projection-selected-text) (cond [all? (projection-text)] [sel sel] [else #f]))
    (define/public (projection-select-all!) (set! all? #t))
    (define/public (projection-find! q dir)
      (define hit (for/first ([r rows] #:when (string-contains? (string-downcase r) (string-downcase q))) r))
      (set! all? #f)
      (and hit (begin (set! sel hit) #t)))))

(test-case "Copy, Select All, Find and Save go to the list with the keyboard first"
  (define-values (b d) (open-stub!))
  (define lst (new rows-list%))
  (define copied '())
  (parameterize ([projection-in-focus (lambda () lst)]
                 [projection-clipboard-writer (lambda (s time) (set! copied (cons s copied)))])
    (run-command 'select-all)
    (check-true (get-field all? lst))
    (check-equal? (get-field selection d) '() "the document's selection is left alone")
    (run-command 'copy)
    (check-equal? (car copied) "Acme.md\nSmith memo.md\nNotes.md")
    (call-with-answers '("smith") (lambda () (run-command 'find)))   ; Find in List declares its text (A7)
    (check-equal? (get-field sel lst) "Smith memo.md")
    (check-false (enabled? 'save) "a list is not a file")
    (run-command 'save)
    (check-false (member '(save-to) (get-field calls d))))
  (check-true (enabled? 'copy) "without a focused list, Copy is the document's again")
  (kill-buffer! b))

(test-case "Go to Tab and every built-in command record where they were defined"
  (for ([n (in-range 1 10)])
    (define loc (definition-site 'command (string->symbol (format "go-to-tab-~a" n))))
    (check-true (srcloc? loc))
    (check-regexp-match #rx"commands[.]rkt$" (format "~a" (srcloc-source loc))))
  (for ([n builtin-command-names]) (check-true (srcloc? (definition-site 'command n)) (format "~a" n))))

(test-case "Explain a Command says where the command was defined"
  (check-regexp-match #rx"Defined in rackmac/ext/base/edit-commands[.]rkt, line [0-9]+" (command-description 'copy))
  (check-regexp-match #rx"Defined in rackmac/ext/base/commands[.]rkt, line [0-9]+" (command-description 'go-to-tab-3))
  (check-regexp-match #rx"^rackmac/ext/base/edit-commands[.]rkt, line [0-9]+$" ((command-site-label) 'copy) "the palette's footer"))
