#lang racket/base
;; Plain text in the text engine (docs/TEXT-ENGINE-DESIGN.md §8, Phase 3; PLATFORM-DESIGN §10.3): a
;; file that would open as plain text (no Language claims it, and it is not binary) opens in this
;; Language, text-mode, whose codec reads the bytes into a rackmac-text state (text-engine/document.rkt)
;; shown in the engine's own view. Every tab starts with an empty one (editor.rkt's make-tab!).
;; text-mode is the root of the prose Languages: Markdown, Word, tables and Docling are its children
;; (each of those has a codec of its own), and an extension's child of it holds plain text's document.
;;
;; This module is also where a tab changes between the engine's Languages (wave 3, K): changing
;; Language (Save As under a name another Language claims, or choosing one) re-points the tab's one
;; document to the new Language's kind (engine-document%'s set-kind!), keeping its undo history; a tab
;; leaving a model's document (a table, Word, Docling) gives the text, the selection and the modified
;; state to a new document of the new Language's kind (move-into-engine!).
(require racket/class
         "mode.rkt" "hook.rkt" "fileio.rkt" "editor.rkt" "document-view.rkt"
         (only-in "ui/layout.rkt" prose-measure)
         (only-in "buffer.rkt" set-plain-text-claimer! old-name?)
         (only-in "backup-restorers.rkt" register-backup-restorer!)
         (only-in "owner.rkt" register-undo!)
         "text-engine/document.rkt")
;; The engine holds no editor (tools/layers.rkt): what it asks of the app it asks through callbacks. The Activity
;; log's `message` (document.rkt) is set here, because this is the first module that has both editor.rkt and the
;; engine: editor.rkt loads this module lazily, by a runtime module path (so it cannot require the engine), before
;; it makes the first tab. Tests that load the engine alone keep the default (the log).
(set-engine-message! message)

(provide text-mode-name engine-load! engine-save engine-restore! engine-new-tab!
         register-engine-language! unregister-engine-language! engine-mode-name? move-into-engine!)

(define text-mode-name 'text-mode)

;; The Languages whose tabs hold an engine document, each with the kind of document it wants
;; (engine-document%'s kind: 'plain-text, 'markdown, 'code, 'docling). A tab set to one of them whose
;; document is of another kind gets one of its kind (the 'mode-changed hook below).
;; entered: run with the tab after its document was re-pointed to this Language's kind (the hook
;; below), as the Language's own new-tab! finishes a document it makes (Markdown's Formatted or Source).
(define engine-modes (make-hasheq (list (cons text-mode-name 'plain-text))))
(define entered-procs (make-hasheq))
;; Registered while an extension loads, it is undone when the extension unloads (register-undo! is a no-op outside a
;; load, so the app's own Languages stay).
(define (register-engine-language! name #:kind [kind 'plain-text] #:entered [entered #f])
  (hash-set! engine-modes name kind)
  (if entered (hash-set! entered-procs name entered) (hash-remove! entered-procs name))
  (register-undo! 'engine-language (lambda () (unregister-engine-language! name))))
;; An extension's Language going away. text-mode is the root and stays.
(define (unregister-engine-language! name)
  (unless (eq? name text-mode-name)
    (hash-remove! engine-modes name)
    (hash-remove! entered-procs name)))
(define (engine-mode-name? name) (hash-has-key? engine-modes name))

;; Which Language opens plain text: this one.
(set-plain-text-claimer! (lambda (path) text-mode-name))

;; ---- the codec ----------------------------------------------------------------------------------

;; The file's bytes into a state; the tab keeps the encoding and line endings (as for any text
;; file), and holds no text. Safe to run again (a reload, a backup restored): a new document
;; replaces the one before, whose view frame.rkt releases.
;; kind: the engine document's kind ('plain-text, or 'markdown: Phase 4, F0).
(define (engine-load! b bs #:kind [kind 'plain-text])
  (define-values (text enc eol note) (decode-file bs))
  (attach-state! b (make-engine-state text #:kind kind) enc eol note kind)
  (when (eq? enc 'binary) (send b set-read-only! note)))

;; A backup put back (recovery.rkt, TEXT-ENGINE-DESIGN §8 Phase 3 item 4): the backup keeps the text
;; and the file's encoding and line endings apart, so nothing is decoded here. A tab that already
;; holds the file's text in a document gets it as one undoable edit (the file's text one Undo
;; away); a tab with none (a backup restored as a document with no file) gets a new state, built
;; with the caret where the backup had it.
(define (engine-restore! b text enc eol caret #:kind [kind 'plain-text])
  (define d (engine-document-of b))
  (cond
    [d (send b local-set! 'encoding enc)
       (send b local-set! 'eol eol)
       (send d restore-text! text caret)]
    [else
     (define c (max 0 (min caret (string-length text))))
     (attach-state! b (make-engine-state text #:caret c #:kind kind) enc eol #f kind)]))

(register-backup-restorer! text-mode-name engine-restore!)

(define (attach-state! b state enc eol note [kind 'plain-text])
  (send b local-set! 'encoding enc)
  (send b local-set! 'eol eol)
  (send b local-set! 'file-note note)
  (define d (new engine-document% [tab b] [state state] [kind kind]
                 [wrap? (and (mode-local (send b get-mode) 'wrap-lines #t) #t)]))
  (attach-document! b d))

(define (engine-save b)
  (define d (engine-document-of b))
  (unless d (error 'engine-save "~a holds no engine document" (send b get-name)))
  (send d file-bytes))

;; A tab the app makes (editor.rkt's new-buffer!: Compare, notes, Messages, a backup with no file):
;; born holding text, unmodified, the caret at the start, saved as UTF-8 with \n line endings. For
;; every such tab (G2).
(define (engine-new-tab! b text #:kind [kind 'plain-text])
  (attach-state! b (make-engine-state text #:kind kind) 'utf-8 "\n" #f kind))
(register-tab-engine! text-mode-name text-mode-name engine-new-tab!)

;; ---- the tab ------------------------------------------------------------------------------------

;; After a save the file on disk is what the document holds.
(add-hook! 'after-save
           (lambda (b)
             (define d (engine-document-of b))
             (when d (send d note-saved!))))
;; The text, the selection and the modified state, into a new document of the tab's Language (its
;; engine's, as new-buffer! makes it; a Language with none takes plain text's), the file's encoding and
;; line endings kept. What a tab leaving a Language does with what it held (wave 3, K: no text% to put
;; it in): the table's grid, a Word or Docling document, another engine Language's document.
(define (move-into-engine! b text #:selection [sel #f] #:modified? [modified? #f])
  (define enc (send b local-ref 'encoding 'utf-8))
  (define eol (send b local-ref 'eol "\n"))
  ((cdr (tab-engine-for (send b get-mode))) b text)
  (send b local-set! 'encoding enc)
  (send b local-set! 'eol eol)
  (define d (engine-document-of b))
  (when sel
    (define n (string-length text))
    (send d set-position (min (car sel) n) (min (cdr sel) n)))
  (when modified? (send d set-modified #t))
  (run-hook 'buffers-changed))                      ; frame.rkt shows the new document's view

;; The tab was given an engine Language whose kind of document it does not hold (Plain Text chosen for
;; a note, Markdown for a code file, Save As to a .md name). Between Plain Text, Markdown and code the
;; document stays and its kind is re-pointed (engine-document%'s set-kind!): the undo history, the
;; selection, the views (their scroll, a split), Find's matches, the misspellings, the comments' and
;; extensions' anchors all stay with it, and the styling, face and wrapping follow the new Language.
;; To or from Docling, whose pages are a model of their own (docling-view.rkt), the text moves into a
;; new document of that kind, as before. Not while a file is being read: the codec's load half is
;; about to replace the document.
;; At a higher priority than the other 'mode-changed listeners (hook.rkt runs the highest first), so
;; those see the document already of the new kind: the code engine colors it, the structure provider
;; follows (text-engine/structure-install.rkt), spell check schedules for it.
(define re-pointable-kinds '(plain-text markdown code))
(add-hook! 'mode-changed
           #:priority 10
           (lambda (b)
             (define mode (send b get-mode))
             ;; the kind of the engine Language the tab's Language opens as (its own, or its parent's);
             ;; an old name is skipped: editor.rkt's listener (which runs after this one) moves the tab
             ;; off it, and this runs again in that round
             (define e (and (not (old-name? mode)) (tab-engine-for mode)))
             (define want (and e (or (hash-ref engine-modes mode #f) (hash-ref engine-modes (car e) #f))))
             (define d (engine-document-of b))
             (when (and want d (not (send b loading-file?))
                        (not (eq? (get-field kind d) want)))
               (cond
                 [(and (memq want re-pointable-kinds) (memq (get-field kind d) re-pointable-kinds))
                  (send d set-kind! want #:wrap? (mode-local mode 'wrap-lines #t))
                  (define entered (or (hash-ref entered-procs mode #f) (hash-ref entered-procs (car e) #f)))
                  (when entered (entered b))
                  (run-hook 'status-changed)]
                 [else
                  (move-into-engine! b (send d document-text)
                                     #:selection (send d text-selection)
                                     #:modified? (send d is-modified?))]))))

;; ---- the Language -------------------------------------------------------------------------------

(define-mode text-mode
  #:label "Plain Text"
  #:locals `((wrap-lines . #t) (indent-string . "  ") (measure . ,prose-measure)
             (document-style . "Prose") (line-spacing . 4))
  #:codec (text-codec engine-load! engine-save)
  #:doc "Plain text. Wraps long lines.")
