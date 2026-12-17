#lang racket/base
;; Plain text in the new text engine, behind a preference (docs/TEXT-ENGINE-DESIGN.md §8, Phase 3;
;; PLATFORM-DESIGN §10.3): with `text-engine-plain-text` on, a file that would open as plain text
;; (no Language claims it, and it is not binary) opens in this Language instead, whose codec reads
;; the bytes into a rackmac-text state (text-engine/document.rkt) shown in the engine's own view.
;; The tab's text% stays empty and locked: there is no second copy of the text.
;;
;; The preference is a setting with no control of its own (the Settings window lists every
;; setting, so it shows there as a checkbox; it can also be set in the settings file). It decides
;; how a file opens; a tab already open keeps its engine until it is closed and opened again.
;;
;; Leaving the Language (Save As under a name another Language claims, or choosing another
;; Language for the tab) puts the text into the tab's text% first and lets the document go, so
;; nothing is lost and the new Language sees the text as usual.
(require racket/class
         "mode.rkt" "settings.rkt" "hook.rkt" "fileio.rkt" "editor.rkt" "document-view.rkt"
         (only-in "buffer.rkt" set-plain-text-claimer!)
         (only-in "recovery.rkt" register-backup-restorer!)
         (only-in "modes.rkt")                            ; text-mode, the parent, is defined there
         "text-engine/document.rkt")
(provide plain-text-engine-mode-name engine-load! engine-save engine-restore! engine-new-tab!
         register-engine-mode! engine-mode-name? engine-default)

(define plain-text-engine-mode-name 'plain-text-engine-mode)

;; The Languages whose tabs hold an engine document (this one; Markdown in the engine,
;; lang-markdown-engine.rkt): leaving one for a Language not in this list puts the text back into
;; the tab's text% (the 'mode-changed hook below).
(define engine-modes (list plain-text-engine-mode-name))
(define (register-engine-mode! name) (unless (memq name engine-modes) (set! engine-modes (cons name engine-modes))))
(define (engine-mode-name? name) (and (memq name engine-modes) #t))

;; On by default since 2026-12-16 (owner: switch each kind of file to the engine as soon as it is
;; usable and fix what turns up; no long trial, no keeping text% for compatibility; PLAN-2026-12-13
;; "Priority path"). RACKMAC_TEXT_ENGINE=0 turns the default off, for a sweep of what is left on
;; text% (tools/sweep.rkt --text%); a settings file or a test that sets it wins.
(define (engine-default)
  (define v (getenv "RACKMAC_TEXT_ENGINE"))
  (not (and v (member v '("" "0")) #t)))

(define-setting text-engine-plain-text
  #:contract boolean? #:default (engine-default) #:category "Experimental"
  #:label "Open plain text in the new text engine"
  #:doc "Opens plain-text files in Rackmac's own text engine instead of the system's text view (on by default). Find's highlights and spell check do not work there yet. Applies to files opened after it is changed.")

;; Which Language opens plain text: this one while the preference is on.
(set-plain-text-claimer!
 (lambda (path) (and (setting-ref 'text-engine-plain-text) plain-text-engine-mode-name)))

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

;; With the setting off, recovery.rkt restores such a backup as an ordinary plain-text tab.
(register-backup-restorer! plain-text-engine-mode-name engine-restore!
                           #:enabled? (lambda () (setting-ref 'text-engine-plain-text)))

(define (attach-state! b state enc eol note [kind 'plain-text])
  (send b local-set! 'encoding enc)
  (send b local-set! 'eol eol)
  (send b local-set! 'file-note note)
  (detach-document! b)
  (send b call-with-write-access (lambda () (send b erase)))
  (send b lock #t)
  (define d (new engine-document% [tab b] [state state] [kind kind]
                 [wrap? (and (mode-local (send b get-mode) 'wrap-lines #t) #t)]))
  (attach-document! b d))

(define (engine-save b)
  (define d (engine-document-of b))
  (if d
      (send d file-bytes)
      (encode-text (send b document-text) (send b local-ref 'encoding 'utf-8) (send b local-ref 'eol "\n"))))

;; A tab the app makes (editor.rkt's new-buffer!: Compare, notes, Messages, a backup with no file):
;; born holding text, unmodified, the caret at the start, saved as UTF-8 with \n line endings. For
;; every such tab, whatever the setting above says (G2: generated tabs have no text% fallback).
(define (engine-new-tab! b text #:kind [kind 'plain-text])
  (attach-state! b (make-engine-state text #:kind kind) 'utf-8 "\n" #f kind))
(register-tab-engine! 'text-mode plain-text-engine-mode-name engine-new-tab!)
(register-tab-engine! plain-text-engine-mode-name plain-text-engine-mode-name engine-new-tab!)

;; ---- the tab ------------------------------------------------------------------------------------

;; After a save the file on disk is what the document holds.
(add-hook! 'after-save
           (lambda (b)
             (define d (engine-document-of b))
             (when d (send d note-saved!))))
;; A tab marked modified from outside (a backup restored, recovery.rkt) makes its document say so.
(add-hook! 'buffer-modified-changed
           (lambda (b)
             (define d (engine-document-of b))
             (when (and d (send b is-modified?)) (send d mark-modified-by-tab!))))
;; The tab left this Language with its document still attached: the text goes into the tab's
;; text%, the modified state with it, and the document goes. Nothing is in the text% to lose.
(add-hook! 'mode-changed
           (lambda (b)
             (define d (engine-document-of b))
             (cond
               ;; Plain Text chosen for a plain-text tab in the engine: it stays there, Plain Text in
               ;; the engine (G2; plain text has no text% to go back to)
               [(and d (eq? (send b get-mode) 'text-mode) (eq? (get-field kind d) 'plain-text))
                (send b set-mode! plain-text-engine-mode-name)]
               [(and d (not (engine-mode-name? (send b get-mode))))
               (define text (send d document-text))
               (define sel (send d text-selection))
               (define modified? (send d is-modified?))
               (detach-document! b)
               (send b call-with-write-access
                     (lambda ()
                       (send b begin-edit-sequence #f)
                       (send b erase)
                       (send b insert text 0)
                       (send b end-edit-sequence)))
               (unless (send b read-only-reason) (send b lock #f))
               (send b clear-undos)
               (send b rehighlight!)                 ; the new Language colored the empty text% first
               (send b set-position (car sel) (cdr sel))
               (send b set-modified modified?)
               (run-hook 'buffers-changed)])))      ; frame.rkt shows the canvas in the view's place

;; ---- the Language -------------------------------------------------------------------------------

(define-mode plain-text-engine-mode
  #:label "Plain Text"
  #:parent 'text-mode
  #:codec (codec engine-load! engine-save)
  #:doc "Plain text in Rackmac's own text engine (experimental). Chosen for plain-text files when the setting text-engine-plain-text is on.")
