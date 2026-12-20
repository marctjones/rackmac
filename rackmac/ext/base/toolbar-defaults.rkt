#lang racket/base
;; The default toolbar, registered through the same public API extensions use.
(require "../../api.rkt" (only-in "../../toolbar.rkt" register-toolbar-group-scope!)
         (only-in "../../document-kind.rkt" text-first-file?))

;; #276: the toolbar's "New" button makes a note (New Code File is Tools > New Code File…,
;; for the rare quick script -- see rackmac/library/new-note.rkt and rackmac/commands.rkt).
;; With nothing open (the start screen) the bar shows only New Note and Open: `#:document? #f`
;; marks the tools that apply without a document (the owner's rule, 2026-10-20; the palette is
;; still ⇧⌘P and View > Command Palette…). A read-only tab drops the buttons that change the
;; document (`#:edits?`); Run shows only where code runs (not a settings file).
;;
;; Three groups at most (the HIG's toolbar guidance: "aim for a maximum of three", grouped "by
;; function and frequency of use"): file, edit, and the Language's own group (md-toolbar.rkt's
;; `format` for notes, `language` with Run for Racket), plus the end-aligned palette. The button
;; set itself is the one docs/PRODUCT.md names ("New, Open, Save, Undo, Cut, Copy, Paste, Find").
(add-toolbar-item! 'new-note #:group 'file #:document? #f)
(add-toolbar-item! 'open-file #:group 'file #:document? #f)
(add-toolbar-item! 'save #:group 'file)
(for ([c '(undo redo cut copy paste find)])
  (add-toolbar-item! c #:group 'edit #:edits? (and (memq c '(undo redo cut paste)) #t)))
(add-toolbar-item! 'run-selection #:group 'language #:mode 'racket-mode)   ; Run, for Racket documents
;; Run is for Racket (its #:mode); a settings, shortcuts or toolbar file is Racket that Rackmac reads, never runs
(register-toolbar-group-scope! 'language (lambda () (not (text-first-file?))))
(add-toolbar-item! 'command-palette #:group 'search #:end? #t)
