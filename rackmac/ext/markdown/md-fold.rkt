#lang racket/base
;; Collapse/Expand Section, and Collapse/Expand All Sections (#300 outline-fold, docs/UI-DESIGN.md
;; §2.2, §2.5): the commands, on a note in the engine. A section (a top-level heading's body, up to
;; the next heading of the same or an outer level) is hidden with a `replace` decoration and shown
;; as a dim "…" after the heading; the folds themselves, and the Find hook that opens them, are in
;; text-engine/md-engine-folds.rkt.
;;
;; This module is only the commands now: the fold snip, the front-matter snip and their text% hooks
;; went with the old editor. The commands are not moved to the engine's module (app.rkt requires
;; this one for them); U may do so.
(require "../../command.rkt" "../../editor.rkt" "../../document-kind.rkt"
         (prefix-in engine: "md-engine-folds.rkt"))

(define (engine-note?) (and (document-open?) (engine:engine-markdown-document? (current-document))))

(define-command (collapse-section)
  #:title "Collapse Section" #:menu "View" #:menu-order 26
  #:aliases ("collapse section" "fold section" "fold heading")
  #:help "Hide the body of the section the caret is in, leaving its heading and a … to click."
  #:keys/mac ("Mod-Alt-[")
  #:when engine-note?
  (engine:collapse-section! (current-document)))

(define-command (expand-section)
  #:title "Expand Section" #:menu "View" #:menu-order 27
  #:aliases ("expand section" "unfold section" "unfold heading")
  #:help "Show the hidden body of the folded section on the caret's line."
  #:keys/mac ("Mod-Alt-]")
  #:when engine-note?
  (engine:expand-section! (current-document)))

;; No keys of their own (no owner decision on them).
(define-command (collapse-all-sections)
  #:title "Collapse All Sections" #:menu "View" #:menu-order 28
  #:aliases ("collapse all" "fold all" "collapse all headings")
  #:help "Hide the body of every section, leaving the headings and a … to click on each."
  #:when engine-note?
  (engine:collapse-all-sections! (current-document)))

(define-command (expand-all-sections)
  #:title "Expand All Sections" #:menu "View" #:menu-order 29
  #:aliases ("expand all" "unfold all" "expand all headings")
  #:help "Show the hidden body of every folded section."
  #:when engine-note?
  (engine:expand-all-sections! (current-document)))
