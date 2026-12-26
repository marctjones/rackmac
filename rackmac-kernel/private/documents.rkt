#lang racket/base
;; What the documents service speaks in (docs/REDESIGN.md §3.12): parts have it as `(require rackmac/documents)`. It is in a
;; library that is no part, so that a part which takes the place of another recognises what it finds in the cell, and so that
;; the kernel can read what is open without a call.
(provide (struct-out record) (struct-out snapshot) (struct-out edit) (struct-out commit))

;; What is kept for an open document. The cell is a hash from each document's number to its record, and 'next is the number the
;; next one gets. kind: symbol. version: how many commits it has had. log: its newest commits, newest first; logged: how many.
(struct record (kind value version log logged) #:authentic #:sealed)

;; A document as it was at one moment.
(struct snapshot (document kind version value) #:authentic #:sealed)

;; A change asked for, made for the document at version `base`. note: plain data about it, as an immutable hasheq:
;;   'label string, for the Undo menu
;;   'purpose 'edit (when it is left out), 'undo or 'redo, or 'background for one that is no step of undo
;;   'typing? whether it may join the typing before it, and the typing after it may join it
;;   'new-step? whether typing begins a step all the same, as the first after a save does
;; Transparent, so that the kernel looks through the change when it crosses.
(struct edit (document base change note) #:transparent)

;; A change that was made. version: the document's after it. inverse: takes it back. before, after: the values; the last
;; commit of a document is its closing, with no change and no value after it. by: the part that asked, or 'kernel or #f.
;; run: the number of the command's run, or #f. time: milliseconds.
(struct commit (document version change inverse before after note by run time) #:authentic #:sealed)
