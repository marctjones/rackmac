#lang racket/base
;; The heading keyword list's setting (#294 task-heading-states): the words that color and cycle at the start of a
;; heading line. The Library owns it: one list for the whole Library (the setting's category), and the index reads
;; which headings are tasks from it. Markdown owns only the reading: rackmac-markdown keeps the list in a box every
;; thread reads, and the Markdown extension reparses its open notes from a listener on that box
;; (`add-heading-keywords-listener!`), so this module calls nothing of Markdown's but the library's setter, and
;; Markdown never requires the Library. With the Library left out the library's defaults hold (TODO, WAITING,
;; DONE), and unloading the Library puts them back.
;;
;; A space-separated string, so the generated Settings dialog edits it as an ordinary text field.
(require racket/string
         "../../settings.rkt" "../../hook.rkt" (only-in "../../owner.rkt" register-undo!)
         (only-in "../../../rackmac-markdown/ast.rkt" set-heading-keywords! default-heading-keywords))
(provide sync-heading-keywords!)

(define-setting heading-state-keywords
  #:contract string? #:default "TODO WAITING DONE"
  #:category "Library"
  #:doc "Words that color and cycle at the start of a heading line (space-separated; first = open, last = done).")

;; Pushes the setting into rackmac-markdown (which calls Markdown's listener after the list has changed).
(define (sync-heading-keywords!) (set-heading-keywords! (string-split (setting-ref 'heading-state-keywords))))

(sync-heading-keywords!)
;; First among 'setting-changed's functions (priority 10; no other sets one), so the library holds the new list
;; before anything else reads it: the index's own 'setting-changed function, added later by its launch function, would
;; otherwise run first (same priority: newest first) and re-read the Library's headings with the old words.
(add-hook! 'setting-changed
           (lambda (name . _) (when (eq? name 'heading-state-keywords) (sync-heading-keywords!)))
           #:priority 10)
(register-undo! 'heading-keywords (lambda () (set-heading-keywords! default-heading-keywords)))
