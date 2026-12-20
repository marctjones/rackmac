#lang racket/base
;; Move Section to Note: send the section under the cursor (its heading and everything under it) to the end
;; of another note, picked by name (the developers-and-modes plan, B3; Org calls it refiling). The section
;; leaves this note in one undoable edit; the other note gets it in one undoable edit when it is open in a
;; tab, or on disk when it is not, where the Library notices it as any change.
;;
;; Written as an outside author would: rackmac/api, Markdown's door and Racket's own libraries
;; (tests/move-to-test.rkt checks the imports).
(require racket/class racket/file racket/list racket/path racket/string
         "../api.rkt"                         ; an outside extension writes (require rackmac/api)
         "markdown/api.rkt")                  ; ... and (require rackmac/ext/markdown/api)

(provide section-at append-section-text)

(declare-extension! #:name "Move Section" #:version "0.1" #:requires-api 1
                    #:doc "Move the section under the cursor to the end of another note.")

;; ---- pure ---------------------------------------------------------------------------------------------

;; The section of `text` holding `pos`: (list start end title), from its heading to the next heading at
;; its level or above, or #f when pos is above the first heading.
(define (section-at text pos)
  (define doc (parse-document text #:extensions all-extensions))
  (define outline (document-outline doc))
  (define h (for/last ([x (in-list outline)] #:when (<= (outline-heading-start x) pos)) x))
  (and h
       (let ([end (heading-subtree-end outline h (string-length text))])
         (list (outline-heading-start h) end
               (string-trim (regexp-replace #px"^\\s*#+\\s*" (substring text (outline-heading-start h) (outline-heading-end h)) "")
                            #px"\\s*#*\\s*")))))

;; `target` with `section` added at its end, a blank line between them.
(define (append-section-text target section)
  (define sec (if (string-suffix? section "\n") section (string-append section "\n")))
  (cond [(string=? (string-trim target) "") (string-append target sec)]
        [(string-suffix? target "\n\n") (string-append target sec)]
        [(string-suffix? target "\n") (string-append target "\n" sec)]
        [else (string-append target "\n\n" sec)]))

;; ---- the command --------------------------------------------------------------------------------------

(define (current-note)
  (define b (current-buffer))
  (and b (text-buffer? b) (eq? (send b get-mode) 'markdown-mode) (not (buffer-read-only-reason b)) b))

(define (same-file? a b)
  (equal? (simplify-path (path->complete-path a)) (simplify-path (path->complete-path b))))

(define (open-tab-for path)
  (for/first ([b (in-list (all-buffers))]
              #:when (and (text-buffer? b) (buffer-path b) (same-file? (buffer-path b) path)))
    b))

(define-command (move-section-to-note [target (ask-note "Move this section to")])
  #:title "Move Section to Note\u2026"
  #:aliases ("refile" "move section" "send section to note" "file under note" "move heading to note")
  #:category "Outline"
  #:help "Move the section under the cursor, with everything under its heading, to the end of another note."
  #:doc "Choose a note; the section around the cursor (its heading and everything under it, down to the next heading at its level) is taken out of this note and added at the end of the chosen one. Undo in each note takes its part back."
  #:when current-note
  (define b (current-note))
  (define-values (s e) (buffer-selection b))
  (define text (buffer-string b))
  (define sec (section-at text s))
  (cond
    [(not target) (void)]
    [(not sec) (message "Put the cursor in a section, under a heading, to move it.")]
    [(and (buffer-path b) (same-file? (buffer-path b) target)) (message "That is this note; choose another.")]
    [else
     (define-values (start end title) (apply values sec))
     (define section (substring text start end))
     (define tab (open-tab-for target))
     (cond
       [tab
        (define old (buffer-string tab))
        (define new (append-section-text old section))
        (replace-range! (buffer-length tab) (buffer-length tab) (substring new (string-length old)) tab)]
       [else
        (define old (if (file-exists? target) (file->string target) ""))
        (call-with-atomic-output-file target
          (lambda (out _tmp) (write-string (append-section-text old section) out)))])
     (replace-range! start end "" b)
     (set-buffer-selection! (min start (buffer-length b)) (min start (buffer-length b)) b)
     (message "Moved \u201c~a\u201d to ~a" title (file-name-from-path target))]))
