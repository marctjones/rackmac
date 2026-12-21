#lang racket/base
;; Apply Workflow to Notes (#762, decision 13 of the Org design review). Which words are heading
;; states used to be one Library setting, `heading-state-keywords` (default "TODO WAITING DONE"); now
;; each note says it in its own front matter, `workflow: open | in progress | done | cancelled`, and a
;; note without one has the built-in TODO | DOING | DONE | CANCELLED (rackmac-markdown/workflow.rkt).
;; A note that used a word the built-in workflow lacks (WAITING, or a word of a customized setting)
;; would lose that state, so this command writes the workflow the old setting meant into each such
;; note, as one front-matter line, after saying how many notes it will change, and then lists every
;; change in a new tab. Nothing else in a note moves.
;;
;; The old setting's words, as the person last saved them, are read from the settings file
;; (`stored-setting-value`); the setting itself no longer exists.
(require racket/list racket/string racket/file
         "../../api.rkt"
         (only-in "../../settings.rkt" stored-setting-value)
         (only-in "../../../rackmac-markdown/main.rkt" parse-document all-extensions document-children
                  heading? heading-keyword front-matter? front-matter-fields apply-edits
                  edit-start edit-end edit-text [heading-keywords heading-keywords*])
         (only-in "../../../rackmac-markdown/edits.rkt" front-matter-field-edit)
         (only-in "../../../rackmac-markdown/workflow.rkt" builtin-workflow workflow-keywords
                  workflow-in-progress workflow-cancelled)
         (only-in "index.rkt" library-index-notes index-note-path index-note-title))
(provide legacy-heading-words workflow-for-words workflow-line-edit plan-workflow-changes)

(define legacy-default '("TODO" "WAITING" "DONE"))

;; The old setting's words: the saved value, else its default.
(define (legacy-heading-words)
  (define v (stored-setting-value 'heading-state-keywords #f))
  (if (and (string? v) (pair? (string-split v))) (string-split v) legacy-default))

;; The workflow the old list meant: its last word done, the others open (the setting's own rule: first
;; = open, last = done, any between colored as waiting, which was still open), except a built-in
;; in-progress or cancelled word, which keeps its own group; the built-in in-progress and cancelled
;; words are always there. #f when the list holds no word the built-in workflow lacks (nothing to keep),
;; has fewer than two words, repeats one, or ends with an in-progress or cancelled word.
(define (workflow-for-words words)
  (define builtin (workflow-keywords builtin-workflow))
  (define doing (workflow-in-progress builtin-workflow))
  (define cancelled (workflow-cancelled builtin-workflow))
  (and (>= (length words) 2)
       (not (check-duplicates words))
       (ormap (lambda (w) (not (member w builtin))) words)
       (not (member (last words) (append doing cancelled)))
       (let ([open (filter (lambda (w) (not (member w (append doing cancelled)))) (drop-right words 1))])
         (string-join (list (string-join open " ") (string-join doing " ") (last words) (string-join cancelled " "))
                      " | "))))

;; The edit that writes `workflow: W` into `text`, or #f: when the note already has a workflow, or no
;; heading of it starts with one of `words` that the built-in workflow lacks.
(define (workflow-line-edit text words)
  (define wf (workflow-for-words words))
  (define builtin (workflow-keywords builtin-workflow))
  (define doc (parameterize ([heading-keywords* words]) (parse-document text #:extensions all-extensions)))
  (define kids (document-children doc))
  (define has-workflow?
    (and (pair? kids) (front-matter? (car kids)) (assoc "workflow" (front-matter-fields (car kids))) #t))
  (define uses?
    (for/or ([b (in-list kids)])
      (and (heading? b) (heading-keyword b) (not (member (heading-keyword b) builtin)))))
  (and wf (not has-workflow?) uses? (front-matter-field-edit text "workflow" wf)))

;; The Library's Markdown notes that need the line: (list path title edit), by title.
(define (plan-workflow-changes [words (legacy-heading-words)])
  (for*/list ([n (in-list (library-index-notes))]
              #:when (regexp-match? #rx"[.](md|markdown)$" (index-note-path n))
              [text (in-value (with-handlers ([exn:fail:filesystem? (lambda (e) #f)])
                                (file->string (index-note-path n))))]
              #:when text
              [e (in-value (workflow-line-edit text words))]
              #:when e)
    (list (index-note-path n) (index-note-title n) e)))

(define (open-tab-for path)
  (define want (simplify-path (path->complete-path path)))
  (for/first ([b (in-list (all-buffers))]
              #:when (and (text-buffer? b) (buffer-path b)
                          (equal? (simplify-path (path->complete-path (buffer-path b))) want)))
    b))

;; Writes one planned change: into its open tab (one undoable step; the person saves it), else the file.
(define (write-change! path e)
  (define tab (open-tab-for path))
  (cond
    [tab (define text (buffer-string tab))
         (define again (workflow-line-edit text (legacy-heading-words)))
         (when again (replace-range! (edit-start again) (edit-end again) (edit-text again) tab))]
    [else
     (define text (file->string path))
     (call-with-atomic-output-file path (lambda (out _tmp) (write-string (apply-edits text (list e)) out)))]))

(define (confirm-spec)
  (ask-choice "Apply Workflow to Notes"
              (lambda ()
                (define n (length (plan-workflow-changes)))
                (if (zero? n)
                    (list (list "No note needs a workflow line" "" 'none))
                    (list (list (format "Write a workflow line into ~a note~a" n (if (= n 1) "" "s"))
                                (format "workflow: ~a" (workflow-for-words (legacy-heading-words))) 'apply)
                          (list "Cancel" "" 'cancel))))
              #:describe "whether to change the notes"))

(define-command (apply-workflow-to-notes [answer (confirm-spec)])
  #:title "Apply Workflow to Notes\u2026"
  #:aliases ("workflow" "heading keywords" "WAITING" "migrate keywords")
  #:category "Tasks"
  #:help "Write a workflow line into each note whose headings use a state word the built-in workflow lacks."
  #:doc "Which words are task states is now each note's own `workflow:` front-matter line. This command finds the Library notes whose headings use a word of the old Library setting that the built-in TODO | DOING | DONE | CANCELLED lacks (WAITING, by default), adds the workflow that setting meant to each, and lists every change in a new tab."
  (cond
    [(eq? answer 'apply)
     (define words (legacy-heading-words))
     (define plan (plan-workflow-changes words))
     (for ([c (in-list plan)]) (write-change! (first c) (third c)))
     (new-buffer! "Workflow changes"
                  #:mode 'markdown
                  #:text (string-append
                          "# Workflow changes\n\n"
                          (format "Added `workflow: ~a` to ~a note~a:\n\n" (workflow-for-words words)
                                  (length plan) (if (= (length plan) 1) "" "s"))
                          (string-append* (for/list ([c (in-list plan)]) (format "- [[~a]]\n" (second c))))))
     (message (format "Wrote a workflow line into ~a note~a." (length plan) (if (= (length plan) 1) "" "s")))]
    [(eq? answer 'none) (message "No note needs a workflow line.")]
    [else (void)]))

(module+ test
  (require rackunit)
  (check-equal? (workflow-for-words '("TODO" "WAITING" "DONE")) "TODO WAITING | DOING | DONE | CANCELLED")
  (check-equal? (workflow-for-words '("NOW" "LATER")) "NOW | DOING | LATER | CANCELLED")
  (check-equal? (workflow-for-words '("TODO" "DOING" "DONE")) #f "nothing the built-in lacks")
  (check-equal? (workflow-for-words '("HIRE" "DOING" "FIRED")) "HIRE | DOING | FIRED | CANCELLED"
                "DOING keeps its own group")
  (define words '("TODO" "WAITING" "DONE"))
  (define (applied text) (let ([e (workflow-line-edit text words)]) (and e (apply-edits text (list e)))))
  (check-equal? (applied "# WAITING on Bob\n") "---\nworkflow: TODO WAITING | DOING | DONE | CANCELLED\n---\n# WAITING on Bob\n")
  (check-equal? (applied "---\ntitle: X\n---\n## WAITING b\n")
                "---\ntitle: X\nworkflow: TODO WAITING | DOING | DONE | CANCELLED\n---\n## WAITING b\n")
  (check-false (applied "# TODO a\n\n# DONE b\n") "only built-in words")
  (check-false (applied "---\nworkflow: TODO | | DONE |\n---\n# WAITING x\n") "already has one")
  (check-false (applied "```\n# WAITING in code\n```\n") "a code block holds no heading")
  (check-false (applied "Some WAITING prose\n")))
