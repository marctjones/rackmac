#lang racket/base
;; Note Fields: the front matter of a note in a form, with what the note's type says of each field (rackmac #692, #905). The types are in the folder Templates (note-types.rkt).
;; The Markdown part shows the front matter in the note itself (rackmac-parts/markdown/properties.rkt).
(provide note-fields)
(require racket/list racket/string
         (only-in "../rally/rally/main.rkt" call-soon signal-peek)
         "../rackmac-kernel/main.rkt" (only-in "../rackmac-kernel/part/text.rkt" document-text rope->string)
         "../rackmac-notes/blanks.rkt" "../rackmac-notes/note-types.rkt" "blank-form.rkt" (only-in "commands.rkt" read-only-document?) "menus.rkt" "note-types.rkt" "workspace.rkt")

(define (short s) (if (> (string-length s) 120) (string-append (substring s 0 119) "\u2026") s))
(define (words-of value) (if (list? value) (string-join value ", ") value))
(define (value-of words list?) (if list? (filter (lambda (w) (not (string=? w ""))) (map string-normalize-spaces (string-split words ","))) words))
;; What is asked about a note: its fields, in the order they have there, then those of its type that it lacks, and its tags. What a template says of new notes is left out.
(define (fields-asked text)
  (define has (filter (lambda (p) (not (regexp-match? #px"^(?:template$|template[.]|field[.])" (car p)))) (note-values text)))
  (define type (let ([v (cdr (or (assoc "type" has) '(#f . "")))]) (and (string? v) (not (string=? v "")) (note-type-named v))))
  (define of-type (if type (note-type-fields type) '()))
  (define (its-field name) (findf (lambda (f) (string=? (blank-key (note-field-name f)) (blank-key name))) of-type))
  (define (has? name) (ormap (lambda (p) (string=? (blank-key (car p)) (blank-key name))) has))
  (define there
    (for/list ([p (in-list has)])
      (asked-for (note-field (car p) (let ([f (its-field (car p))]) (if (and f (string? (cdr p))) (note-field-kind f) 'text))) (words-of (cdr p)))))
  ;; what the file does not understand is not asked for either: it would be written over
  (define skipped (note-not-understood text))
  (define missing (filter (lambda (f) (not (or (has? (note-field-name f)) (member (note-field-name f) skipped)))) of-type))
  (append there (map (lambda (f) (asked-for f "")) missing) (if (or (has? "tags") (member "tags" skipped)) '() (list (asked "tags" 'text "")))))

(define (with-answers text questions answers)
  (define had (note-values text))
  (for/fold ([text text]) ([q (in-list questions)])
    (define name (asked-name q))
    (define answer (hash-ref answers (blank-key name)))
    (define was (assoc name had))
    (cond [(string=? answer (asked-initial q)) text]
          [else (with-note-value text name (value-of answer (if was (list? (cdr was)) (string=? name "tags"))))])))
;; The one edit between two texts, as small as it can be, so that the caret stays where it is.
(define (edit-between old new)
  (define most (min (string-length old) (string-length new)))
  (define from (let next ([i 0]) (if (and (< i most) (char=? (string-ref old i) (string-ref new i))) (next (add1 i)) i)))
  (define after
    (let next ([n 0])
      (if (and (< n (- most from)) (char=? (string-ref old (- (string-length old) n 1)) (string-ref new (- (string-length new) n 1)))) (next (add1 n)) n)))
  (list from (- (string-length old) after) (substring new from (- (string-length new) after))))

(define (ask-fields! ctx)
  (define view (context-view ctx))
  (define version (document-record-version (context-record ctx)))
  (define text (rope->string (document-text (context-value ctx))))
  (define questions (fields-asked text))
  (define skipped (note-not-understood text))
  (call-soon
   (lambda ()
     (ask-questions! "Note Fields" questions "Change Note"
                     (lambda (answers)
                       (define new (if answers (with-answers text questions answers) text))
                       (unless (string=? new text)
                         (when (view-record (signal-peek workspace-signal) view) (void (run-from-window! view 'replace-text (list (edit-between text new)) version)))))
                     #:hint (and (pair? skipped) (string-append "Not understood, and kept as written: " (short (string-join skipped ", "))))))))

(define-command (note-fields)
  #:title "Note Fields\u2026" #:repeatable? #f #:scope (in-kind 'markdown)
  #:help "Shows the fields at the start of the note, such as its status or its client, in a form where you can change them. The note's type says what each can be."
  #:applies (lambda (ctx) (and (context-view ctx) (not (read-only-document? (context-record ctx)))))
  (ask-fields! ctx))
(void (register! 'menu-item 'note-fields (menu-item 'note-fields 'format 60 10) #:scope (in-kind 'markdown)))
