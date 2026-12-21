#lang racket/base
;; The note-type registry and the text a new note of a type starts with. A note type is a kind of
;; note a person makes again and again (a meeting, a project, a contact): its fields, the choices a
;; field allows, the folder its notes go in and the headings they start with. A note says its type
;; with a `type:` field in its front matter, so it stays an ordinary Markdown file.
;;
;; Registering is undoable (register-undo!), so a type leaves with the extension or init file that
;; defined it.
(require racket/list racket/string
         (only-in "../../owner.rkt" register-undo!)
         "../markdown/api.rkt")

(provide (struct-out note-type) (struct-out note-field)
         make-note-field define-note-type! all-note-types find-note-type
         new-typed-note-text note-type-of field-choice-items)

;; name: the front-matter field; label: what a person reads; choices: the values offered ('() for
;; free text); default: a string, a thunk returning one, or #f for empty.
(struct note-field (name label choices default) #:transparent)
;; name: what `type:` holds and what a person reads ("Meeting"); folder: a subfolder of the first
;; Library folder, or #f; sections: the headings a new note starts with.
(struct note-type (name folder fields sections doc) #:transparent)

(define (make-note-field name #:label [label #f] #:choices [choices '()] #:default [default #f])
  (note-field name (or label (string-titlecase (string-replace name "-" " "))) choices default))

(define types '())   ; newest first

(define (define-note-type! name #:folder [folder #f] #:fields [fields '()] #:sections [sections '()]
                           #:doc [doc ""])
  (define old types)
  (set! types (cons (note-type name folder fields sections doc)
                    (filter (lambda (t) (not (string-ci=? (note-type-name t) name))) types)))
  (register-undo! 'note-type (lambda () (set! types old)))
  (void))

(define (all-note-types) (sort types string-ci<? #:key note-type-name))
(define (find-note-type name)
  (and (string? name) (findf (lambda (t) (string-ci=? (note-type-name t) name)) types)))

(define (field-default f)
  (define d (note-field-default f))
  (cond [(procedure? d) (d)]
        [(string? d) d]
        [(pair? (note-field-choices f)) (car (note-field-choices f))]
        [else ""]))

;; A new note of type `t` titled `title`: front matter with `type:` and every field (its default, or
;; empty), then the title as a heading and the type's sections.
(define (new-typed-note-text t title)
  (define pairs (cons (cons "type" (note-type-name t))
                      (for/list ([f (in-list (note-type-fields t))]) (cons (note-field-name f) (field-default f)))))
  (define fm (for/fold ([text ""]) ([p (in-list pairs)])
               (apply-edits text (list (front-matter-field-edit text (car p) (cdr p))))))
  (string-append fm "\n# " title "\n"
                 (string-append* (for/list ([s (in-list (note-type-sections t))]) (format "\n## ~a\n" s)))
                 "\n"))

;; The type a note's text names in `type:`, or #f.
(define (note-type-of text)
  (define m (regexp-match-positions #px"^---[ \t]*\r?\n(?:.*?\r?\n)??(?:---|\\.\\.\\.)[ \t]*(?:\r?\n|$)" text))
  (define doc (and m (parse-document (substring text 0 (cdar m)) #:extensions all-extensions)))
  (define fm (and doc (findf front-matter? (document-children doc))))
  (define v (and fm (assoc "type" (front-matter-fields fm))))
  (and v (string? (cdr v)) (find-note-type (cdr v))))

;; Every field-and-value a person can pick for a note of type `t`: (list label detail (list field value)).
;; A value must be a string to travel through a recording, so the pair is written "field\tvalue".
(define (field-choice-items t)
  (for*/list ([f (in-list (note-type-fields t))]
              [c (in-list (note-field-choices f))])
    (list (format "~a: ~a" (note-field-label f) c) "" (string-append (note-field-name f) "\t" c))))
