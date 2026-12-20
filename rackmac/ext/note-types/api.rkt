#lang racket/base
;; Note Types' door for other extensions and a person's own files (fast path rule 4): define a kind of
;; note, and read the kinds there are. In an init file or an extension:
;;
;;   (require rackmac/ext/note-types/api)
;;   (define-note-type! "Client Call"
;;     #:folder "Calls"
;;     #:fields (list (make-note-field "client")
;;                    (make-note-field "billable" #:choices '("yes" "no")))
;;     #:sections '("Summary" "Follow-ups"))
;;
;; Every name is contracted here, at the door.
(require racket/contract/base "types.rkt")

(define default/c (or/c string? (-> string?) #f))
(define field-name/c (and/c string? (lambda (s) (regexp-match? #px"^[A-Za-z][A-Za-z0-9_-]*$" s))))

(provide note-type? note-field?
         (contract-out
          [make-note-field (->* (field-name/c)
                                (#:label (or/c string? #f) #:choices (listof string?) #:default default/c)
                                note-field?)]
          [define-note-type! (->* ((and/c string? (lambda (s) (regexp-match? #px"[A-Za-z0-9]" s))))
                                  (#:folder (or/c string? #f) #:fields (listof note-field?)
                                   #:sections (listof string?) #:doc string?)
                                  void?)]
          [all-note-types (-> (listof note-type?))]
          [find-note-type (-> any/c (or/c note-type? #f))]
          [note-type-name (-> note-type? string?)]
          [note-type-folder (-> note-type? (or/c string? #f))]
          [note-type-fields (-> note-type? (listof note-field?))]
          [note-type-sections (-> note-type? (listof string?))]
          [note-type-doc (-> note-type? string?)]
          [note-field-name (-> note-field? string?)]
          [note-field-label (-> note-field? string?)]
          [note-field-choices (-> note-field? (listof string?))]
          [new-typed-note-text (-> note-type? string? string?)]
          [note-type-of (-> string? (or/c note-type? #f))]
          ;; the field-and-value picks for a type: (list label detail "field\tvalue")
          [field-choice-items (-> note-type? (listof (list/c string? string? string?)))]))
