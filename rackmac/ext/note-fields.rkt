#lang racket/base
;; Note Fields: a note's front matter as a list of fields with their values, changed without seeing
;; YAML (the developers-and-modes plan, B1, "Fields as a form"). The file stays ordinary Markdown with a
;; `---` block: a field is changed by the same one-line edit Set Matter makes (Markdown's
;; front-matter-field-edit), as one undoable step in the open tab.
;;
;; A field that holds a list (`tags: [a, b]`) is shown but not changed here, since one line of text
;; would turn it into a single value; the panel says to edit it in the text.
;;
;; Written as an outside author would: rackmac/api, Markdown's door and Racket's own libraries
;; (tests/note-fields-test.rkt checks the imports).
(require racket/class racket/list racket/string
         "../api.rkt"                         ; an outside extension writes (require rackmac/api)
         "markdown/api.rkt")                  ; ... and (require rackmac/ext/markdown/api)

(provide note-fields skipped-fields field-rows set-field-text)

(declare-extension! #:name "Note Fields" #:version "0.1" #:requires-api 1
                    #:doc "A note's front-matter fields as a list you can change without seeing YAML.")

;; ---- reading (pure) -----------------------------------------------------------------------------------

;; The front-matter block at the start of `text`, with its fences, or #f. Only that block is parsed, so a
;; long note costs no more than a short one.
(define (front-matter-block text)
  (define m (regexp-match-positions #px"^---[ \t]*\r?\n(?:.*?\r?\n)??(?:---|\\.\\.\\.)[ \t]*(?:\r?\n|$)" text))
  (and m (substring text 0 (cdar m))))

;; The front-matter node of the note `text`, or #f.
(define (note-front-matter text)
  (define block (front-matter-block text))
  (define doc (and block (parse-document block #:extensions all-extensions)))
  (and doc (findf front-matter? (document-children doc))))

;; The fields of the note `text`, in order: (cons name value), the value a string or a list of strings.
;; '() when there is no front matter. Entries the YAML reader does not understand are left out here
;; (see `skipped-fields`) and kept in the file as written.
(define (note-fields text)
  (define fm (note-front-matter text))
  (if fm (front-matter-fields fm) '()))

;; The keys of the entries the YAML reader skipped (a nested map, a multi-line value), in order.
(define (skipped-fields text)
  (define fm (note-front-matter text))
  (if fm (front-matter-skipped fm) '()))

;; The panel's note: why there is nothing to show, or which fields Rackmac kept without reading.
(define (fields-note b)
  (cond [(not b) "Open a note to see its fields."]
        [(pair? (skipped-fields (buffer-string b)))
         (format "Not shown, kept as written: ~a (Rackmac reads single values and lists only)."
                 (string-join (skipped-fields (buffer-string b)) ", "))]
        [else #f]))

(define (value-text v) (if (list? v) (string-join v ", ") v))

;; The panel's rows for `text`: one per field; a row's data is (cons name value).
(define (field-rows text)
  (for/list ([f (in-list (note-fields text))])
    (panel-row (car f) (list (car f) (value-text (cdr f))) f)))

;; The edit that sets `field` to `value` in `text`: (list start end replacement). Pure.
(define (set-field-text text field value)
  (define e (front-matter-field-edit text field value))
  (list (edit-start e) (edit-end e) (edit-text e)))

;; ---- the current note -----------------------------------------------------------------------------------

;; The current tab when it is an editable Markdown note, else #f.
(define (current-note)
  (define b (current-buffer))
  (and b (text-buffer? b) (eq? (send b get-mode) 'markdown-mode) (not (buffer-read-only-reason b)) b))

(define field-name-rx #px"^[A-Za-z][A-Za-z0-9_-]*$")

(define (set-field! b field value)
  (define-values (start end new) (apply values (set-field-text (buffer-string b) field value)))
  (replace-range! start end new b))

;; ---- commands --------------------------------------------------------------------------------------------

(define (field-spec)
  (ask-choice "Field"
              (lambda ()
                (define b (current-note))
                (for/list ([f (in-list (if b (note-fields (buffer-string b)) '()))] #:unless (list? (cdr f)))
                  (list (car f) (value-text (cdr f)) (car f))))
              #:allow-new? #t #:describe "a field"))

(define-command (set-note-field [field (field-spec)] [value (ask-text "Value" #:allow-empty? #t)])
  #:title "Set Note Field\u2026"
  #:aliases ("set field" "add field" "change field" "front matter" "property" "set property")
  #:category "Note Fields"
  #:help "Set one of this note's fields (its front matter), or add a new one."
  #:doc "Choose a field of this note, or name a new one, and give its value. The note's front matter changes by one line; Undo takes it back."
  #:when current-note
  (define b (current-note))
  (define name (and field (string-trim field)))
  (cond
    [(not (and b name value)) (void)]
    [(not (regexp-match? field-name-rx name))
     (message "A field name starts with a letter and holds letters, digits, - and _ only.")]
    [(list? (cdr (or (assoc name (note-fields (buffer-string b))) (cons #f #f))))
     (message "~a holds a list; change it in the note's text." name)]
    [else (set-field! b name (string-trim value))]))

(define-command (show-note-fields)
  #:title "Note Fields"
  #:menu "View" #:menu-order 46 #:icon "info"
  #:aliases ("fields" "properties" "front matter" "note properties" "metadata")
  #:category "Note Fields"
  #:help "Show this note's fields (its front matter) as a list you can change."
  (set-panel-shown! 'note-fields #t))

(define-command (hide-note-fields)
  #:title "Hide Note Fields" #:category "Note Fields"
  #:help "Close the Note Fields panel."
  #:when (lambda () (panel-shown? 'note-fields))
  (set-panel-shown! 'note-fields #f))

;; ---- the panel ---------------------------------------------------------------------------------------------

(define (scalar-row? r) (and r (string? (cdr (panel-row-data r)))))

(define-panel note-fields
  #:title "Note Fields"
  #:place 'right
  #:view (panel-table-view
          #:columns '("Field" "Value")
          #:rows (lambda () (let ([b (current-note)]) (if b (field-rows (buffer-string b)) '())))
          #:empty "This note has no fields. Add Field gives it one (a line like \"client: Acme\" at the top)."
          #:note (lambda () (fields-note (current-note)))
          #:detail (lambda (r) (if (scalar-row? r) "" "A list: change it in the note's text."))
          #:refresh-on '(current-buffer-changed buffer-modified-changed after-command after-save))
  #:actions (list (panel-action "Change\u2026" (lambda (r) (run-command 'set-note-field (car (panel-row-data r))))
                                #:default? #t #:when scalar-row?)
                  (panel-action "Add Field\u2026" (lambda (r) (run-command 'set-note-field))
                                #:when (lambda (r) (and (current-note) #t)))))
