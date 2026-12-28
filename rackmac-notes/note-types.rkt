#lang racket/base
;; Types of note, which a person makes without code (rackmac #692, #905): a template is a note like any other, and its front matter says what is asked for a new note
;; and where that goes (docs/OUTLINE-FORMAT.md, section 16). All of it is data. Nothing here looks at a disk, and nothing that a template says is run.
;;
;;   ---
;;   template: true
;;   type: Project
;;   template.folder: Projects
;;   field.status: [planned, active, done]
;;   field.due: day
;;   ---
;;   # {{title}}
(require racket/contract/base racket/list racket/string
         (only-in "../rackmac-markdown/main.rkt" all-extensions document-children edit-text front-matter-field-edit front-matter-list-edit front-matter-fields front-matter-skipped front-matter? parse-document)
         "blanks.rkt")
;; today: a day that is this one until it is changed. A list: the choices, of which the first is chosen at first.
(define kind/c (or/c 'text 'day 'today 'number 'yes-or-no (non-empty-listof string?)))
(define value/c (or/c string? (listof string?)))
(provide
 (contract-out
  [struct note-field ([name string?] [kind kind/c])]
  ;; folder: "" for the folder of notes itself. file-name: with blanks, "" for the title. Both as the person wrote them.
  [struct note-type ([name string?] [folder string?] [file-name string?] [fields (listof note-field?)])]
  [read-note-type (-> string? string? note-type?)]                       ; of a template's text and its file's name, which names it when it says no type
  [problem-with-type (-> note-type? (or/c #f string?))]                  ; words for the person
  [new-type-text (-> note-type? (listof string?) string?)]               ; and the headings that its notes begin with
  [change-type-text (-> string? note-type? string?)]                     ; the template's text for a type that was changed; all else in it stays
  ;; What is asked for a new note of it, in order: the title, the fields, and the other blanks. filled?: whether the name of a blank, in small letters, fills itself.
  [type-questions (-> string? note-type? (-> string? any/c) (listof note-field?))]
  ;; The note that it makes. value-of: is given a name in small letters and gives the answer, or #f to leave the blank.
  [note-from-template (-> string? (-> string? (or/c #f string?)) string?)]
  [type-list-question (-> note-type? string?)]                           ; the view that lists its notes with their fields
  [field-names-in (-> string? (listof string?))]                         ; of a template's fields, in small letters
  ;; The front matter of a note: (cons name value) each, and what is there that is not understood, by its name or its line.
  [note-values (-> string? (listof (cons/c string? value/c)))]
  [note-not-understood (-> string? (listof string?))]
  [with-note-value (-> string? string? value/c string?)]))               ; the text with this one changed or added

(struct note-field (name kind) #:transparent)
(struct note-type (name folder file-name fields) #:transparent)

;; ---- front matter as it is written ------------------------------------------------------------------

;; Its lines between the dashes, in entries: each with the name before its colon, or #f, and as it is written. body: all after it, with the line of dashes.
(struct front (open entries close body))
(define (front-of text)
  (define m (regexp-match #px"^(\uFEFF?---[ \t]*\r?\n)((?:[^\n]*\n)*?)((?:---|[.]{3})[ \t]*(?:\r?\n|$))(.*)$" text))
  (and m (front (second m) (entries-in (third m)) (fourth m) (fifth m))))
(define (entries-in written)
  (define-values (done now)
    (for/fold ([done '()] [now #f]) ([line (in-list (regexp-match* #rx"[^\n]*\n" written))])
      (cond [(and now (car now) (regexp-match? #px"^(?:[ \t]+\\S|-\\s)" line)) (values done (cons (car now) (string-append (cdr now) line)))]
            [else (define key (regexp-match #px"^([^\\s:#\"'?\\[\\]{}-][^:]*?)\\s*:(?:\\s|$)" line))
                  (values (if now (cons now done) done) (cons (and key (second key)) line))])))
  (reverse (if now (cons now done) done)))
(define (break-in text) (if (regexp-match? #rx"\r\n" text) "\r\n" "\n"))

;; An entry with this value, as rackmac-markdown writes one: in quotes where YAML would read something else.
(define (entry name value break)
  (define none "---\n---\n")
  (define words (if (list? value) (edit-text (front-matter-list-edit none name (map string-normalize-spaces value))) (edit-text (front-matter-field-edit none name (string-normalize-spaces value)))))
  (cons name (string-replace words "\n" break)))
(define (written value) (second (regexp-match #rx"^x: (.*)\n$" (cdr (entry "x" value "\n")))))
(define (assemble f entries body)
  (string-append (front-open f) (string-append* (map cdr entries)) (front-close f) body))

(define (parsed-front text)
  (define f (front-of text))
  (and f (findf front-matter? (document-children (parse-document (assemble f (front-entries f) "") #:extensions all-extensions)))))
(define (note-values text) (let ([p (parsed-front text)]) (if p (front-matter-fields p) '())))
(define (note-not-understood text) (let ([p (parsed-front text)]) (if p (front-matter-skipped p) '())))
(define (with-note-value text name value)
  (define break (break-in text))
  (define its (entry name value break))
  (define f (front-of text))
  (cond [(not f) (string-append "---" break (cdr its) "---" break text)]
        [(assoc name (front-entries f)) (assemble f (for/list ([e (in-list (front-entries f))]) (if (equal? (car e) name) its e)) (front-body f))]
        [else (assemble f (append (front-entries f) (list its)) (front-body f))]))

;; ---- what a template says ---------------------------------------------------------------------------

(define (field-of key) (cond [(and key (regexp-match #px"^field[.](.+)$" key)) => second] [else #f]))
(define (of-the-template? key) (and key (or (string=? key "template") (string-prefix? key "template."))))
(define words-for '((text . "text") (day . "day") (today . "today") (number . "number") (yes-or-no . "yes or no")))
(define (kind-from value)
  (cond [(list? value) (let ([some (remove-duplicates (filter (lambda (s) (not (string=? s ""))) (map string-normalize-spaces value)))]) (if (null? some) 'text some))]
        [(findf (lambda (p) (string=? (cdr p) (string-foldcase (string-normalize-spaces value)))) words-for) => car]
        [else 'text]))
(define (kind->value kind) (if (list? kind) kind (cdr (assq kind words-for))))

(define (read-note-type text file-name)
  (define its (note-values text))
  (define (said name) (let ([v (cdr (or (assoc name its) '(#f . "")))]) (if (string? v) (string-trim v) "")))
  (note-type (if (string=? (said "type") "") file-name (said "type")) (said "template.folder") (said "template.name")
             (remove-duplicates (for*/list ([p (in-list its)] [name (in-value (field-of (car p)))] #:when name) (note-field name (kind-from (cdr p)))) #:key (lambda (f) (blank-key (note-field-name f))))))
(define (field-names-in text) (map (lambda (f) (blank-key (note-field-name f))) (note-type-fields (read-note-type text ""))))

(define taken '("title" "type" "template" "aliases" "workflow" "folder" "modified" "tag"))      ; they mean something of their own in a note or in a view
(define (problem-with-type t)
  (define names (map note-field-name (note-type-fields t)))
  (define twice (check-duplicates names string=? #:key blank-key))
  (cond
    [(string=? (string-trim (note-type-name t)) "") "The type needs a name."]
    [twice (format "Two fields have the name \u201C~a\u201D." twice)]
    [else
     (for/or ([name (in-list names)])
       (cond [(string=? (string-trim name) "") "A field needs a name."]
             [(member (blank-key name) taken) (format "\u201C~a\u201D cannot be the name of a field: it means something else in a note." name)]
             [(not (regexp-match? #px"^(?!(?i:template|field|export)[.])\\p{L}(?:[^:,\"{}\\[\\]#\u0000-\u001F]*[^:,\"{}\\[\\]#\\s\u0000-\u001F])?$" name))
              (format "\u201C~a\u201D cannot be the name of a field. Begin with a letter, and leave out : , # quotes and brackets." name)]
             [(> (string-length name) 80) "The name of a field is too long."]
             [else #f]))]))

(define (type-entries t break)
  (define (some name value) (if (string=? (string-trim value) "") '() (list (entry name (string-trim value) break))))
  (append (list (entry "type" (string-trim (note-type-name t)) break))
          (some "template.folder" (note-type-folder t)) (some "template.name" (note-type-file-name t))
          (for/list ([f (in-list (note-type-fields t))]) (entry (string-append "field." (string-normalize-spaces (note-field-name f))) (kind->value (note-field-kind f)) break))))
;; `true` stands without quotes, as another program expects it.
(define (marked break) (cons "template" (string-append "template: true" break)))

(define (new-type-text t headings)
  (string-append "---\n" (string-append* (map cdr (cons (marked "\n") (type-entries t "\n")))) "---\n# {{title}}\n\n"
                 (string-append* (for/list ([h (in-list headings)]) (format "## ~a\n\n\n" h)))))
(define (change-type-text text t)
  (define break (break-in text))
  (define f (front-of text))
  (define mine (type-entries t break))
  (define (mine? key) (or (member key '("type" "template")) (of-the-template? key) (field-of key)))
  (cond [(not f) (string-append "---" break (string-append* (map cdr (cons (marked break) mine))) "---" break text)]
        [else
         (define-values (before after) (splitf-at (front-entries f) (lambda (e) (not (mine? (car e))))))
         (assemble f (append before (cons (marked break) mine) (filter (lambda (e) (not (mine? (car e)))) after)) (front-body f))]))

;; ---- a new note -------------------------------------------------------------------------------------

(define (type-questions text t filled?)
  (define its (note-type-fields t))
  (define names (map (lambda (f) (blank-key (note-field-name f))) its))
  (define blanks (append-map blank-names (list text (note-type-folder t) (note-type-file-name t))))
  (define title? (or (string=? (note-type-file-name t) "") (member "title" (map blank-key blanks))))
  (append (if title? (list (note-field "Title" 'text)) '())
          its
          (for/list ([b (in-list (remove-duplicates blanks #:key blank-key))] #:unless (or (member (blank-key b) (cons "title" names)) (filled? (blank-key b)))) (note-field b 'text))))

(define (note-from-template text value-of)
  (define f (front-of text))
  (cond
    [(not f) (fill-blanks text value-of)]
    [else
     (define break (break-in text))
     (define entries
       (for*/list ([e (in-list (front-entries f))] #:unless (of-the-template? (car e)))
         (define name (field-of (car e)))
         (cond [name (define value (or (value-of (blank-key name)) ""))
                     (if (string=? value "") (cons name (string-append name ":" break)) (entry name value break))]
               [(null? (blank-names (cdr e))) e]
               [else (cons (car e) (string-append* (map (lambda (line) (filled-line line value-of)) (regexp-match* #rx"[^\n]*\n" (cdr e)))))])))
     (define body (fill-blanks (front-body f) value-of))
     (if (null? entries) body (assemble f entries body))]))
;; A line of front matter, whose value stays one however it reads once it is filled in.
(define (filled-line line value-of)
  (define m (regexp-match #px"^(\\s*(?:-\\s+|[^\\s:-][^:]*:\\s*))(.*?)(\\s*)$" line))
  (define value (and m (third m)))
  (cond [(or (not m) (null? (blank-names value))) line]
        [(regexp-match? #rx"^\\[" value) (string-append (second m) (fill-blanks value (lambda (k) (let ([v (value-of k)]) (and v (string-normalize-spaces (regexp-replace* #rx"[][{}\",]" v " ")))))) (fourth m))]
        [else
         (define plain (cond [(regexp-match #px"^\"(.*)\"$" value) => (lambda (q) (regexp-replace* #px"\\\\([\"\\\\])" (second q) "\\1"))]
                             [(regexp-match #px"^'(.*)'$" value) => (lambda (q) (string-replace (second q) "''" "'"))]
                             [else value]))
         (define now (string-normalize-spaces (fill-blanks plain value-of)))
         (string-append (second m) (if (string=? now "") "" (written now)) (fourth m))]))

;; ---- a list of them ---------------------------------------------------------------------------------

;; Without the fields whose names a view would read as words of its own.
(define words-of-views #px"(?i:\\b(?:where|group|sort|limit|show|total|order|with|by|ascending|descending|asc|desc|up|down)\\b)")
(define (type-list-question t)
  (define columns (filter (lambda (n) (not (regexp-match? words-of-views n))) (map note-field-name (note-type-fields t))))
  (format "notes where type is \"~a\"\nshow as table with ~a" (string-replace (note-type-name t) "\"" "") (string-join (cons "title" columns) ", ")))
