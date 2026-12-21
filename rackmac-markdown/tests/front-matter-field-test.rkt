#lang racket/base
;; front-matter-field and front-matter-field-edit (edits.rkt): one top-level field of the leading `---` block,
;; read and set on TEXT. MD-LIB moved them here from rackmac/ext/matters.rkt (PLATFORM-DESIGN §9.2, M2); the
;; expected values below were generated from matters.rkt's own reader and writer BEFORE the move (field
;; "matter"), so the move is shown to change nothing. Other field names, the contracts and the edit/apply-edits
;; round trip are checked after the table.
(require rackunit "../main.rkt")

;; GENERATED from matters.rkt's reader and writer as they were (before the move)
(define reads
  '(
    ("---\nmatter: Roe v. Doe\n---\nbody\n" "Roe v. Doe")
    ("---\ntitle: One\nmatter: Roe v. Doe\n---\n# H\n" "Roe v. Doe")
    ("---\nmatter: \"Roe v. Doe\"\n---\n" "Roe v. Doe")
    ("---\nmatter: \"Roe \\\"v.\\\" Doe\"\n---\n" "Roe \"v.\" Doe")
    ("---\nmatter: 'Acme: merger'\n---\n" "Acme: merger")
    ("---\nmatter: 'It''s'\n---\n" "It's")
    ("---\nmatter:   spaced out   \n---\n" "spaced out")
    ("---\nmatter : before colon\n---\n" "before colon")
    ("---\nmatter:\n---\n" #f)
    ("---\nmatter: \"\"\n---\n" #f)
    ("---\nmatters: not this\nmatter: this\n---\n" "this")
    ("---\nmatters: not this\n---\n" #f)
    ("---\r\nmatter: Crlf\r\n---\r\nbody" "Crlf")
    ("---\nmatter: Dots\n...\nbody" "Dots")
    ("---\nmatter: Open\nno closing fence\n" #f)
    ("---   \nmatter: Fence with spaces\n---  \n" "Fence with spaces")
    ("\n---\nmatter: Blank first\n---\n" #f)
    ("# Heading\nmatter: not in a block\n" #f)
    ("---\nnested:\n  deep: x\n- item\nmatter: still read\n---\n" "still read")
    ("---\n# a comment\nmatter: after comment\n---\n" "after comment")
    ("---\n  matter: indented\n---\n" #f)
    ("---\nmatter: x\n---\nmatter: y\n" "x")
    ("" #f)
    ("---\n---\n" #f)
    ("---\nMatter: capital\n---\n" #f)))
(define sets
  '(
    ("---\ntitle: One\nmatter: Roe v. Doe\n---\n# Deposition outline\ntext\n" "Roe v. Smith" (15 33 "matter: Roe v. Smith"))
    ("---\ntitle: X\n---\nbody\n" "Acme: merger" (13 13 "matter: \"Acme: merger\"\n"))
    ("# Heading\ntext\n" "Roe v. Doe" (0 0 "---\nmatter: Roe v. Doe\n---\n"))
    ("" "New" (0 0 "---\nmatter: New\n---\n"))
    ("---\n---\n" "In empty block" (4 4 "matter: In empty block\n"))
    ("---\nmatter: Old\n---\n" "# hash first" (4 15 "matter: \"# hash first\""))
    ("---\nmatter: Old\n---\n" "trailing space " (4 15 "matter: \"trailing space \""))
    ("---\nmatter: Old\n---\n" "say \"hi\"" (4 15 "matter: say \"hi\""))
    ("---\nmatter: Old\n---\n" "- dash" (4 15 "matter: \"- dash\""))
    ("---\nmatter: Old\n---\n" "[bracket]" (4 15 "matter: \"[bracket]\""))
    ("---\nmatter: Old\n---\n" "plain" (4 15 "matter: plain"))
    ("---\r\ntitle: X\r\n---\r\nbody" "Crlf" (15 15 "matter: Crlf\r\n"))
    ("---\r\nmatter: Old\r\n---\r\nbody" "Crlf replace" (5 16 "matter: Crlf replace"))
    ("a\r\nb\r\n" "Crlf make" (0 0 "---\r\nmatter: Crlf make\r\n---\r\n"))
    ("---\ntitle: X\n...\nbody" "Dots close" (13 13 "matter: Dots close\n"))
    ("---\ntitle: X\nno close\n" "Unterminated" (0 0 "---\nmatter: Unterminated\n---\n"))
    ("---\ntitle: X\n---" "No newline at end" (13 13 "matter: No newline at end\n"))
    ("---\nmatter: Old" "Open at end" (0 0 "---\nmatter: Open at end\n---\n"))
    ("---\nmatter:\n---\n" "Fill empty" (4 11 "matter: Fill empty"))
    ("---\nmatters: other\n---\n" "Prefix field" (19 19 "matter: Prefix field\n"))))
(define new-note-texts '(("Roe v. Doe" "---\nmatter: Roe v. Doe\n---\n\n") ("Acme: merger" "---\nmatter: \"Acme: merger\"\n---\n\n")))

(test-case "front-matter-field reads what matters.rkt's reader read"
  (for ([c (in-list reads)])
    (check-equal? (front-matter-field (car c) "matter") (cadr c) (format "~s" (car c)))))

(test-case "front-matter-field-edit is the edit matters.rkt's writer made, and applying it gives the new text"
  (for ([c (in-list sets)])
    (define e (front-matter-field-edit (car c) "matter" (cadr c)))
    (check-true (edit? e))
    (check-equal? (list (edit-start e) (edit-end e) (edit-text e)) (caddr c) (format "~s" (car c)))
    (define out (apply-edits (car c) (list e)))
    (check-equal? (front-matter-field out "matter") (let ([v (cadr c)]) (and (not (string=? v "")) v))
                  (format "reads back ~s" (cadr c)))))

(test-case "a new note's text is the edit on empty text, then a blank line (what matters.rkt's new-note-text made)"
  (for ([c (in-list new-note-texts)])
    (check-equal? (string-append (apply-edits "" (list (front-matter-field-edit "" "matter" (car c)))) "\n")
                  (cadr c))))

(test-case "another field name: only that field is read or replaced"
  (define t "---\nmatter: Roe\nclient: Acme Corp\n---\nbody\n")
  (check-equal? (front-matter-field t "client") "Acme Corp")
  (check-equal? (front-matter-field t "matter") "Roe")
  (check-equal? (front-matter-field t "cli") #f "a prefix of a field name is not the field")
  (check-equal? (apply-edits t (list (front-matter-field-edit t "client" "Initech")))
                "---\nmatter: Roe\nclient: Initech\n---\nbody\n")
  (check-equal? (apply-edits t (list (front-matter-field-edit t "status" "open")))
                "---\nmatter: Roe\nclient: Acme Corp\nstatus: open\n---\nbody\n")
  (check-equal? (front-matter-field "---\na.b: dotted\n---\n" "a.b") "dotted" "regexp characters in a name are literal")
  (check-equal? (front-matter-field "---\naxb: no\n---\n" "a.b") #f))

(test-case "the edit's offsets are into the text it was made for, and it is a normal edit for apply-edits"
  (define t "---\ntitle: T\n---\nbody\n")
  (define e (front-matter-field-edit t "matter" "X"))
  (check-equal? (edit-start e) (edit-end e) "an insertion")
  (check-equal? (apply-edits t (normalize-edits t (list e))) "---\ntitle: T\nmatter: X\n---\nbody\n"))

(test-case "the parser reads the same block the field functions write"
  ;; the tiny YAML reader and these functions agree on a block these functions made
  (define out (apply-edits "body\n" (list (front-matter-field-edit "body\n" "matter" "Roe v. Doe"))))
  (define doc (parse-document out #:extensions all-extensions))
  (define fm (car (document-children doc)))
  (check-true (front-matter? fm))
  (check-equal? (front-matter-fields fm) '(("matter" . "Roe v. Doe"))))

(test-case "setting a key that holds a block list or a nested map replaces its lines, and only them (#763)"
  (define t "---\ntags:\n  - a\n  - b\nauthor:\n  name: Ana\n# kept\n\ntitle: T\n---\nbody\n")
  (check-equal? (apply-edits t (list (front-matter-field-edit t "tags" "x")))
                "---\ntags: x\nauthor:\n  name: Ana\n# kept\n\ntitle: T\n---\nbody\n")
  (check-equal? (apply-edits t (list (front-matter-field-edit t "author" "Bo")))
                "---\ntags:\n  - a\n  - b\nauthor: Bo\n# kept\n\ntitle: T\n---\nbody\n"))

(test-case "a value YAML would read as another type is quoted, so it reads back as the same text (#763)"
  (define (written v) (apply-edits "body\n" (list (front-matter-field-edit "body\n" "f" v))))
  (for ([v (in-list '("true" "No" "null" "~" "42" "-1.5" "1e3" "0x1F" ".inf" "a: b" "#x" "[a]"))])
    (check-regexp-match #px"\nf: \"" (written v) v)
    (check-equal? (front-matter-field (written v) "f") v v))
  (check-equal? (written "") "---\nf: \n---\nbody\n" "an empty value stays empty, as note types write it")
  (for ([v (in-list '("Acme" "2027-01-08" "Roe v. Doe" "14:00" "https://example.com/a"))])
    (check-equal? (written v) (string-append "---\nf: " v "\n---\nbody\n") v)))

(test-case "the contracts refuse a non-string"
  (check-exn exn:fail:contract? (lambda () (front-matter-field 'x "matter")))
  (check-exn exn:fail:contract? (lambda () (front-matter-field-edit "" "matter" 5))))
