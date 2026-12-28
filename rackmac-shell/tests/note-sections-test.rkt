#lang racket/base
;; A heading of a note moved with all under it (rackmac #905): how it reads elsewhere, what goes with it, and which links change. First of texts alone, then in Rackmac without a
;; window on the screen.
(require "isolated.rkt" "support.rkt" rackunit racket/file racket/list racket/string
         (only-in "../../rally/rally/editor.rkt" selection-cursor) (only-in "../../rally/rally/text.rkt" apply-edits edit)
         (only-in "../../rally/rally/test.rkt" accessibility-node-name find-all handle-node press!) (prefix-in kit: (only-in "../../rally/rally/test.rkt" type!))
         "../../rackmac-kernel/main.rkt" (except-in "../entries.rkt" panel) "../files.rkt" "../note-links.rkt" "../note-sections.rkt" "../window.rkt" "../workspace.rkt")

(define (at text words) (caar (regexp-match-positions (regexp-quote words) text)))
(define (made text edits) (apply-edits text (map (lambda (e) (apply edit e)) edits)))

(define move (section-format-move note-sections))
(define (moved text words to to-words) (let ([a (move text (at text words) to (and to-words (at to to-words)))]) (if (string? a) a (made to (list (list (first a) (first a) (second a)))))))
(test-case "levels, blank lines and line ends"
  (check-equal? (moved "# A\n\n## B ##\n\nx\n\n### C\ny" "B" "# T\n\nt\n\n# U\n" "T") "# T\n\nt\n\n## B ##\n\nx\n\n### C\ny\n\n# U\n")
  (check-equal? (moved "# A\n\nx\n\n## B\n" "A" "# T\n\n## U" "U") "# T\n\n## U\n\n### A\n\nx\n\n#### B\n")
  (check-equal? (moved "# A\n## B\nx\n" "B" "" #f) "# B\nx\n")
  (check-equal? (moved "# A\n" "A" "t\n" #f) "t\n\n# A\n")
  (check-equal? (moved "# A\n\nx\n" "A" "# T\r\n\r\n# U\r\n" "T") "# T\r\n\r\n## A\r\n\r\nx\r\n\r\n# U\r\n"))
(test-case "a heading with a line under it"
  (check-equal? (moved "A *b*\n=====\n\nC\n---\n" "A" "# T\n" "T") "# T\n\nA *b*\n-----\n\n### C\n")
  (check-equal? (moved "# X\n\nA\nb\n---\nx\n" "A" "# T\n" #f) "# T\n\nA\nb\n===\nx\n")
  (check-equal? (moved "A\nb\n---\nx\n" "A" "## T\n" "T") "## T\n\n### A b\nx\n"))
(test-case "what is only a heading in code or a quote is left as it is"
  (check-equal? (moved "# A\n\n```\n# no\n```\n\n> # q\n" "A" "# T\n" "T") "# T\n\n## A\n\n```\n# no\n```\n\n> # q\n")
  (check-equal? (map outline-entry-title ((section-format-headings note-sections) "# A\n\n> # q\n\n```\n# no\n```\n## B\n")) '("A" "B")))
(test-case "what cannot be is said"
  (check-regexp-match #rx"deeper than level 6" (moved "# A\n## B\n" "A" "##### T\n" "T"))
  (check-regexp-match #rx"no state \u201CREVIEW\u201D" (moved "---\nworkflow: DRAFT | REVIEW | FILED | GONE\n---\n# REVIEW A\n" "REVIEW A" "# T\n" "T"))
  (check-regexp-match #rx"\u201CREVIEW\u201D would be read as a state" (moved "# REVIEW A\n" "REVIEW" "---\nworkflow: DRAFT | REVIEW | FILED | GONE\n---\n# T\n" "T"))
  (check-equal? (moved "# TODO A\n" "A" "# T\n" "T") "# T\n\n## TODO A\n"))

;; ---- to another note. notes: name -> text
(define root (if (eq? (system-type) 'windows) "C:\\n" "/n"))
(define (path name) (apply build-path root (string-split name "/")))
(define (between notes from words to to-words)
  (define (text name) (cdr (assoc name notes)))
  (define all (for/list ([n (in-list notes)]) (list (path (car n)) (cdr n) (links-in (cdr n) (path (car n))))))
  (define others (filter (lambda (n) (not (member (first n) (list (path from) (path to))))) all))
  (define answer
    (section-to-note (make-note-index (map (lambda (n) (list (first n))) all)) #:text (text from) #:path (path from) #:place (at (text from) words)
                     #:to (text to) #:to-path (path to) #:to-place (and to-words (at (text to) to-words)) #:others others))
  (if (string? answer) answer
      (append (list (made (text from) (first answer)) (made (text to) (second answer)))
              (for/list ([o (in-list (third answer))]) (made (second (assoc (car o) others)) (cdr o))))))
(define-syntax-rule (check-between (notes from words to to-words) result ...) (check-equal? (between notes from words to to-words) (list result ...)))

(test-case "links that lead into the section, from everywhere"
  (check-between ('(("A.md" . "# A\n\n[[#Paint]] and [p](#paint) and [[#Rest]]\n\n## Paint\n\nx\n\n## Rest\n") ("B.md" . "# B\n\n[[A#Paint|there]] [[A]] [[A#Rest]]\n") ("In/C.md" . "[p](../A.md#paint) [[A#Paint]]\n") ("D.md" . "[[A]]\n"))
                  "A.md" "## Paint" "B.md" "# B")
                 "# A\n\n[[B#Paint]] and [p](B.md#paint) and [[#Rest]]\n\n## Rest\n"
                 "# B\n\n[[B#Paint|there]] [[A]] [[A#Rest]]\n\n## Paint\n\nx\n"
                 "[p](../B.md#paint) [[B#Paint]]\n"))
(test-case "links in the section, to a note in another folder"
  (check-between ('(("A.md" . "# A\n\n## Paint\n\n[[#Paint]] [[#Rest]] [r](#rest) [[A]] ![i](pic.png) [z](In/Z.md) [w](https://x.org) [[Nobody]]\n\n## Rest\n") ("In/B.md" . "# B\n") ("In/Z.md" . "z\n"))
                  "A.md" "## Paint" "In/B.md" "# B")
                 "# A\n\n## Rest\n"
                 "# B\n\n## Paint\n\n[[#Paint]] [[A#Rest]] [r](../A.md#rest) [[A]] ![i](../pic.png) [z](Z.md) [w](https://x.org) [[Nobody]]\n"))
(test-case "footnotes go where they are used"
  (check-between ('(("A.md" . "# A\n\nr[^1]\n\n## Paint\n\np[^2] q[^x]\n\n## Rest\n\nr[^x]\n\n[^1]: one\n[^2]: two\n[^x]: both\n") ("B.md" . "# B\n\nb[^2]\n\n[^2]: other\n")) "A.md" "## Paint" "B.md" "# B")
                 "# A\n\nr[^1]\n\n## Rest\n\nr[^x]\n\n[^1]: one\n[^x]: both\n"
                 "# B\n\nb[^2]\n\n[^2]: other\n\n## Paint\n\np[^3] q[^x]\n\n[^3]: two\n\n[^x]: both\n")
  ;; those of the whole note stand under its last heading
  (check-between ('(("A.md" . "# A\n\nr[^1]\n\n## Last\n\np[^2]\n\n[^1]: one\n[^2]: two\n") ("B.md" . "# B\n")) "A.md" "## Last" "B.md" "# B")
                 "# A\n\nr[^1]\n\n[^1]: one\n"
                 "# B\n\n## Last\n\np[^2]\n\n[^2]: two\n"))
(test-case "so do the targets of links that are written elsewhere"
  (check-between ('(("A.md" . "# A\n\n## Paint\n\n[p][shop] [o]\n\n## Rest\n\n[o]\n\n[shop]: In/S.md\n[o]: https://o.org\n") ("In/B.md" . "# B\n") ("In/S.md" . "")) "A.md" "## Paint" "In/B.md" "# B")
                 "# A\n\n## Rest\n\n[o]\n\n[o]: https://o.org\n"
                 "# B\n\n## Paint\n\n[p][shop] [o]\n\n[shop]: S.md\n\n[o]: https://o.org\n")
  (check-regexp-match #rx"name of another link" (between '(("A.md" . "# A\n\n## P\n\n[o]\n\n[o]: https://o.org\n") ("B.md" . "# B\n\n[o]: https://b.org\n")) "A.md" "## P" "B.md" "# B"))
  (check-between ('(("A.md" . "# A\n\n[o]\n\n## P\n\n[o]\n\n[o]: https://o.org\n") ("B.md" . "# B\n\n[o]: https://o.org\n")) "A.md" "## P" "B.md" "# B")
                 "# A\n\n[o]\n\n[o]: https://o.org\n" "# B\n\n[o]: https://o.org\n\n## P\n\n[o]\n"))
(test-case "tasks that wait for others"
  (check-between ('(("A.md" . "# A\n\n- [ ] One ^one\n- [ ] Two after ^two\n\n## P\n\n- [ ] Deux ^two\n- [ ] Trois after ^one\n- [ ] Quatre after ^two\n") ("B.md" . "# B\n\n[[A#^two]]\n")) "A.md" "## P" "B.md" "# B")
                 "# A\n\n- [ ] One ^one\n- [ ] Two after [[B#^two]]\n\n"
                 "# B\n\n[[B#^two]]\n\n## P\n\n- [ ] Deux ^two\n- [ ] Trois after [[A#^one]]\n- [ ] Quatre after ^two\n")
  (check-regexp-match #rx"a task named \\^two" (between '(("A.md" . "# P\n- [ ] D ^two\n") ("B.md" . "# B\n- [ ] E ^two\n")) "A.md" "# P" "B.md" "# B")))
(test-case "a heading that is there already is only in the way when a link leads to one of the two"
  (check-between ('(("A.md" . "# P\n") ("B.md" . "# B\n\n## P\n")) "A.md" "# P" "B.md" "# B") "" "# B\n\n## P\n\n## P\n")
  (check-regexp-match #rx"a heading \u201CP\u201D in \u201CB\u201D already" (between '(("A.md" . "[[#P]]\n\n# P\n") ("B.md" . "# B\n\n## P\n")) "A.md" "# P" "B.md" "# B"))
  (check-regexp-match #rx"already" (between '(("A.md" . "# P\n") ("B.md" . "[[#P]]\n\n# B\n\n# P\n")) "A.md" "# P" "B.md" "# B"))
  (check-equal? (length (between '(("A.md" . "# P\n") ("B.md" . "[[#P]]\n\n# P\n\n# B\n")) "A.md" "# P" "B.md" "# B")) 2))

;; ---- in Rackmac -------------------------------------------------------------------------------------------

(start-shell!)
(define shell (open-shell!))
(turns)
(define (offered) (for/list ([h (in-list (find-all shell #:role 'list-box-option))]) (accessibility-node-name (handle-node h))))
(define notes (build-path folder "Notes"))
(define (note name) (build-path notes name))
(define (write! name words) (make-directory* notes) (call-with-output-file (note name) #:exists 'truncate (lambda (out) (void (write-string words out)))))
(define (holds? name words) (void (until (format "~s in ~a" words name) (lambda () (equal? (file->string (note name)) words)))))
(define (said? words) (void (until words (lambda () (ormap (lambda (m) (string-contains? m words)) (messages))))))
(define (move! view words to)
  (update-view! view #:selection (selection-cursor (at (text-in view) words)))
  (turns)
  (check-equal? (run! view 'move-section) 'done)
  (void (until "the picker" (lambda () (pair? (find-all shell #:role 'dialog)))))
  (kit:type! shell to)
  (turns)
  (press! shell 'enter)
  (turns))
(define trip "# Trip\n\nSee [[#Paint]].\n\n## Paint\n\nblue\n\n## Rest\n")
(define home "# Home\n\n## Rooms\n\n## Garden\n")
(define plan "[[Trip#Paint]]\n")
(for ([n (in-list (list (cons "Trip.md" trip) (cons "Home.md" home) (cons "Plan.md" plan)))]) (write! (car n) (cdr n)))
(void (choosing notes (run! #f 'add-notes-folder)))
(turns)

(test-case "to a heading of another note, with the links, and all back at once"
  (define view (open-file! (note "Trip.md")))
  (define open-plan (open-file! (note "Plan.md")))
  (move! view "blue" "Rooms")
  (holds? "Home.md" "# Home\n\n## Rooms\n\n### Paint\n\nblue\n\n## Garden\n")
  (holds? "Trip.md" "# Trip\n\nSee [[Home#Paint]].\n\n## Rest\n")
  (holds? "Plan.md" "[[Home#Paint]]\n")
  (check-equal? (text-in open-plan) "[[Home#Paint]]\n")
  (said? "Links were changed in 1 other note.")
  (answering "Undo Move" (check-equal? (run! #f 'undo-rename) 'done) (turns))
  (for ([n (in-list (list (cons "Trip.md" trip) (cons "Home.md" home) (cons "Plan.md" plan)))]) (holds? (car n) (cdr n)))
  (close-all!))
(test-case "in the same note it is one step of Undo"
  (define view (open-file! (note "Trip.md")))
  (move! view "blue" "Rest")
  (void (until "it" (lambda () (equal? (text-in view) "# Trip\n\nSee [[#Paint]].\n\n## Rest\n\n### Paint\n\nblue\n"))))
  (run! view 'undo)
  (check-equal? (text-in view) trip)
  (close-all!))
(test-case "a note whose links changed was changed since: the section goes back all the same"
  (define view (open-file! (note "Trip.md")))
  (move! view "blue" "Garden")
  (holds? "Plan.md" "[[Home#Paint]]\n")
  (holds? "Trip.md" "# Trip\n\nSee [[Home#Paint]].\n\n## Rest\n")
  (close-all!)
  (write! "Plan.md" "[[Home#Paint]] and more\n")
  (answering "Undo Move" (check-equal? (run! #f 'undo-rename) 'done) (turns))
  (holds? "Trip.md" trip)
  (holds? "Home.md" home)
  (said? "\u201CPlan.md\u201D was not changed")
  (check-equal? (file->string (note "Plan.md")) "[[Home#Paint]] and more\n"))
