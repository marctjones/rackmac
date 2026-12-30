#lang racket/base
;; The small extensions of studies/small-extensions, each as a person has it: its program in the parts folder, loaded with Load This Part, which adds what it needs to
;; its manifest, and allowed as it asks.
(require "isolated.rkt" "support.rkt" rackunit racket/file racket/list racket/runtime-path racket/string
         (only-in "../../rally/rally/editor.rkt" decoration-from decoration-set->list decoration-to selection-single)
         (only-in "../../rally/rally/test.rkt" click! find)
         "../../rackmac-kernel/main.rkt" "../approvals.rkt" "../decorations.rkt" "../files.rkt" "../outline.rkt" "../parts.rkt" "../window.rkt" "../workspace.rkt")

(define-runtime-path theirs "../../studies/small-extensions/rackmac")
(start-shell!)
(void (open-shell!))
(turns)

(define (load-it! id)
  (define at (build-path (parts-folder) (symbol->string id)))
  (make-directory* (parts-folder))
  (copy-directory/files (build-path theirs (symbol->string id)) at)
  (delete-directory/files (build-path at "compiled") #:must-exist? #f)
  (define manifest (build-path at "part.rktd"))
  (unless (file-exists? manifest) (display-to-file (format "(part 1\n (id ~a))\n" id) manifest))     ; as New Command writes it
  (check-equal? (run! (open-file! (build-path at "main.rkt")) 'load-this-part) 'done)
  (until "the question" asking-window)
  (click! (find (asking-window) #:role 'button #:name "Allow and Turn On"))
  (until (format "~a to be on" id) (lambda () (ormap (lambda (o) (eq? (owner-id o) id)) (loaded-owners)))))
(define (needs id) (let-values ([(manifest _) (read-part-manifest (build-path (parts-folder) (symbol->string id)))]) (part-manifest-needs manifest)))
(define serial 0)
(define (note words from to #:ending [ending "txt"])
  (set! serial (add1 serial))
  (define view (open-file! (put! (format "n~a.~a" serial ending) words)))
  (update-view! view #:selection (selection-single from to))
  view)
;; The text after the command, with from and to selected.
(define (after command words from to)
  (define view (note words from to))
  (check-equal? (run! view command) 'done)
  (text-in view))

(test-case "commands on a text"
  (for-each load-it! '(quote-words insert-date double-line as-steps))
  (check-equal? (append-map needs '(quote-words insert-date double-line as-steps)) '())
  (check-equal? (after 'quote-words "dear jo" 5 7) "dear “jo”")
  (check-regexp-match #px"^on \\d{4}-\\d\\d-\\d\\d$" (after 'insert-date "on " 3 3))
  (check-equal? (after 'double-line "one\ntwo\nthree" 5 5) "one\ntwo\ntwo\nthree")
  (check-equal? (after 'double-line "one\ntwo" 7 7) "one\ntwo\ntwo")
  (check-equal? (after 'as-steps "tea\ncup\nbag" 0 7) "1. tea\n2. cup\nbag"))

(test-case "a command that tells something"
  (load-it! 'say-count)
  (after 'say-count "one two three" 0 7)
  (until "it to be told" (lambda () (member "2 words" (messages)))))

(test-case "saving and pasting, gone round"
  (for-each load-it! '(trim-on-save plain-paste))
  (check-equal? (needs 'trim-on-save) '((documents change)))
  (check-equal? (needs 'plain-paste) '((wrap (command paste-text))))
  (define view (note "" 0 0))
  (type! view "one  \ntwo\t")
  (check-equal? (run! view 'save) 'done)
  (check-equal? (text-in view) "one\ntwo")
  (until "it to be saved" (lambda () (not (unsaved? view))))
  (check-equal? (file->string (file (format "n~a.txt" serial))) "one\ntwo")
  (check-equal? (run! view 'undo) 'done)
  (check-equal? (text-in view) "one  \ntwo\t" "it is a step of its own")
  (check-equal? (run! view 'redo) 'done)
  (define d (call-service 'documents 'hand (document-record-ref (view-record (current-workspace) view)) '(read commit-one)))
  (check-equal? (run! view 'paste-text d 0 0 "a\u00A0b ") 'done)
  (check-equal? (text-in view) "a b one\ntwo"))

(test-case "a key for a command that is there"
  (load-it! 'undo-key)
  (check-equal? (needs 'undo-key) '((call (command undo))))
  (check-equal? (map (lambda (e) (invocation-template-command (entry-value e))) (registry-entries 'key-binding (key-chord "Mod+Alt+Shift+U"))) '(undo)))

(test-case "a look, and a function of Rackmac's own part gone round"
  (define view (note "a TODO here" 0 0))
  (load-it! 'mark-todo)
  (define (marked) (for*/list ([s (in-list (decorations-for (view-record (current-workspace) view) (current-workspace) view))] [d (in-list (decoration-set->list s))]) (list (decoration-from d) (decoration-to d))))
  (check-equal? (needs 'mark-todo) '((documents read)))
  (until "the mark" (lambda () (member '(2 6) (marked))))
  (type! view "TODO ")
  (until "both" (lambda () (and (member '(0 4) (marked)) (member '(7 11) (marked)))))
  (withdraw! 'mark-todo)
  (until "none" (lambda () (null? (marked))))
  (load-it! 'short-outline)
  (check-equal? (needs 'short-outline) '((wrap (function "markdown/look.rkt/look-headings"))))
  (define long (note "# One\n\n## Two\n\n### Three\n" 0 0 #:ending "md"))
  (define (titles) (map outline-entry-title (headings-in (current-workspace) long)))
  (until "the headings" (lambda () (pair? (titles))))
  (check-equal? (titles) '("One" "Two"))
  (withdraw! 'short-outline)
  (check-equal? (titles) '("One" "Two" "Three")))
