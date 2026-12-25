#lang racket/base
;; The Notes panel's folders (rackmac #974, #976): what is listed, and making, renaming and deleting a note. A note that is open keeps what the
;; person did in it, nothing outside the added folders is touched, and nothing is deleted unasked.
;; A trash that takes what it is given, and changes that the test tells of. A module of its own, since it has to stand in for the system before
;; the kernel loads (isolated.rkt).
(module stand-in racket/base
  (require "isolated.rkt" racket/file
           (only-in "../../rally/rally/platform/files.rkt" current-files-backend make-files-backend))
  (provide trash-works? trashed tell-of-changes!)
  (define trash-works? (box #t))
  (define trashed (box '()))
  (define watched (make-hash))   ; folder -> what the system tells of its changes
  (define (tell-of-changes! folder changes) ((hash-ref watched folder) changes))     ; what another program changed in it
  (current-files-backend
   (make-files-backend #:name 'test
                       #:trash! (lambda (p)
                                  (unless (unbox trash-works?) (error "there is no trash here"))
                                  (set-box! trashed (cons (file->string p) (unbox trashed)))
                                  (delete-file p))
                       #:reveal! void #:open-file void #:open-url void #:cloud-only? (lambda (_) #f)
                       #:watch (lambda (folder deliver!) (hash-set! watched folder deliver!) void))))

(require "isolated.rkt" 'stand-in "support.rkt" rackunit racket/file racket/list racket/path racket/string
         (only-in "../../rally/rally/platform/files.rkt" file-change)
         "../../rackmac-kernel/main.rkt" "../file-names.rkt" "../files.rkt" "../folders.rkt" (except-in "../entries.rkt" panel) "../panel.rkt" "../workspace.rkt")

(start-shell!)
(define notes (build-path folder "Notes"))
(define (note . steps) (apply build-path notes steps))
(define (write! path words) (make-parent-directory* path) (call-with-output-file path #:exists 'truncate (lambda (out) (write-string words out))) path)
(void (write! (note "one.md") "One") (write! (note "two.md") "Two") (write! (note "Old" "three.md") "Three"))
(define outside (write! (build-path folder "outside.md") "Outside"))

;; ---- the panel ------------------------------------------------------------------------------------------

(define (rows) ((panel-content (panel-named 'folders)) (make-context (current-workspace) #:source 'menu)))
(define (all items) (append-map (lambda (i) (cons i (all (panel-item-children i)))) items))
(define (row name) (for/first ([i (in-list (all (rows)))] #:when (equal? (panel-item-cells i) (list name))) i))
(define (listed? . names) (andmap row names))
(define (on name) (chosen-subject (list (presented (panel-item-value (row name)) (address 'workspace '(folders)) 0 #f))))
(define (warned? rx) (ormap (lambda (m) (regexp-match? rx m)) (messages)))

(void (choosing notes (run! #f 'add-notes-folder)))
(void (until "the notes" (lambda () (listed? "one.md" "two.md" "Old" "three.md"))))

(test-case "a note opens from its row in a tab, and once; it is the row that is marked"
  (define (open!) (run! #f 'open-note #:subject (on "one.md")) (turns))
  (open!)
  (define view (view-of-file (note "one.md")))
  (check-true (and view #t))
  (void (open-file! (note "two.md")))
  (open!)
  (check-equal? (length (open-views)) 2)
  (check-equal? (active-view (current-workspace)) view)
  (define marked ((panel-current (panel-named 'folders)) (make-context (current-workspace) #:view view)))
  (check-equal? marked (panel-item-value (row "one.md")))
  (close-all!))

(test-case "a folder taken off the list leaves the disk as it is, ends what its grants gave, and can be added again"
  (define was (panel-item-value (row "one.md")))
  (check-equal? (run! #f 'remove-notes-folder #:subject (on "Notes")) 'done)
  (until "the list to be empty" (lambda () (null? (rows))))
  (check-true (file-exists? (note "one.md")))
  (check-false (grant-live? was))
  (choosing notes (run! #f 'add-notes-folder))
  (until "the notes" (lambda () (listed? "one.md" "two.md" "Old" "three.md"))))

(test-case "a folder that is gone says so, and the others are listed"
  (define gone (build-path folder "Gone"))
  (write! (build-path gone "a.md") "A")
  (choosing gone (run! #f 'add-notes-folder))
  (until "it" (lambda () (listed? "a.md" "one.md")))
  (delete-directory/files gone)
  (run! #f 'refresh-notes)
  (until "it to be told" (lambda () (listed? "Gone (cannot be read)" "one.md")))
  (run! #f 'remove-notes-folder #:subject (on "Gone (cannot be read)"))
  (until "it to go" (lambda () (not (row "Gone (cannot be read)")))))

(define (new! where name) (run! #f 'new-note #:subject (on where) '#:subject name))
(define (rename! what name) (run! #f 'rename-note #:subject (on what) '#:subject name))
(define (delete! what answer) (answering answer (run! #f 'delete-note #:subject (on what))))

(test-case "a new note is made in the folder that is chosen, opens, and is listed"
  (check-equal? (new! "Old" "Call with Jo") 'done)
  (until "the note" (lambda () (listed? "Call with Jo.md")))
  (check-true (file-exists? (note "Old" "Call with Jo.md")))
  (check-true (and (view-of-file (note "Old" "Call with Jo.md")) #t))
  (close-all!))

(test-case "a name that is taken, or that a system does not allow, changes nothing"
  (define before (sort (map path->string (find-files file-exists? notes)) string<?))
  (for ([name '("two" "TWO.MD.md/" "a:b" "" "   " ".hidden" "con" "what?")])
    (check-exn exn:fail:user? (lambda () (rename! "one.md" name)) name)
    (check-exn exn:fail:user? (lambda () (new! "Notes" name)) name)
    (turns))
  (check-equal? (sort (map path->string (find-files file-exists? notes)) string<?) before)
  (check-equal? (file->string (note "two.md")) "Two"))

(test-case "names that every system allows, and no other"
  (for ([name '("Call with Jo.md" "2026-12-24.md" "Zürich.md" "v1.2.md" "console.md" "a'b.md")]) (check-false (problem-with-name name) name))
  (for ([name (list "" " " "a/b" "a\\b" "a:b" "a*b" "a?b" "a\"b" "a<b" "a>b" "a|b" "a\nb" ".a" "a." "a " "CON" "con.md" "Lpt1.txt" (make-string 256 #\a))])
    (check-pred string? (problem-with-name name) name)))

(test-case "an open note that is renamed keeps its tab, its unsaved text and its Undo, and is saved under the new name"
  (define view (open-file! (note "one.md")))
  (type! view "Still ")
  (check-equal? (rename! "one.md" "first") 'done)
  (until "the new name" (lambda () (and (listed? "first.md") (not (row "one.md")))))
  (check-equal? (open-views) (list view))
  (define named "---\naliases:\n  - one\n---\nStill One")      ; it remembers its old name (#767)
  (check-equal? (text-in view) named)
  (check-true (unsaved? view))
  (check-equal? (document-record-source (view-record (current-workspace) view)) (simple-form-path (note "first.md")))
  (check-equal? (file->string (note "first.md")) "One" "renaming saves nothing")
  (until "a recovery copy" (lambda () (member named (copies))))
  (check-equal? (run! view 'undo) 'done)
  (check-equal? (text-in view) "Still One")
  (check-equal? (run! view 'undo) 'done)
  (check-equal? (text-in view) "One")
  (check-false (file-exists? (note "one.md")))
  (close-all!))

(test-case "a note that is open and saved is still saved after it was renamed"
  (define view (open-file! (note "first.md")))
  (check-equal? (rename! "first.md" "one") 'done)
  (until "the new name" (lambda () (listed? "one.md")))
  (until "it to be saved" (lambda () (not (unsaved? view))))
  (check-equal? (file->string (note "one.md")) (text-in view))
  (check-equal? (document-record-source (view-record (current-workspace) view)) (simple-form-path (note "one.md")))
  (close-all!))

(test-case "Delete asks, and Cancel leaves the note"
  (delete! "two.md" "Cancel")
  (check-equal? (length asked) 1)
  (check-true (file-exists? (note "two.md")))
  (check-equal? (unbox trashed) '()))

(test-case "a deleted note goes to the trash, and its tab closes without asking again"
  (define view (open-file! (note "two.md")))
  (type! view "Unsaved ")
  (delete! "two.md" "Delete")
  (until "it to go" (lambda () (not (row "two.md"))))
  (check-equal? asked '("Delete \u201Ctwo.md\u201D?"))
  (check-equal? (unbox trashed) '("Two"))
  (check-equal? (open-views) '())
  (check-false (member "Unsaved Two" (copies))))

(test-case "where there is no trash it asks again before it deletes for good"
  (set-box! trash-works? #f)
  (write! (note "four.md") "Four")
  (run! #f 'refresh-notes)
  (until "the note" (lambda () (listed? "four.md")))
  (delete! "four.md" "Cancel")
  (check-true (file-exists? (note "four.md")))
  (delete! "four.md" "Delete")
  (until "it to go" (lambda () (not (row "four.md"))))
  (check-equal? (length asked) 2)
  (check-regexp-match #rx"for good" (first asked))
  (set-box! trash-works? #t))

(test-case "no note outside the added folders is renamed or deleted, whatever a command is given"
  (define g (make-grant (list 'file (path->string (simple-form-path outside)) 'read-write)))
  (define it (chosen-subject (list (presented g (address 'workspace '(folders)) 0 #f))))
  (run! #f 'rename-note #:subject it '#:subject "inside")
  (answering "Delete" (run! #f 'delete-note #:subject it))
  (check-equal? (file->string outside) "Outside")
  (check-true (warned? #rx"in none of your folders")))

(test-case "what another program adds or deletes shows without Refresh"
  (define p (simple-form-path (write! (note "five.md") "Five")))
  (tell-of-changes! notes (list (file-change 'added p 'file)))
  (until "the new one" (lambda () (listed? "five.md")))
  (sleep 0.3)   ; what is added and removed within a tenth of a second is told as nothing
  (delete-file p)
  (tell-of-changes! notes (list (file-change 'removed p 'file)))
  (until "it to go" (lambda () (not (row "five.md")))))

(test-case "what the part is given for a folder, and gives on, only reads, and only there"
  (for ([i (in-list (all (rows)))])
    (define asked (grant-request (panel-item-value i)))
    (check-eq? (third asked) 'read)
    (check-true (string-prefix? (second asked) (path->string (simple-form-path notes))) (second asked))))

(test-case "the folders are there again after a restart"
  (define somebody (build-path test-temp-dir "with-notes"))
  (run-until-ready somebody "add-notes" (path->string notes))
  (check-equal? (run-until-ready somebody "notes") (append* (map panel-item-cells (all (rows))))))
