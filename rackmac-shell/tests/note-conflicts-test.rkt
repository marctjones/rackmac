#lang racket/base
;; The copies that sync programs leave on a conflict, found and merged (rackmac #768).
;; A trash and a system that tells of changes, which stand in for the computer's.
(module stand-in racket/base
  (require "isolated.rkt" racket/file (only-in "../../rally/rally/platform/files.rkt" current-files-backend make-files-backend))
  (provide trashed)
  (define trashed (box '()))
  (current-files-backend
   (make-files-backend #:name 'test #:trash! (lambda (p) (set-box! trashed (cons (file->string p) (unbox trashed))) (delete-file p))
                       #:reveal! void #:open-file void #:open-url void #:cloud-only? (lambda (_) #f) #:watch (lambda (_folder _deliver!) void))))

(require "isolated.rkt" 'stand-in "support.rkt" rackunit racket/file racket/list racket/string
         (only-in "../../rally/rally/main.rkt" signal-peek) (only-in "../../rally/rally/test.rkt" click! find)
         "../files.rkt" "../note-conflicts.rkt" "../version-store.rkt" "../versions.rkt" "../workspace.rkt" (only-in "../folders.rkt") "../../rackmac-kernel/main.rkt")
(define notes (build-path test-temp-dir "Synced"))
(make-directory* notes)
(define (write! name text) (call-with-output-file (build-path notes name) #:exists 'truncate (lambda (o) (write-string text o))) (build-path notes name))
(define (now name) (file->string (build-path notes name)))
(define (there? name) (file-exists? (build-path notes name)))
(define log-a "# Activity\n\n- 2027-01-08 09:00 DONE [[Lease]] Call\n")
(define log-b "# Activity\n\n- 2027-01-08 09:00 DONE [[Lease]] Call\n- 2027-01-08 10:00 DONE [[Trip]] Pack\n")
(define copy "Lease-DESKTOP-4F7A.md")
(define start "# Lease\n- [ ] Call\n- [ ] Sign\n")
(define ours "# Lease\n- [x] Call\n- [ ] Sign\n")
(define theirs "# Lease\n- [ ] Call\n- [ ] Sign\n- [ ] Pay\n")
(define lease (write! "Lease.md" ours))
(void (write! copy theirs))
(void (write! "Activity.md" log-a))
(void (write! "Activity (Jane's conflicted copy 2027-01-08).md" log-b))
(void (write! "Week.md" "one\n"))
(void (write! "Week 2.md" "something else\n"))

(start-shell!)
(void (keep-version! kept-versions lease (string->bytes/utf-8 start) #:time 1000))
(void (keep-version! kept-versions lease (string->bytes/utf-8 ours) #:time 2000))
(void (choosing notes (run! #f 'add-notes-folder)))
(define (waiting) (map (lambda (p) (path->string (let-values ([(_b n _d) (split-path (second p))]) n))) (signal-peek conflicts-signal)))

(test-case "a log becomes one by itself, with every line; of a note the person is told, and an ordinary name is left alone"
  (until "the note to be found" (lambda () (equal? (waiting) (list copy))))
  (until "one log" (lambda () (not (there? "Activity (Jane's conflicted copy 2027-01-08).md"))))
  (check-equal? (now "Activity.md") log-b)
  (check-equal? (unbox trashed) (list log-b))
  (check-equal? (list (now "Lease.md") (now copy) (now "Week.md") (now "Week 2.md")) (list ours theirs "one\n" "something else\n"))
  (check-equal? (length (filter (lambda (m) (string-contains? m "changed in two places")) (messages))) 1))
(define (merge-window!) (run! #f 'merge-copies) (until "the window" merging-window))
(test-case "Cancel changes nothing"
  (click! (find (merge-window!) #:role 'button #:name "Cancel")) (turns)
  (check-false (merging-window))
  (check-equal? (list (now "Lease.md") (now copy)) (list ours theirs)))
(test-case "a copy that changed meanwhile is not merged and not deleted"
  (define w (merge-window!))
  (write! copy (string-append theirs "- [ ] More\n"))
  (click! (find w #:role 'button #:name "Merge")) (turns)
  (check-equal? (list (now "Lease.md") (now copy)) (list ours (string-append theirs "- [ ] More\n")))
  (void (write! copy theirs)))
(test-case "what is suggested keeps what each side did, and an open note takes it as a step of Undo"
  (define view (open-file! lease))
  (turns)
  (click! (find (merge-window!) #:role 'button #:name "Merge"))
  (define one "# Lease\n- [x] Call\n- [ ] Sign\n- [ ] Pay\n")
  (until "one note" (lambda () (and (not (there? copy)) (equal? (now "Lease.md") one))))
  (check-equal? (text-in view) one)
  (check-equal? (first (unbox trashed)) theirs)
  (until "none to wait" (lambda () (null? (waiting))))
  (run! view 'undo) (turns)
  (check-equal? (text-in view) ours)
  (close-all!))
