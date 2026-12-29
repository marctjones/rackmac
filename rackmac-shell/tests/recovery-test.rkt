#lang racket/base
;; What a crash leaves of unsaved work (recovery.rkt, launch.rkt, rackmac #945): a copy that the next start offers, which is there
;; until the file has the work, and is deleted when it is old or the person says so.
(require "isolated.rkt" "support.rkt" rackunit racket/file racket/list racket/runtime-path
         (only-in "../../rally/rally/main.rkt" signal-peek)
         (only-in "../../rally/rally/documents.rkt" document-kept document-not-kept document-path document-save! offer-recovery! recoveries)
         (only-in "../../rally/rally/platform/paths.rkt" app-dirs-data app-paths)
         (only-in "../../rally/rally/test.rkt" click! find-all)
         "../../rackmac-kernel/main.rkt" "../files.rkt" "../parts.rkt" "../program.rkt" "../recovery.rkt" "../settings.rkt" "../window.rkt")

(start-shell!)
(define shell (open-shell!))
(turns)
(define (path-of view) (signal-peek (document-path (file-of view))))
(define (recover!) (answering "Recover" (offer-recovery! application-name recover-file!)))
(define had-changes "had changes that were not saved")
(define (kept! view) (until "a recovery copy" (lambda () (signal-peek (document-kept (file-of view))))))

;; Rackmac's own part for the documents under another name: somebody's part that does it well.
(define-runtime-path documents-part "../../rackmac-parts/documents")
(define other-documents (build-path test-temp-dir "other-documents"))
(copy-directory/files documents-part other-documents)
(write-to-file '(part 1 (id other-documents) (provides (service documents))) (build-path other-documents "part.rktd") #:exists 'truncate)

;; ---- a run that was killed --------------------------------------------------------------------------

(test-case "work that was not saved when Rackmac was killed is offered at the next start, unsaved and with its file"
  (define path (put! "killed.txt" "old"))
  (run-until-ready person "edit" (path->string path))
  (check-equal? (file->string path) "old")
  (recover!)
  (check-equal? (length asked) 1)
  (check-regexp-match (string-append "killed.txt.*" had-changes) (first asked))
  (check-equal? (length (open-views)) 1)
  (define view (first (open-views)))
  (check-equal? (list (text-in view) (path-of view) (unsaved? view)) (list "new and old" path #t))
  (document-save! (file-of view))
  (check-equal? (file->string path) "new and old")
  (check-equal? (copies) '() "and the copy is gone once the file has the work")
  (close-all!))

(test-case "so is what was typed while a command held everything up, and is in no document yet"
  (define path (put! "held.txt" "old"))
  (run-until-ready person "held" (path->string path))
  (check-equal? (file->string path) "old")
  (recover!)
  (check-equal? (map text-in (open-views)) '("new and old"))
  (close-all!))

(test-case "recovered work comes in the tab its file has"
  (define path (put! "tab.txt" "old"))
  (run-until-ready person "edit" (path->string path))
  (define view (open-file! path))
  (recover!)
  (check-equal? (open-views) (list view))
  (check-equal? (list (text-in view) (unsaved? view)) '("new and old" #t))
  (close-all!))

(test-case "recovered work does not take the place of other unsaved work in the same file"
  (define path (put! "twice.txt" "old"))
  (run-until-ready person "edit" (path->string path))
  (define view (open-file! path))
  (type! view "later and ")
  (recover!)
  (check-equal? (sort (map text-in (open-views)) string<?) '("later and old" "new and old"))
  (close-all!))

(test-case "several documents are recovered together"
  (define paths (for/list ([name '("one.txt" "two.txt")]) (put! name name)))
  (apply run-until-ready person "edit" (map path->string paths))
  (recover!)
  (check-equal? (length asked) 1 "one question for all")
  (check-equal? (sort (map text-in (open-views)) string<?) '("new and one.txt" "new and two.txt"))
  (close-all!))

(test-case "killed while the disk takes what is saved: the file is the old one, and the copy is there"
  (define path (put! "during.txt" "old"))
  (run-until-ready person "save-content" (path->string path))
  (check-equal? (file->string path) "old")
  (recover!)
  (check-equal? (map text-in (open-views)) '("new and old"))
  (close-all!))

(test-case "killed once the new file is in its place: the file is the new one, and the copy is still there"
  (define path (put! "placed.txt" "old"))
  (run-until-ready person "save-folder" (path->string path))
  (check-equal? (file->string path) "new and old")
  (check-equal? (copies) '("new and old"))
  (answering "Discard" (offer-recovery! application-name recover-file!))
  (check-equal? (copies) '()))

(test-case "killed while another part's documents are on trial: the work is offered as it was before"
  (define path (put! "trial.txt" "old"))
  (run-until-ready person "trial" (path->string other-documents) (path->string path))
  (check-equal? (file->string path) "old")
  (recover!)
  (check-equal? (map text-in (open-views)) '("new and old" "new and old"))
  (close-all!))

(test-case "after a start that did not finish Rackmac is in safe mode, and the work is recovered there too"
  (define somebody (build-path test-temp-dir "half"))
  (define path (put! "half.txt" "old"))
  (run-until-ready somebody "half-started" (path->string path))
  (define again (run-until-ready somebody "again"))
  (check-equal? (list (first again) (third again)) '(#t ("new and old"))))

;; ---- when the copy goes -----------------------------------------------------------------------------

(test-case "the copy is there until the file has the work, also when the part that saves does nothing"
  (define view (open-file! (put! "nothing-saved.txt" "old")))
  (type! view "new and ")
  (kept! view)
  ;; Rackmac writes the file itself after the part, and the disk is asked to keep it then.
  (define at-the-write #f)
  (define door (register! 'host-door 'flush-to-disk (lambda (what) (when (output-port? what) (set! at-the-write (copies))))))
  (with-provider 'files 'saves-nothing '(#:open (lambda (file) (file-read file)) #:save (lambda (file content) (void)))
    (lambda () (document-save! (file-of view))))
  (unregister! door)
  (check-equal? at-the-write '("new and old"))
  (check-equal? (file->string (file "nothing-saved.txt")) "new and old")
  (check-equal? (copies) '())
  (close-all!))

;; ---- copies that nobody recovers ----------------------------------------------------------------------

;; A copy as a run that ended left it so many days ago (rally/platform/recovery.rkt).
(define (leave-copy! text days)
  (define at (build-path (app-dirs-data (app-paths application-name)) "Recovery" (format "left-~a" text)))
  (make-directory* at)
  (display-to-file text (build-path at "copy.txt"))
  (write-to-file (list #"copy.txt" #f #f (- (current-seconds) (* days 24 60 60))) (build-path at "about.rktd")))
(define (sorted-copies) (sort (copies) string<?))

(test-case "copies older than the setting go at the start, and others stay"
  (for ([days '(1 6 8 40)]) (leave-copy! (format "~a days" days) days))
  (set-setting! 'files.keep-recovered-days 7)
  (discard-old-copies!)
  (check-equal? (sorted-copies) '("1 days" "6 days"))
  (reset-settings! '(files.keep-recovered-days))
  (leave-copy! "29 days" 29) (leave-copy! "31 days" 31)
  (discard-old-copies!)
  (check-equal? (sorted-copies) '("1 days" "29 days" "6 days") "thirty days when nobody chose"))

(define clear! (third (settings-item-control (entry-value (registry-lookup 'settings-item 'files.clear-recovery)))))
(test-case "Clear deletes the copies only after a yes, and none of a document that is open"
  (define view (open-file! (put! "open.txt" "old")))
  (type! view "new and ")
  (kept! view)
  (answering "Cancel" (clear! shell))
  (check-equal? asked '("Delete 3 recovery copies?"))
  (check-equal? (length (copies)) 4)
  (answering "Delete" (clear! shell))
  (check-equal? (copies) '("new and old"))
  (answering "OK" (clear! shell))
  (check-equal? asked '("There are no recovery copies."))
  (close-all!))

;; ---- when there can be no copy --------------------------------------------------------------------------

(define (warnings) (find-all shell #:name #rx"No recovery copy"))
(define (warned-of? name) (pair? (find-all shell #:name (regexp (string-append "No recovery copy of .*" (regexp-quote name))))))
(test-case "while no copy of unsaved work can be made the window says so, of one document after the other, until each is saved or has one"
  ;; a file where the folder of the copies would be, which stops root too
  (define recovery (build-path (app-dirs-data (app-paths application-name)) "Recovery"))
  (delete-directory/files recovery #:must-exist? #f)
  (call-with-output-file recovery void)
  (define views (for/list ([name '("first.txt" "second.txt")]) (open-file! (put! name "old"))))
  (check-equal? (warnings) '())
  (for ([view (in-list views)]) (type! view "new and "))
  (until "both to have no copy" (lambda () (for/and ([view (in-list views)]) (signal-peek (document-not-kept (file-of view))))))
  (turns)
  (check-true (warned-of? "first.txt"))
  (document-save! (file-of (first views)))
  (turns)
  (check-false (warned-of? "first.txt"))
  (check-true (warned-of? "second.txt"))
  (delete-file recovery)
  (kept! (second views))
  (turns)
  (check-equal? (warnings) '())
  (close-all!))

(test-case "Save in that warning saves the document it names"
  (define recovery (build-path (app-dirs-data (app-paths application-name)) "Recovery"))
  (delete-directory/files recovery #:must-exist? #f)
  (call-with-output-file recovery void)
  (define view (open-file! (put! "from-the-bar.txt" "old")))
  (type! view "new and ")
  (until "the warning" (lambda () (warned-of? "from-the-bar.txt")))
  (click! (last (find-all shell #:role 'button #:name "Save")))     ; the toolbar's comes before it
  (turns)
  (check-equal? (file->string (file "from-the-bar.txt")) "new and old")
  (check-equal? (warnings) '())
  (delete-file recovery)
  (close-all!))

;; ---- copies from before a part's documents ----------------------------------------------------------------

(define (with-documents-on-trial thunk)
  (define view (open-file! (put! "unsaved.txt" "old")))
  (define _saved (open-file! (put! "saved.txt" "nothing to lose")))
  (type! view "new and ")
  (kept! view)
  (define p (load-approved! other-documents))
  (choose-provider! 'documents 'other-documents)
  (check-equal? (copies) '("new and old" "new and old") "Rally's own, and one of the unsaved document as it was")
  (thunk view)
  (turns)
  (check-equal? (copies) '("new and old") "the one from before is gone, and Rally's stays")
  (check-equal? (list (text-in view) (unsaved? view)) '("new and old" #t))
  (choose-provider! 'documents #f)
  (close-all!)
  (end-part! p))

(test-case "the copies from before a part's documents go when the person goes back"
  (with-documents-on-trial (lambda (_view) (check-equal? (go-back! 'documents) '()))))
(test-case "the copies from before a part's documents go when the person keeps the part"
  (with-documents-on-trial (lambda (_view) (keep-choice! 'documents))))

(test-case "another run is started by Racket, or by the packaged application's own program"
  (define-values (racket main) (apply values (program-and-arguments)))
  (check-true (and (file-exists? racket) (file-exists? main)))
  (define application (build-path test-temp-dir "Rackmac"))
  (run-by! application '("--racket"))
  (check-equal? (program-and-arguments) (list application))
  (check-equal? (packaged-racket) (list application "--racket")))
