#lang racket/base
;; A run of Rackmac for a test to kill, with the folders of the person that RACKMAC_TEST_PERSON names. It does what its first argument
;; says to the files that follow, writes a line of data to its output when it has come so far, and then waits to be killed; it ends by
;; itself when its input is closed.
(module+ main
  (require "../support.rkt" racket/file racket/list racket/port
           (only-in "../../../rally/main.rkt" document-kept document-path document-save! offer-recovery! recoveries signal-peek)
           (only-in "../../../rally/rally-platform/rally/platform/paths.rkt" app-dirs-config app-dirs-data)
           "../../../rackmac-kernel/main.rkt" "../../files.rkt" "../../launch.rkt" "../../parts.rkt" "../../window.rkt" "../../workspace.rkt")
  (define arguments (vector->list (current-command-line-arguments)))
  (define-values (in out) (values (current-input-port) (current-output-port)))   ; a part that saves has others
  (define (ready! [what 'ready])
    (writeln what out)
    (flush-output out)
    (sync (read-line-evt in))
    (exit 0))
  (define (edit! path [change! (lambda (view) (type! view "new and "))])
    (define view (open-file! path))
    (change! view)
    (until "a recovery copy" (lambda () (signal-peek (document-kept (file-of view)))))
    view)
  ;; Saves until the disk is asked to keep what the predicate is true of: the content, or the folder once the file is in its place.
  (define (save-until! at? path)
    (define view (edit! path))
    (void (register! 'host-door 'flush-to-disk (lambda (what) (when (at? what) (ready!)))))
    (document-save! (file-of view)))
  (define (file-names) (sort (for/list ([view (in-list (open-views))]) (path->string (signal-peek (document-path (file-of view))))) string<?))

  (case (first arguments)
    [("edit") (start-shell!) (for-each edit! (rest arguments)) (ready!)]
    [("turn") (start-shell!) (edit! (second arguments) (lambda (view) (run! view 'turn-picture-right))) (ready!)]     ; a picture
    [("save-content") (start-shell!) (save-until! output-port? (second arguments))]
    [("save-folder") (start-shell!) (save-until! path? (second arguments))]
    ;; the folder of a part that provides the documents, and a file
    [("trial")
     (start-shell!)
     (void (edit! (third arguments)))
     (void (load-approved! (string->path (second arguments))))
     (choose-provider! 'documents 'other-documents)
     (until "the copy from before" (lambda () (= (length (copies)) 2)))
     (ready!)]
    ;; as Rackmac itself starts: ends in the middle of it, or once the window is there and the session is on the disk
    [("half-started") (void (start! #:safe? #f)) (for-each edit! (rest arguments)) (ready!)]
    [("session")
     (void (start! #:safe? #f))
     (started! (open-shell!))
     (for-each open-file! (rest arguments))
     (define settings (build-path (app-dirs-config (folders)) "settings.rktd"))
     (until "the session on the disk"
            (lambda ()
              (and (not (file-exists? (build-path (app-dirs-data (folders)) "starting"))) (file-exists? settings)
                   (let ([kept (file->string settings)])
                     ;; the session is the only setting with places in it; the recent files are bytes
                     (for/and ([name (in-list (rest arguments))]) (regexp-match? (regexp-quote (format "~s" name)) (regexp-replace* #rx"#\"[^\"]*\"" kept "")))))))
     (ready!)]
    ;; starts again, and says whether in safe mode, which files are open, and what is recovered
    [("again")
     (void (start! #:safe? #f))
     (define back (file-names))
     (answering "Recover" (offer-recovery! application-name recover-file!))
     (ready! (list (safe-mode?) back (map text-in (filter unsaved? (open-views)))))]))
