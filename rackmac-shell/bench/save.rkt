#lang racket/base
;; What opening and saving a file cost, without a window on the screen, in a folder of its own that is deleted afterwards:
;;   RALLY_HOST=headless HOME=$(mktemp -d) racket rackmac-shell/bench/save.rkt
;; "As before" is Rally's write-file!, which saved until 2026-12-24: no part, no flush to the disk, and nothing looked at afterwards.
;; Whatever the kernel reported goes to the terminal. It stops with an error when the shipped parts did not do the work.
(require racket/file racket/list
         (only-in "../../rally/main.rkt" document-save! document-set-ref keep-settings! write-file!)
         (only-in "../../rally/rally-platform/rally/platform/paths.rkt" app-dirs-data app-paths)
         (only-in "../../rally/test.rkt" current-host-loop)
         "../../rackmac-kernel/main.rkt" "../files.rkt" "../flush.rkt" "../settings.rkt" "../start.rkt" (only-in "../host.rkt") (only-in "../kinds/markdown.rkt"))
(unless (equal? (getenv "RALLY_HOST") "headless") (error 'save "set RALLY_HOST=headless: this opens no window on the screen"))
(void (current-host-loop 'stepped))

(define home (find-system-path 'home-dir))
(unless (regexp-match? (regexp-quote (path->string home)) (path->string (app-dirs-data (app-paths application-name))))
  (error 'save "Rackmac's folder is not in HOME, so this would use the person's own"))
(when (directory-exists? (build-path home "Documents")) (error 'save "set HOME to an empty folder: ~a is somebody's" home))
(keep-settings! application-name)
(make-directory* (build-path home "k" "parts"))
(void (start-parts! #:file (build-path home "k" "kernel.rktd") #:kept-in (build-path home "k" "parts")))
(load-settings!)
(for ([name (in-list '(files session))])
  (unless (registry-lookup 'service name) (error 'save "the part for ~a did not load: ~s" name (map report-message (recent-reports 9)))))

(define times 41)
(define (measure thunk)
  (define all
    (sort (for/list ([_ (in-range times)])
            (define start (current-inexact-milliseconds))
            (thunk)
            (- (current-inexact-milliseconds) start))
          <))
  (list (list-ref all (quotient times 2)) (last all)))
(define (row name thunk)
  (define ms (measure thunk))
  (printf "  ~a ~a\n" (string-append name (make-string (- 36 (string-length name)) #\space))
          (for/list ([x (in-list ms)]) (/ (round (* 100.0 x)) 100.0))))

(define folder (make-temporary-directory "rackmac-save-~a"))
(define (content n) (apply bytes-append (for/list ([i (in-range (quotient n 60))]) (string->bytes/utf-8 (format "~a. A line of a note, with **bold** and [a link](x.md) in it.\n" (+ 1000 i))))))
(for ([(name size) (in-parallel '("a note" "200 pages") '(6000 600000))])
  (define path (build-path folder (string-append name ".md")))
  (define bytes (content size))
  (display-to-file bytes path)
  (printf "~a, ~a bytes: median and slowest of ~a, ms\n" name (bytes-length bytes) times)
  (define view (or (open-file! path) (error 'save "~a was not opened" path)))
  (define d (document-set-ref files view))
  ;; First, since Save asks once another has written the file. Each puts a new file in the place of the old.
  (define (saved!)
    (define before (file-or-directory-identity path))
    (document-save! d)
    (when (= before (file-or-directory-identity path)) (error 'save "Save did not write ~a" path)))
  (row "Save, with all it does" saved!)
  (row "saved as before" (lambda () (write-file! path (lambda (out) (write-bytes bytes out)))))
  (row "written whole and flushed" (lambda () (write-whole-file! path bytes)))
  (row "the service alone, open" (lambda ()
                                   (define g (make-grant (list 'file (path->string path) 'read)))
                                   (call-service 'files 'open g)
                                   (revoke-grant! g)))
  (unless (equal? (file->bytes path) bytes) (error 'save "~a does not have what was saved" path)))
(define flushed (build-path folder "f"))
(call-with-output-file flushed
  (lambda (out) (row "one flush alone" (lambda () (write-bytes #"x" out) (flush-to-disk! out)))))

(delete-directory/files folder)
(for ([r (in-list (recent-reports 50))]) (eprintf "  ~a ~a: ~a\n" (report-level r) (report-subject r) (report-message r)))
(exit 0)
