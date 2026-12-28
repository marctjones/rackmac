#lang racket/base
;; Writing a file whole (private/whole-file.rkt, rackmac #944): whatever happens it is the old one or the new one, and nothing is
;; left beside it.
(require "../../rally/rally-tests/temp.rkt" rackcheck rackunit racket/file racket/path racket/runtime-path racket/system compiler/find-exe
         "../files.rkt" "../main.rkt")

(define folder (make-temporary-directory "whole-~a"))
(define path (build-path folder "note.txt"))
(define (put! content) (call-with-output-file path #:exists 'truncate (lambda (out) (write-bytes content out))) (void))
(define (names) (map path->string (directory-list folder)))
(define windows? (eq? (system-type) 'windows))
(define-syntax-rule (test-on-unix name body ...) (unless windows? (test-case name body ...)))   ; Windows has no such permissions, links or limits

;; The door, while thunk runs, is flush.
(define (with-flush flush thunk)
  (define id (register! 'host-door 'flush-to-disk flush))
  (dynamic-wind void thunk (lambda () (unregister! id))))
(define (full _) (raise (exn:fail:filesystem "the disk is full" (current-continuation-marks))))

(test-case "a file has exactly the bytes that were written, whatever it had before"
  (check-property
   (property ([before (gen:bytes)] [after (gen:bytes)])
     (put! before)
     (write-whole-file! path after)
     (check-equal? (file->bytes path) after)
     (check-equal? (names) '("note.txt")))))

(test-case "a file that was not there is made"
  (define new (build-path folder "new.txt"))
  (write-whole-file! new #"hello")
  (check-equal? (file->bytes new) #"hello")
  (delete-file new))

(test-case "a disk that does not take the content leaves the old file and nothing beside it"
  (put! #"old")
  (with-flush full (lambda () (check-exn #rx"the disk is full" (lambda () (write-whole-file! path #"new")))))
  (check-equal? (file->bytes path) #"old")
  (check-equal? (names) '("note.txt")))

(test-case "a disk that does not take the content of a new file leaves no file"
  (delete-file path)
  (with-flush full (lambda () (check-exn exn:fail? (lambda () (write-whole-file! path #"new")))))
  (check-equal? (names) '()))

(test-case "the content is flushed while the old file is still in its place, and the folder once the new one is"
  (put! #"old")
  (define there '())     ; what the file had at each flush
  (with-flush (lambda (what) (set! there (cons (cons (if (path? what) 'folder 'content) (file->bytes path)) there)))
    (lambda () (write-whole-file! path #"new")))
  (check-equal? (reverse there) '((content . #"old") (folder . #"new"))))

;; The system refuses a process to write a file longer than its limit, as a full disk does. The signal that it also sends is ignored.
(define-runtime-path write.rkt "child/write.rkt")
(define (write-limited blocks size)
  (system*/exit-code "/bin/sh" "-c" "trap '' XFSZ; ulimit -f \"$1\"; shift; exec \"$@\"" "sh"
                     (number->string blocks) (find-exe) write.rkt path (number->string size)))
(test-on-unix "a disk that fills up in the middle of the write leaves the old file and nothing beside it"
  (define size 300000)
  (for ([blocks '(0 1 9 100)])      ; of 512 or 1024 bytes, as the shell counts
    (put! #"old")
    (check-equal? (write-limited blocks size) 3 (format "~a blocks" blocks))
    (check-equal? (file->bytes path) #"old")
    (check-equal? (names) '("note.txt")))
  (check-equal? (write-limited 1000 size) 0 "it is written once there is room")
  (check-equal? (file-size path) size))

(test-on-unix "the permissions of a file stay"
  (put! #"old")
  (for ([bits '(#o600 #o640 #o755)])
    (file-or-directory-permissions path bits)
    (write-whole-file! path #"new")
    (check-equal? (file-or-directory-permissions path 'bits) bits)))

(test-on-unix "a file that is only for reading is refused and stays as it was"
  (put! #"old")
  (file-or-directory-permissions path #o400)
  (unless (memq 'write (file-or-directory-permissions path))     ; root may write it
    (check-exn #rx"may not be written" (lambda () (write-whole-file! path #"new")))
    (check-equal? (file->bytes path) #"old"))
  (file-or-directory-permissions path #o600))

(test-on-unix "a link stays one, and the file it leads to is written"
  (put! #"old")
  (define link (build-path folder "link.txt"))
  (make-file-or-directory-link (file-name-from-path path) link)
  (write-whole-file! link #"new")
  (check-true (link-exists? link))
  (check-equal? (file->bytes path) #"new")
  (delete-file link))

(test-on-unix "a link to nothing is refused, and nothing is made"
  (define link (build-path folder "nowhere.txt"))
  (make-file-or-directory-link "not-there.txt" link)
  (check-exn #rx"a link to something that is not there" (lambda () (write-whole-file! link #"new")))
  (check-false (file-exists? (build-path folder "not-there.txt")))
  (delete-file link))

;; ---- while other programs look at the file ------------------------------------------------------------------

(define-runtime-path watch.rkt "child/watch.rkt")
(define-runtime-path hold.rkt "child/hold.rkt")
;; Runs the program until it is ready, then thunk, and gives the last line that the program wrote.
(define (beside-program program arguments thunk)
  (define-values (its out in _err) (apply subprocess #f #f (current-error-port) program arguments))
  (check-equal? (read-line out 'any) "ready")
  (dynamic-wind void thunk (lambda () (close-output-port in)))
  (define said (read-line out 'any))
  (subprocess-wait its)
  (close-input-port out)
  said)

(test-case "there is a file at every moment while it is written again and again"
  (put! #"old")
  (define missing (beside-program (find-exe) (list watch.rkt path) (lambda () (for ([i 300]) (write-whole-file! path (string->bytes/utf-8 (number->string i)))))))
  (check-equal? missing "0")
  (check-equal? (file->bytes path) #"299")
  (check-equal? (names) '("note.txt")))

(test-case "a file that another program has open for a moment is written"
  (put! #"old")
  (beside-program (find-exe) (list hold.rkt path "0.5") (lambda () (write-whole-file! path #"new")))
  (check-equal? (file->bytes path) #"new")
  (check-equal? (names) '("note.txt")))

(when windows?
  (test-case "a file that another program has open, and lets others rename, is written after a while"
    (put! #"old")
    (beside-program (find-exe) (list hold.rkt path "5") (lambda () (write-whole-file! path #"new") (check-equal? (file->bytes path) #"new")))
    (check-equal? (names) '("note.txt")))
  (test-case "a file that another program does not let go of stays as it was, with nothing beside it"
    (put! #"old")
    (define its (format "$f = [IO.File]::Open('~a', 'Open', 'Read', 'Read'); 'ready'; Start-Sleep 6" path))
    (beside-program (find-executable-path "powershell.exe") (list "-NoProfile" "-Command" its)
                    (lambda ()
                      (check-exn #rx"Another program has the file open" (lambda () (write-whole-file! path #"new")))
                      (check-equal? (file->bytes path) #"old")))
    (check-equal? (names) '("note.txt"))))
