#lang racket/base
;; What the package does with the program that reads PDF files (tools/package/pdf-program.rkt), with an archive made here: nothing is fetched.
(require "isolated.rkt" rackunit racket/file racket/port file/sha1 file/tar file/zip "../../tools/package/pdf-program.rkt")
(define work (make-temporary-directory))
(define (folder name) (build-path work name))
(define (made pack #:with [files '("excise-pages/excise-pages" "excise-pages/library" "excise-pages/licenses/One.txt")])
  (define at (make-temporary-directory #:base-dir work))
  (for ([f files]) (make-parent-directory* (build-path at f)) (display-to-file f (build-path at f)))
  (define to (build-path at "packed"))
  (parameterize ([current-directory at]) (pack to "excise-pages"))
  (file->bytes to))
(define (sum bytes) (bytes->hex-string (sha256-bytes bytes)))
(define (add! app bytes #:name [name "a.zip"] #:sum [its (sum bytes)] #:arch [arch 'aarch64])
  (add-pdf-program! (folder app) #:licenses (build-path (folder app) "licenses") #:os 'macosx #:arch arch #:get (lambda (address) (check-equal? address name) bytes)
                    #:from (list (list 'macosx 'aarch64 name its))))
(define (files-in app) (parameterize ([current-directory (folder app)]) (map path->string (sort (find-files file-exists?) path<?))))
(define all '("excise-pages/excise-pages" "excise-pages/library" "licenses/excise-pages/One.txt"))

(test-case "the program and its licences are put in, from both kinds of archive"
  (for ([pack (list zip tar-gzip)] [name '("a.zip" "a.tar.gz")])
    (make-directory* (folder name))
    (check-true (add! name (made pack) #:name name))
    (check-equal? (files-in name) all)
    (check-not-false (memq 'execute (file-or-directory-permissions (build-path (folder name) "excise-pages" "excise-pages"))))))
(test-case "one with another sum, without a program or without licences is refused"
  (make-directory* (folder "none"))
  (check-exn #rx"has the SHA-256" (lambda () (add! "none" (made zip) #:sum (make-string 64 #\0))))
  (check-exn #rx"no program" (lambda () (add! "none" (made zip #:with '("excise-pages/licenses/One.txt")))))
  (check-exn #rx"no licences" (lambda () (add! "none" (made zip #:with '("excise-pages/excise-pages")))))
  (check-equal? (files-in "none") '()))
(test-case "a system without one gets none"
  (check-false (add! "none" #"" #:arch 'x86_64)))
(test-case "the table can be read"
  (check-true (list? (released-pdf-programs))))
(delete-directory/files work)
