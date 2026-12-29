#lang racket/base
;; Puts the program that reads PDF files into a package (docs/PDF.md). Which file that is for each system stands in pdf-program.rktd, with its SHA-256, and a
;; file with another sum is not unpacked. The program stands in the folder excise-pages beside Rackmac's packages, where rackmac-shell/pdf-program.rkt looks for it, and its
;; licences go to the others.
;;
;; `racket tools/package/pdf-program.rkt` puts it into this checkout, in place of the one that is there, so that Rackmac shows PDF files when it is started from here too.
(require racket/contract/base racket/file racket/match racket/port racket/runtime-path racket/string file/sha1 file/untgz file/unzip net/url)
(define row/c (list/c symbol? symbol? string? (and/c string? #px"^[0-9a-f]{64}$")))
(provide
 (contract-out
  [released-pdf-programs (-> (listof row/c))]
  ;; Whether there is one for this system, which is then in the folder. get: gives the bytes at an address.
  [add-pdf-program! (->* (path-string? #:licenses path-string?) (#:from (listof row/c) #:os symbol? #:arch symbol? #:get (-> string? bytes?)) boolean?)]))

(define-runtime-path table "pdf-program.rktd")
(define (released-pdf-programs) (file->value table))
(define (download address) (call/input-url (string->url address) (lambda (u) (get-pure-port u #:redirections 5)) port->bytes))

(define name "excise-pages")          ; the folder in the archive, and the program in it
(define (add-pdf-program! app #:licenses licenses #:from [rows (released-pdf-programs)] #:os [os (system-type 'os)] #:arch [arch (system-type 'arch)] #:get [get download])
  (match (row-for rows os arch)
    [#f #f]
    [(list _ _ address sum)
     (define bytes (get address))
     (define its (bytes->hex-string (sha256-bytes bytes)))
     (unless (string=? its sum) (error 'package "~a has the SHA-256 ~a, and not ~a" address its sum))
     (define work (make-temporary-directory "rackmac-pdf-program~a"))
     (dynamic-wind
      void
      (lambda ()
        (define in (open-input-bytes bytes))
        (if (string-suffix? address ".zip")
            (unzip in (make-filesystem-entry-reader #:dest work))
            (untgz in #:dest work))
        (define from (build-path work name))
        (define program (build-path from (if (eq? os 'windows) (string-append name ".exe") name)))
        (define texts (build-path from "licenses"))
        (unless (file-exists? program) (error 'package "~a has no program ~a" address name))
        (unless (and (directory-exists? texts) (pair? (directory-list texts))) (error 'package "~a has no licences" address))
        (unless (eq? (system-type 'os) 'windows) (file-or-directory-permissions program #o755))      ; a .zip file does not keep that
        (make-directory* licenses)
        (copy-directory/files texts (build-path licenses name))
        (delete-directory/files texts)
        (copy-directory/files from (build-path app name) #:preserve-links? #f))
      (lambda () (delete-directory/files work #:must-exist? #f)))
     #t]))
(define (row-for rows os arch) (for/first ([r (in-list rows)] #:when (and (eq? (car r) os) (eq? (cadr r) arch))) r))

(define-runtime-path checkout "../..")
(module+ main
  (define its (build-path checkout name))
  (define licenses (make-temporary-directory))
  (delete-directory/files its #:must-exist? #f)
  (if (add-pdf-program! checkout #:licenses licenses)
      (copy-directory/files (build-path licenses name) (build-path its "licenses"))
      (raise-user-error "No program that reads PDF files is released for this system."))
  (delete-directory/files licenses))
