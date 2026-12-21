#lang racket/base
;; Capabilities (A6, #656): a third-party extension is held to the files, network and programs it declares, plus what
;; the person granted; a refusal names the extension and what it reached; its commands run under the same limits; a
;; built-in is not limited; the grants file is out of a third party's reach.
(require "no-front.rkt")   ; first: GUI tests must never take keyboard focus
(require "isolated-home.rkt")
(require rackunit racket/file racket/string racket/tcp racket/system racket/runtime-path
         (only-in "../rackmac/frame.rkt" make-main-frame)
         (only-in "../rackmac/eval.rkt" load-extension! extension-ref)
         (only-in "../rackmac/owner.rkt" unload-extension! call-as-extension)
         (only-in "../rackmac/command.rkt" run-command find-command)
         (only-in "../rackmac/editor.rkt" messages-buffer)
         (only-in "../rackmac/buffer-caret.rkt" buffer-text)
         "../rackmac/capabilities.rkt"
         "with-builtin-extensions.rkt")

(define-runtime-path root "..")
(current-library-collection-paths (cons root (current-library-collection-paths)))
(define f (make-main-frame))

;; Data outside every folder an extension may read on its own (not temp, not the config folder)
(define data (make-temporary-directory "rackmac-cap-data~a" #:base-dir (find-system-path 'home-dir)))
(define secret (build-path data "secret.txt"))
(display-to-file "private" secret)
(define shared (build-path data "shared"))
(make-directory* shared)
(display-to-file "ok to read" (build-path shared "a.txt"))

(define exts (make-temporary-directory "rackmac-cap-ext~a"))
(define (extension! name . lines)
  (define dir (build-path exts name))
  (make-directory* dir)
  (define p (build-path dir "main.rkt"))
  (display-to-file (string-join lines "\n") p #:exists 'truncate)
  p)
(define (activity) (buffer-text (messages-buffer)))

(test-case "the declaration is read as data, before any of the extension runs"
  (define p (extension! "decl" "#lang racket/base"
                        "(module capabilities racket/base (provide files network programs)"
                        (format "  (define files '(~s (write ~s)))" (path->string shared) "~/rackmac-cap-out")
                        "  (define network '(\"example.com\" \"*.example.org\"))"
                        "  (define programs '(\"/bin/echo\")))"))
  (define c (read-capabilities p))
  (check-equal? (capability-reads c) (list (simplify-path shared)))
  (check-equal? (capability-writes c) (list (build-path (find-system-path 'home-dir) "rackmac-cap-out")))
  (check-equal? (capability-hosts c) '("example.com" "*.example.org"))
  (check-equal? (capability-programs c) (list (string->path "/bin/echo")))
  (check-equal? (read-capabilities (extension! "none" "#lang racket/base")) no-capabilities))

(test-case "an undeclared read is refused at load, and the refusal names the extension and the file"
  (define p (extension! "reader" "#lang racket/base"
                        (format "(define s (file->string ~s))" (path->string secret))
                        "(require racket/file)"))
  (check-false (load-extension! p))
  (check-regexp-match (regexp (string-append "reader may not read " (regexp-quote (path->string secret))))
                      (activity))
  (check-equal? (refusal-target (car (recent-refusals))) (path->string secret)))

(test-case "a declared folder is readable, not writable; its commands run under the same limits"
  (define p (extension! "shared-reader" "#lang racket/base"
                        "(require racket/file rackmac/api)"
                        "(module capabilities racket/base (provide files)"
                        (format "  (define files '(~s)))" (path->string shared))
                        "(provide got)"
                        (format "(define got (file->string ~s))" (path->string (build-path shared "a.txt")))
                        "(define-command (cap-write-probe) #:menu #f"
                        (format "  (display-to-file \"x\" ~s #:exists 'truncate))" (path->string (build-path shared "b.txt")))
                        "(define-command (cap-read-secret) #:menu #f"
                        (format "  (file->string ~s))" (path->string secret))))
  (define e (load-extension! p))
  (check-not-false e (activity))
  (check-equal? (extension-ref e 'got) "ok to read")
  (check-exn #rx"shared-reader may not write" (lambda () (run-command 'cap-write-probe)))
  (check-false (file-exists? (build-path shared "b.txt")))
  (check-exn #rx"shared-reader may not read" (lambda () (run-command 'cap-read-secret)))
  (unload-extension! e))

(test-case "a grant from the person adds to the declaration, and the grants file is out of the extension's reach"
  (grant-capability! "granted" 'read (path->string secret))
  (define p (extension! "granted" "#lang racket/base" "(require racket/file)" "(provide s)"
                        (format "(define s (file->string ~s))" (path->string secret))))
  (define e (load-extension! p))
  (check-not-false e (activity))
  (check-equal? (extension-ref e 's) "private")
  (unload-extension! e)
  (define q (extension! "forger" "#lang racket/base" "(require racket/file)"
                        (format "(display-to-file \"#hash()\" ~s #:exists 'truncate)" (path->string (grants-file)))))
  (check-false (load-extension! q))
  (check-regexp-match #rx"forger may not write .*extension-grants" (activity))
  (check-equal? (capability-reads (extension-grant "granted")) (list (simplify-path secret)))
  (revoke-grants! "granted")
  (check-equal? (extension-grant "granted") no-capabilities))

(test-case "programs and network hosts: only the declared ones"
  (define p (extension! "runner" "#lang racket/base" "(require racket/system racket/tcp racket/port)"
                        "(module capabilities racket/base (provide programs network)"
                        "  (define programs '(\"/bin/echo\")) (define network '(\"localhost\")))"
                        "(provide echo run-true connect)"
                        "(define (echo) (with-output-to-string (lambda () (system* \"/bin/echo\" \"hi\"))))"
                        "(define (run-true) (system* \"/bin/true\"))"
                        "(define (connect host port) (define-values (i o) (tcp-connect host port)) (close-output-port o) (close-input-port i) #t)"))
  (define e (load-extension! p))
  (check-not-false e (activity))
  (define (as thunk) (call-as-extension e thunk))
  (check-equal? (as (extension-ref e 'echo)) "hi\n")
  (check-exn #rx"runner may not run /bin/true" (lambda () (as (extension-ref e 'run-true))))
  (define listener (tcp-listen 0 4 #t "127.0.0.1"))
  (define-values (_a port _b _c) (tcp-addresses listener #t))
  (check-true (as (lambda () ((extension-ref e 'connect) "localhost" port))))
  (check-exn #rx"runner may not connect to 127.0.0.1" (lambda () (as (lambda () ((extension-ref e 'connect) "127.0.0.1" port)))))
  (tcp-close listener)
  (unload-extension! e))

(test-case "a built-in is not limited"
  (define p (extension! "inside" "#lang racket/base" "(require racket/file)" "(provide s)"
                        (format "(define s (file->string ~s))" (path->string secret))))
  (define e (load-extension! p #:builtin? #t))
  (check-not-false e)
  (check-equal? (extension-ref e 's) "private")
  (unload-extension! e))

(test-case "Grant Extension Permission grants what was refused, and the extension loads after"
  (define p (extension! "late-reader" "#lang racket/base" "(require racket/file)" "(provide s)"
                        (format "(define s (file->string ~s))" (path->string secret))))
  (check-false (load-extension! p))
  (define r (car (recent-refusals)))
  (check-equal? (refusal-extension r) "late-reader")
  (with-builtin-extensions '(base)
    (run-command 'grant-extension-permission (format "late-reader\tread\t~a" (refusal-target r))))
  (check-equal? (capability-reads (extension-grant "late-reader")) (list (simplify-path secret)))
  (define e (load-extension! p))
  (check-not-false e (activity))
  (unload-extension! e)
  (revoke-grants! "late-reader"))

(delete-directory/files data)
(delete-directory/files exts)
