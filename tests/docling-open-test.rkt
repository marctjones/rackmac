#lang racket/base
;; File > Open with Docling… (rackmac/docling-open.rkt, docs/DOCLING-MODE-DESIGN.md §7, dl-open-with),
;; against stand-ins for the `docling` command (the real one is a large Python install, which the tests
;; neither need nor run): the item exists only when a docling that lists the flags is found, a source
;; is converted to a Docling JSON file beside it and opened in Docling mode, an existing file is never
;; overwritten, and docling's own error text is reported.
(require "no-front.rkt")   ; first: GUI tests must never take keyboard focus
(require "isolated-home.rkt")   ; second: before any ../rackmac module reads a setting
(require rackunit racket/file racket/class racket/list racket/string racket/gui/base racket/runtime-path racket/port
         "../rackmac/editor.rkt" "../rackmac/modes.rkt" "../rackmac/ext/docling/lang-docling.rkt" "../rackmac/command.rkt"
         "../rackmac/ext/docling/docling-open.rkt")

(define dir (make-temporary-file "rackmac-docling-open~a" 'directory))
(void (putenv "RACKMAC_HOME" (path->string dir)))
(define-runtime-path fixtures "data/docling")
(define sample-json (build-path fixtures "docx_comments.docx.json"))

;; A stand-in docling: --help lists the flags; a conversion copies the sample into the output folder
;; as <name>.json, or, for a `fail` stand-in, says something and exits 3.
(define (stand-in name script)
  (define p (build-path dir name))
  (call-with-output-file p #:exists 'truncate (lambda (o) (write-string script o)))
  (file-or-directory-permissions p #o755)
  p)
(define good
  (stand-in "docling-good"
            (string-append "#!/bin/sh\n"
                           "if [ \"$1\" = \"--help\" ]; then echo 'Usage: docling [OPTIONS] SOURCE  --to [md|json]  --output PATH'; exit 0; fi\n"
                           "out=''; src=''\n"
                           "while [ $# -gt 0 ]; do case \"$1\" in --to) shift;; --output) shift; out=\"$1\";; *) src=\"$1\";; esac; shift; done\n"
                           "name=$(basename \"$src\"); stem=\"${name%.*}\"\n"
                           "cp '" (path->string sample-json) "' \"$out/$stem.json\"\n")))
(define failing
  (stand-in "docling-failing"
            (string-append "#!/bin/sh\n"
                           "if [ \"$1\" = \"--help\" ]; then echo 'Usage: docling --to --output'; exit 0; fi\n"
                           "echo 'Error: could not read the file' >&2; exit 3\n")))
(define old
  (stand-in "docling-old" "#!/bin/sh\necho 'Usage: docling [OPTIONS] SOURCE'\n"))

(define (with-docling exe thunk)
  (parameterize ([docling-candidates (list (lambda () exe))])
    (reset-docling!)
    (begin0 (thunk) (reset-docling!))))

(define (path-only* p) (let-values ([(base name dir?) (split-path p)]) base))

(define (source name)
  (define folder (make-temporary-file "src~a" 'directory dir))
  (define p (build-path folder name))
  (call-with-output-file p (lambda (o) (write-string "%PDF-1.4 stand-in" o)))
  p)

(test-case "the item exists only when a docling that lists the flags is found"
  (check-true (docling-flags-ok? good))
  (check-false (docling-flags-ok? old) "a docling whose help does not list --to and --output is not run")
  (check-false (with-docling #f (lambda () (register-open-with!))) "no docling: nothing registered")
  (check-false (with-docling (build-path dir "not-there") (lambda () (register-open-with!))))
  (check-true (with-docling good (lambda () (register-open-with!))))
  (define c (find-command 'docling-open-with))
  (check-equal? (command-menu c) "File")
  (check-equal? (command-title c) "Open with Docling…"))

(test-case "a source is converted beside itself and the result is never overwritten"
  (define in (source "Brief.pdf"))
  (define-values (out err) (with-docling good (lambda () (docling-convert! in))))
  (check-equal? err "")
  (check-equal? out (build-path (path-only* in) "Brief.json"))
  (check-equal? (file->bytes out) (file->bytes sample-json))
  (define-values (out2 err2) (with-docling good (lambda () (docling-convert! in))))
  (check-equal? out2 (build-path (path-only* in) "Brief 2.json") "the first conversion is left alone")
  (check-true (file-exists? out)))

(test-case "docling's own error text is reported, and an old docling is not run"
  (define in (source "Bad.pdf"))
  (define-values (out err) (with-docling failing (lambda () (docling-convert! in))))
  (check-false out)
  (check-equal? err "Error: could not read the file")
  (check-false (file-exists? (build-path (path-only* in) "Bad.json")))
  (define-values (out2 err2) (with-docling old (lambda () (docling-convert! in))))
  (check-false out2)
  (check-true (string-contains? err2 "--to")))

(test-case "the command converts and opens the file in Docling mode"
  (with-docling good
    (lambda ()
      (void (register-open-with!))
      (define in (source "Contract.pdf"))
      (parameterize ([ask-docling-source (lambda () in)] [docling-async? #f])
        (run-command 'docling-open-with))
      (define b (current-buffer))
      (check-equal? (path->string (send b get-path)) (path->string (build-path (path-only* in) "Contract.json")))
      (check-eq? (send b get-mode) 'docling-mode)
      (check-true (docling-shown? b)))))

(test-case "a failed conversion opens nothing"
  (with-docling failing
    (lambda ()
      (void (register-open-with!))
      (define in (source "Broken.pdf"))
      (define before (current-buffer))
      (parameterize ([ask-docling-source (lambda () in)] [docling-async? #f])
        (run-command 'docling-open-with))
      (check-eq? (current-buffer) before))))

(test-case "cancelling the dialog does nothing"
  (with-docling good
    (lambda ()
      (define before (current-buffer))
      (parameterize ([ask-docling-source (lambda () #f)] [docling-async? #f])
        (run-command 'docling-open-with))
      (check-eq? (current-buffer) before))))
