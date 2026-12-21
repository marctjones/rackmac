#lang racket/base
;; File > Open with Docling… (docs/DOCLING-MODE-DESIGN.md §7, dl-open-with): converts a PDF, Word,
;; PowerPoint, Excel or HTML file, or an image, with the `docling` command into a Docling JSON file
;; beside it, and opens that in Docling mode. Nothing here needs docling: the command exists only
;; when a `docling` that takes the flags used here is found, and is absent from the menus
;; otherwise. A double-clicked Rackmac.app does not inherit the shell's PATH, so the usual install
;; places are tried by absolute path first (as rackmac/pandoc.rkt does for pandoc).
;;
;; The flags are `--to json` and `--output <folder>` (docling's CLI writes <name>.json in that
;; folder). They are checked against the installed version's `--help` before the first conversion
;; (starting docling takes seconds, so not when the app starts): a docling whose help does not
;; mention both is not run, and the Messages log says why.
;;
;; The conversion runs in a thread (a PDF takes minutes the first time, while models download), so
;; the editor stays usable; the result is opened when it finishes. The converted file is written to
;; a folder of its own first and moved beside the source under a name that is not taken, so an
;; existing file is never overwritten.
(require racket/class (only-in "../../host.rkt" call-soon choose-file/modal) racket/path racket/file racket/port racket/string racket/list
         "../../command.rkt" "../../editor.rkt")
(provide docling-candidates docling-executable docling-flags-ok? reset-docling!
         docling-target docling-convert! register-open-with!
         ask-docling-source docling-async?)

;; Where to look, in order: a parameter of thunks so tests supply their own.
(define docling-candidates
  (make-parameter
   (list (lambda () (string->path "/opt/homebrew/bin/docling"))
         (lambda () (string->path "/usr/local/bin/docling"))
         (lambda () (build-path (find-system-path 'home-dir) ".local" "bin" "docling"))   ; pipx, uv tool
         (lambda () (find-executable-path "docling")))))

;; Whether a docling's `--help` names the flags this module passes.
(define (docling-flags-ok? exe)
  (with-handlers ([exn:fail? (lambda (e) #f)])
    (define-values (sp out in err) (subprocess #f #f #f exe "--help"))
    (close-output-port in)
    (define done (sync/timeout 15 sp))
    (define text (if done (string-append (port->string out) (port->string err)) ""))
    (unless done (subprocess-kill sp #t))
    (close-input-port out) (close-input-port err)
    (and done (regexp-match? #rx"--to" text) (regexp-match? #rx"--output" text) #t)))

(define cache 'unknown)
(define (reset-docling!) (set! cache 'unknown))
;; The first candidate that is an executable file, or #f. Asked once (it is cheap: nothing is run).
(define (docling-executable)
  (when (eq? cache 'unknown)
    (set! cache
          (for/or ([c (in-list (docling-candidates))])
            (define p (with-handlers ([exn:fail? (lambda (e) #f)]) (c)))
            (and p (file-exists? p) (memq 'execute (file-or-directory-permissions p)) p))))
  cache)

;; "Brief.pdf" -> "Brief.json" beside it, or "Brief 2.json", "Brief 3.json"… so a conversion never
;; overwrites a file.
(define (docling-target in)
  (define base (path->string (path-replace-extension in #"")))
  (let loop ([n 1])
    (define p (string->path (if (= n 1) (string-append base ".json") (format "~a ~a.json" base n))))
    (if (file-exists? p) (loop (add1 n)) p)))

;; Converts `in` to Docling JSON. Returns (values path error-text): the file beside `in`, or #f and
;; what docling said. `exe`: the docling to run.
(define (docling-convert! in #:exe [exe (docling-executable)])
  (cond
    [(not exe) (values #f "docling was not found.")]
    [(not (docling-flags-ok? exe))
     (values #f "this version of docling does not list the --to and --output options Rackmac passes, so it was not run.")]
    [else
     (define work (make-temporary-file "rackmac-docling~a" 'directory))
     (dynamic-wind
      void
      (lambda ()
        (with-handlers ([exn:fail? (lambda (e) (values #f (exn-message e)))])
          (define-values (sp out in-port err)
            (subprocess #f #f #f exe "--to" "json" "--output" (path->string work) (path->string in)))
          (close-output-port in-port)
          (define err-text (port->string err))
          (port->string out)
          (subprocess-wait sp)
          (close-input-port out) (close-input-port err)
          (define produced (and (zero? (subprocess-status sp))
                                (for/first ([p (in-list (directory-list work #:build? #t))]
                                            #:when (regexp-match? #rx"[.]json$" (path->string p)))
                                  p)))
          (cond
            [produced
             (define target (docling-target in))
             (copy-file produced target)
             (values target "")]
            [(zero? (subprocess-status sp)) (values #f "docling finished but wrote no JSON file.")]
            [else (values #f (let ([t (string-trim err-text)]) (if (string=? t "") "docling failed." t)))])))
      (lambda () (delete-directory/files work #:must-exist? #f)))]))

;; ---- the command ----------------------------------------------------------------------------------

(define source-extensions '("pdf" "docx" "pptx" "xlsx" "html" "htm" "md" "png" "jpg" "jpeg" "tif" "tiff" "bmp"))

;; Dialogs and threads are parameters so tests can answer them (docs/DEVELOPMENT.md).
(define ask-docling-source
  (make-parameter
   (lambda ()
     (define ps (choose-file/modal 'open #:title "Open with Docling"
                                   #:filters (list (list "Documents" (for/list ([e (in-list source-extensions)])
                                                                       (string-append "*." e))))))
     (and ps (car ps)))))
(define docling-async? (make-parameter #t))

(define (finish! in target err)
  (cond
    [target (set-current-buffer! (open-file! target))
            (message "Converted ~a with Docling." (file-name-from-path in))]
    [else (message "Docling could not convert ~a: ~a" (file-name-from-path in) err)]))

(define (open-with!)
  (define in ((ask-docling-source)))
  (when in
    (message "Converting ~a with Docling… this can take a few minutes the first time." (file-name-from-path in))
    (cond
      [(docling-async?)
       (thread (lambda ()
                 (define-values (target err) (docling-convert! in))
                 (call-soon (lambda () (finish! in target err)))))]
      [else
       (define-values (target err) (docling-convert! in))
       (finish! in target err)])))

;; Registers File > Open with Docling… when a usable docling is found; #f (and nothing registered)
;; when not. Called once, when this module loads; tests call it with their own candidates.
(define (register-open-with!)
  (cond
    [(docling-executable)
     (register-command! 'docling-open-with open-with!
                        #:title "Open with Docling…" #:menu "File" #:menu-order 15
                        #:icon "open"
                        #:aliases '("docling" "convert pdf" "open pdf" "convert with docling")
                        #:help "Convert a PDF, Word, PowerPoint, Excel or HTML file or an image to a Docling document beside it, with the docling command, and open that.")
     #t]
    [else #f]))

(void (register-open-with!))
