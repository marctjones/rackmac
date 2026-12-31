#lang racket/base
;; Makes the application people install, for the system this runs on (rackmac #939): Rackmac.app and a disk image, a .deb and a Flatpak, or an
;; installer. It opens no window.
;;
;;   racket tools/package/main.rkt [-o dist] [--no-installer]
;;
;; 1. Puts in one folder: Racket's own libraries, and every package of this repository and of Rally that rackmac-shell/main.rkt requires, with the
;;    shipped parts, all compiled. Which packages those are is read from the compiled modules, so there is no list to keep. Of the packages that
;;    come with Racket and are not among its libraries, such as syntax-color, the modules that are required go in with those libraries.
;; 2. Has raco rally-bundle make an application of start.rkt with that folder beside it.
(require racket/cmdline racket/file racket/list racket/path racket/runtime-path racket/set racket/string racket/system
         (only-in pkg/lib pkg-directory) (only-in pkg/path path->pkg+subpath+collect) setup/dirs syntax/modcode compiler/cm (only-in compiler/find-exe find-exe) "../app-icon.rkt" "pdf-program.rkt" (only-in "../../rally/rally/platform/private/native-set.rkt" native-set)
         (only-in "../../rackmac-shell/version.rkt" app-version))

(define-runtime-path root-given "../..")
(define-runtime-path start "start.rkt")
(define root (simple-form-path root-given))
(define main (build-path root "rackmac-shell" "main.rkt"))

(define (description icons)
  `((program "start.rkt")
    (name "Rackmac")
    (identifier "cl.skpt.rackmac")
    (version ,app-version)
    (summary "Write notes, documents and tables")
    (door #t)      ; for Claude Code, when the person turns it on (rackmac-shell/claude-code.rkt)
    (extensions #t)   ; for other people's parts, each in a program of its own (rackmac-shell/apart/stand-in.rkt)
    ,@(if (null? icons) '() `((icon ,@icons)))
    (file-type "Markdown document" "text/markdown" "md" "markdown")
    (file-type "Plain text" "text/plain" "txt")
    (file-type ".docx document" "application/vnd.openxmlformats-officedocument.wordprocessingml.document" "docx")
    (file-type ".xlsx workbook" "application/vnd.openxmlformats-officedocument.spreadsheetml.sheet" "xlsx")
    (file-type "Table" "text/csv" "csv")))

;; ---- what goes in ---------------------------------------------------------------------------------

;; The files of the modules that this one requires, at every phase, itself included. Of its submodules, not those of tests and manuals.
(define (modules-of file)
  (define seen (mutable-set))
  (define (with-submodules code)
    (cons code (append-map with-submodules
                           (filter (lambda (c) (not (memq (last (module-compiled-name c)) '(test doc srcdoc))))
                                   (append (module-compiled-submodules code #t) (module-compiled-submodules code #f))))))
  (define (named-by index from)
    (define-values (name base) (module-path-index-split index))
    (cond [(or (not name) (and (pair? name) (eq? (car name) 'submod) (member (cadr name) '("." "..")))) from]
          [else
           (define name-of (resolved-module-path-name (module-path-index-resolve (module-path-index-join name (make-resolved-module-path (if (module-path-index? base) (named-by base from) from))))))
           (if (pair? name-of) (car name-of) name-of)]))
  (let visit ([file (simple-form-path file)])
    (unless (set-member? seen file)
      (set-add! seen file)
      (for* ([code (in-list (with-submodules (get-module-code file)))] [phase (in-list (module-compiled-imports code))] [index (in-list (cdr phase))])
        (define next (named-by index file))
        (when (path? next) (visit (simple-form-path next))))))
  (set->list seen))

(define (inside? file folder) (string-prefix? (path->string file) (path->string (path->directory-path folder))))
(define (git-files repository)
  (define out (open-output-string))
  (parameterize ([current-output-port out] [current-directory repository])
    (unless (system* (find-executable-path "git") "ls-files" "-z") (error 'package "git ls-files failed in ~a" repository)))
  (filter non-empty-string? (string-split (get-output-string out) "\0")))

;; Rally's modules for programs written in Rhombus need Rhombus, and Rally as an installed collection.
(define not-shipped '("tests" "bench" "scribblings" "tools" "rhombus"))
;; Every file of the packages, and not of the modules alone: a module may read a file beside it, and a part of the person's may require what
;; no module of Rackmac's does.
(define (copy-packages! repository modules to)
  (define packages (remove-duplicates (for/list ([m (in-list modules)]) (path->string (car (explode-path (find-relative-path repository m)))))))
  (for ([file (in-list (git-files repository))])
    (define folders (map path->string (explode-path file)))
    (when (and (member (car folders) packages) (null? (set-intersect folders not-shipped)) (file-exists? (build-path repository file)))
      (copy! (build-path repository file) (build-path to file)))))
(define (copy! from to)
  (make-parent-directory* to)
  (copy-file from to #t))

;; Rally's native libraries as Rally publishes them, in the packages that come with it for this system (rally/info.rkt), and not as cargo built them here: those
;; are the ones that are tested, and with each are the licence texts of all that is linked into it (#863). On macOS nothing takes the place of AccessKit's
;; and of rally-sandbox, the program that holds a sandboxed worker, since the system has its own.
(define natives (if (eq? (system-type 'os) 'macosx) '("rally-skia") '("rally-skia" "rally-accesskit" "rally-sandbox")))
(define platform (string-replace (path->string (system-library-subpath #f)) "\\" "-"))
(define (native-package library)
  (define name (format "~a-~a-~a" library platform (native-set set)))
  (or (pkg-directory name) (error 'package "the package ~a is not installed: install Rally with raco pkg install" name)))
;; Without the number of their set, and where cargo would put them, which is where Rally looks first.
(define (copy-native! to)
  (for ([library (in-list natives)])
    (define from (native-package library))
    (define found
      (or (for*/first ([f (in-list (directory-list from))] [parts (in-value (regexp-match #rx"^(.*)-[0-9]+([.](?:so|dylib|dll))$" (path->string f)))] #:when parts)
            (cons f (string-append (cadr parts) (caddr parts))))
          (error 'package "~a has no library" from)))
    (define program? (equal? library "rally-sandbox"))   ; it is published with a library's name
    (define it (build-path to "native" library "target" "release" (cond [(not program?) (cdr found)] [(eq? (system-type 'os) 'windows) "rally_sandbox.exe"] [else "rally_sandbox"])))
    (copy! (build-path from (car found)) it)
    (when (and program? (not (eq? (system-type 'os) 'windows))) (file-or-directory-permissions it #o755))))

;; Racket's libraries for TLS, where it comes with its own (start.rkt loads them).
(define (copy-tls! app)
  (define lib (find-lib-dir))
  (define to (build-path app "lib"))
  (make-directory* to)
  (for ([file (in-list (if lib (directory-list lib) '()))] #:when (regexp-match? #rx"^(libssl|libcrypto|ssleay|libeay)" (path->string file)))
    (copy! (build-path lib file) (build-path to file))))

;; The licences of what goes in, which THIRD-PARTY-NOTICES.md describes, but for those of Racket, of Rally and of the libraries: raco rally-bundle puts these into a folder of
;; their own (rally-bundle/notices.rkt). It does not know rally-sandbox by the name it has here. from-packages: the modules of Racket's packages that go in.
(define (copy-licenses! app from-packages)
  (define to (build-path app "licenses"))
  (define (copy-files! from folder #:named [named #rx""])
    (define files (if (and from (directory-exists? from)) (filter (lambda (f) (regexp-match? named (path->string f))) (directory-list from)) '()))
    (when (null? files) (error 'package "no licence texts for ~a in ~a" folder from))
    (for ([file (in-list files)] #:when (file-exists? (build-path from file))) (copy! (build-path from file) (build-path to folder file))))
  (for ([file (in-list '("LICENSE" "THIRD-PARTY-NOTICES.md"))])
    (copy! (build-path root file) (build-path to file)))
  (when (member "rally-sandbox" natives) (copy-directory/files (build-path (native-package "rally-sandbox") "licenses") (build-path to "rally-sandbox")))
  (for ([package (in-list (remove-duplicates (for/list ([m (in-list from-packages)]) (path->string (car (explode-path (find-relative-path (find-pkgs-dir) m)))))))])
    (define its (build-path (find-pkgs-dir) package))
    (for ([file (in-list (directory-list its))] #:when (regexp-match? #rx"^LICENSE" (path->string file))) (copy! (build-path its file) (build-path to package file))))
  (define fonts (build-path root "rackmac-elements" "fonts"))
  (for ([family (in-list (directory-list fonts))] #:when (directory-exists? (build-path fonts family)))
    (copy-files! (build-path fonts family) (build-path "fonts" family) #:named #rx"^(OFL|LICENSE|AUTHORS)")))

;; Compiled where they are now. The parts are data here; the kernel compiles them (compile-parts!).
(define (compile-all! folder)
  (define compile (make-compilation-manager-load/use-compiled-handler))
  (parameterize ([current-load/use-compiled compile] [current-namespace (make-base-empty-namespace)])
    (for ([file (in-directory folder (lambda (d) (not (equal? (file-name-from-path d) (string->path "rackmac-parts")))))]
          #:when (path-has-extension? file #".rkt"))
      (managed-compile-zo file))))

;; Compiled by the kernel that goes in, so that the first start does not have to (#1074). In a Racket of its own: this one has not loaded those files.
(define (compile-parts! app)
  (define its-start (build-path app "rackmac-shell" "start.rkt"))
  (parameterize ([current-environment-variables (environment-variables-copy (current-environment-variables))])
    (putenv "RALLY_HOST" "headless")
    (putenv "PLT_COMPILED_FILE_CHECK" "exists")
    (unless (system* (find-exe) "-l" "racket/base" "-e" (format "((dynamic-require (string->path ~s) 'compile-parts!))" (path->string its-start)))
      (error 'package "the shipped parts were not compiled"))))

;; Where a module of a package stands among the collections.
(define (place-in-collections file)
  (define-values (_package path collection) (path->pkg+subpath+collect file))
  (if collection (build-path collection path) path))

(define (fill! app)
  (define modules (modules-of main))
  (define rally (build-path root "rally"))
  (define-values (rallys others) (partition (lambda (m) (inside? m rally)) modules))
  (define-values (ours outside) (partition (lambda (m) (inside? m root)) others))
  (define collects (find-collects-dir))
  (define-values (from-packages strangers) (partition (lambda (m) (inside? m (find-pkgs-dir))) (filter (lambda (m) (not (inside? m collects))) outside)))
  (unless (null? strangers) (error 'package "Rackmac requires what is neither in it nor comes with Racket: ~a" strangers))
  (make-directory* app)
  (copy-directory/files collects (build-path app "collects") #:keep-modify-seconds? #t)
  (for ([m (in-list from-packages)]) (copy! m (build-path app "collects" (place-in-collections m))))
  (copy-packages! root (cons (build-path root "rackmac-parts" "info.rkt") ours) app)
  (copy-packages! rally rallys (build-path app "rally"))
  (copy! (build-path rally "info.rkt") (build-path app "rally" "info.rkt"))   ; Rally reads its version there while it is compiled
  ;; the pages that rackmac-shell/names/manuals.rkt reads while it is compiled
  (for* ([folder (in-list '("docs/guide" "rally/rally/scribblings" "rally/rally-text/scribblings"))] [file (in-list (directory-list (build-path root folder)))] #:when (path-has-extension? file #".scrbl"))
    (copy! (build-path root folder file) (build-path app folder file)))
  (copy-native! (build-path app "rally"))
  (copy-tls! app)
  (copy-licenses! app from-packages)
  (unless (add-pdf-program! app #:licenses (build-path app "licenses"))
    (printf "No program that reads PDF files is released for this system, so there is none in it.\n"))
  (compile-all! app)
  (compile-parts! app))

;; ---- the icon --------------------------------------------------------------------------------------

;; The icon files in the folder, by name.
(define (icons! folder)
  (copy-file (build-path root "assets" "icon" "rackmac-mark.svg") (build-path folder "rackmac.svg"))
  (cond [(eq? (system-type 'os) 'macosx)
         (define set (build-path folder "rackmac.iconset"))
         (write-iconset! set)
         (unless (system* "/usr/bin/iconutil" "-c" "icns" "-o" (build-path folder "rackmac.icns") set) (error 'package "iconutil failed"))
         '("rackmac.icns" "rackmac.svg")]
        [else '("rackmac.svg")]))

(module+ main
  (define options
    (command-line
     #:program "package"
     #:once-each
     [("-o" "--output") folder "Folder to write into (default: dist)" (output folder)]
     [("--no-installer") "Make the application only" (flags '("--no-installer"))]
     #:args () (append (list "-o" (path->string (path->complete-path (output)))) (flags))))
  (define work (make-temporary-directory "rackmac-package~a"))
  (dynamic-wind
   void
   (lambda ()
     (fill! (build-path work "app"))
     (copy-file start (build-path work "start.rkt"))
     (define file (build-path work "rackmac.rktd"))
     (call-with-output-file file (lambda (out) (write (description (icons! work)) out)))
     (parameterize ([current-command-line-arguments (list->vector (append options (list (path->string file))))])
       (dynamic-require `(submod ,(build-path root "rally" "rally-bundle" "command.rkt") run) #f)))
   (lambda () (delete-directory/files work #:must-exist? #f))))
(define output (make-parameter "dist"))
(define flags (make-parameter '()))
