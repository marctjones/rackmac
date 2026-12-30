#lang racket/base
;; What the packaged application's program is made of (tools/package/main.rkt): it runs Rackmac from the files in the folder app beside it, which
;; has Racket's own libraries in collects. Nothing of Rackmac is in the program itself, whose own modules raco rally-bundle puts beside that folder. A part is compiled against the kernel's modules by
;; their files' names, and a part in ordinary Racket may require any of Racket's libraries (rackmac #939).
;;
;; Started with --racket and the names of files, it is a Racket that runs them one after the other, as `racket` runs a file, and nothing of Rackmac: for the console
;; and for programs that a person runs (rackmac-shell/code-runner.rkt), on a computer that has no Racket.
(require ffi/unsafe racket/runtime-path)
(define-runtime-path app "app")
(module+ main
  ;; A library that is asked for by its name alone the system also looks for in the folder that the program was started in, on macOS, and so somebody else's could run as Rackmac:
  ;; Claude Code starts it in the folder of whatever project it works on. For the system that folder is now one where only its owner writes. Racket keeps the real one itself, in
  ;; current-directory: files that are named from there, and the programs that Rackmac starts, have it as before.
  (unless (eq? (system-type 'os) 'windows) (void ((get-ffi-obj "chdir" #f (_fun _path -> _int)) "/")))
  (define folder (simplify-path (path->complete-path app)))
  (define (file . names) (apply build-path folder "rackmac-shell" names))
  ;; The whole application, which no part may be given (rackmac-shell/launch.rkt). Its program has just said where its own modules are: in Contents/Resources of
  ;; the application on macOS, and in lib/plt/<name> of its folder elsewhere.
  (define application
    (simplify-path (apply build-path (car (current-library-collection-paths)) 'up (if (eq? (system-type 'os) 'macosx) '(up up) '(up up up)))))
  (define program (path->complete-path (find-system-path 'run-file) (find-system-path 'orig-dir)))
  ;; Racket's libraries for TLS, where it comes with its own. Racket loads them later by their names alone, and the system then gives those that
  ;; are loaded already. libssl needs libcrypto, which the sorting puts before it.
  (for ([library (in-list (sort (directory-list (build-path folder "lib") #:build? #t) path<?))]) (ffi-lib library))
  (current-library-collection-links '(#f))
  (current-library-collection-paths (list (build-path folder "collects")))
  (use-compiled-file-check 'exists)   ; copying has changed the files' times
  (use-user-specific-search-paths #f)
  ;; a namespace of its own: in this one the names of Racket's libraries mean what is in the program
  (define fresh (make-empty-namespace))
  (namespace-attach-module (current-namespace) ''#%builtin fresh)   ; which has all that are Racket itself
  (current-namespace fresh)
  ;; It asks for a library that no Mac has ("libobj"), and Racket then goes on to current-directory. Loaded here, it asks once and there.
  (when (eq? (system-type 'os) 'macosx) (parameterize ([current-directory "/"]) (dynamic-require 'ffi/unsafe/objc #f)))
  (define arguments (vector->list (current-command-line-arguments)))
  (cond [(and (pair? arguments) (equal? (car arguments) "--racket")) (run-files! (map path->complete-path (cdr arguments)))]
        [else ((dynamic-require (file "program.rkt") 'run-by!) program '("--racket") application)
              ;; what Claude Code starts to reach the Rackmac that runs (docs/CLAUDE-CODE.md): a program without a window, and no second Rackmac
              (define for-claude-code? (equal? arguments (list (dynamic-require (file "program.rkt") 'mcp-argument))))
              ;; before the rest is read, which then loads sooner (#1079). It is the application's own Rally's: that of another namespace would put off the same collector twice
              (unless for-claude-code? (dynamic-require (build-path folder "rally" "rally" "startup.rkt") #f))
              (dynamic-require `(submod ,(file (if for-claude-code? "mcp.rkt" "main.rkt")) main) #f)]))
;; On a thread of its own, where an error is written and not told in a box as one of Rackmac's own start is (rally-bundle/start.rkt). It ends the program
;; from there: what the system refused may leave Racket between two threads, and then it takes a thread's end for a fault of its own.
(define (run-files! files)
  (define (run-submodule! file name) (when (module-declared? `(submod ,file ,name) #t) (dynamic-require `(submod ,file ,name) #f)))
  (define (run-all!)
    (when (pair? files) (run-submodule! (car files) 'configure-runtime))
    (for ([file (in-list files)])
      (dynamic-require file #f)
      (run-submodule! file 'main))
    0)
  (current-command-line-arguments (vector))
  (thread-wait (thread (lambda () (exit (call-with-continuation-prompt run-all! (default-continuation-prompt-tag) (lambda _ 1)))))))
