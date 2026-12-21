#lang racket/base
;; rackmac/loader-info.rkt: the loader's reads and actions for core code. Nothing it returns is an extension
;; record or shares a table with one, and Reload Extensions refuses to run from an extension that is loading.
(require "no-front.rkt")   ; first: GUI tests must never take keyboard focus
(require "isolated-home.rkt")   ; second: before any ../rackmac module reads settings
(require rackunit racket/file racket/list racket/path racket/runtime-path
         "../rackmac/loader-info.rkt" "../rackmac/owner.rkt" (only-in "../rackmac/eval.rkt" load-init! loaded-extensions load-extension!) (only-in "../rackmac/hook.rkt" add-hook!))

(define-runtime-path root "..")
(current-library-collection-paths (cons root (current-library-collection-paths)))

(define home (make-temporary-file "rackmac-home~a" 'directory))
(void (putenv "RACKMAC_HOME" (path->string home)))
(define (shown i) (or (hash-ref (hash-ref i 'meta) 'name #f) (hash-ref i 'name)))
(define (write! rel . lines)
  (define p (build-path home rel))
  (make-directory* (path-only p))
  (display-to-file (apply string-append lines) p #:exists 'truncate))

(test-case "extension-infos lists the loaded extensions as immutable hashes, never records"
  (write! "ext/one.rkt" "#lang racket/base\n(require rackmac/api)\n(declare-extension! #:name \"One\" #:version \"1.2\" #:requires-api 1)\n(define-command (one-cmd) #:help \"x\" #:title \"One\" (void))\n")
  (load-init!)
  (define infos (extension-infos))
  (check-true (for/and ([i infos]) (and (hash? i) (immutable? i) (not (extension? i)))))
  (define one (for/first ([i infos] #:when (equal? (shown i) "One")) i))
  (check-true (and one #t) "the person's extension is listed")
  (check-true (immutable? (hash-ref one 'meta)))
  (check-true (immutable? (hash-ref one 'counts)))
  (check-equal? (hash-ref (hash-ref one 'meta) 'version #f) "1.2")
  (check-true (>= (hash-ref (hash-ref one 'counts) 'command 0) 1))
  ;; the copies stay as they were when the record's own table moves on
  (define rec (for/first ([e (loaded-extensions)] #:when (equal? (hash-ref (extension-meta e) 'name #f) "One")) e))
  (set-extension-counts! rec (hasheq 'command 99))
  (check-not-equal? (hash-ref (hash-ref one 'counts) 'command 0) 99))

(test-case "reload-extensions! reloads, and refuses while an extension is loading"
  (check-not-exn reload-extensions!)
  (check-true (and (member "One" (map shown (extension-infos))) #t))
  (check-exn #rx"cannot reload extensions while one is loading"
             (lambda () (parameterize ([current-extension (make-extension "x")]) (reload-extensions!)))))

(test-case "a loaded extension's command may reload (a command runs as its extension, hardening item 10)"
  (define one (findf (lambda (e) (equal? (extension-name e) "one")) (loaded-extensions)))
  (check-not-false one)
  (check-not-exn (lambda () (call-as-extension one reload-extensions!)))
  (check-true (and (member "One" (map shown (extension-infos))) #t) "the person's files are loaded again"))

(test-case "an init.rkt is refused rackmac/loader-info (internal, rule 1's tiers), and launch goes on"
  (write! "init.rkt" "#lang racket/base\n(require rackmac/loader-info)\n(reload-extensions!)\n")
  (define echoed (box ""))
  (add-hook! 'echo (lambda (m) (set-box! echoed (string-append (unbox echoed) m "\n"))))
  (check-not-exn load-init!)                          ; the failure is reported, not raised
  (check-regexp-match #rx"third-party extension may not require rackmac/loader-info" (unbox echoed))
  (check-true (and (member "One" (map shown (extension-infos))) #t)
              "the other extensions are loaded")
  (delete-file (build-path home "init.rkt")))

(test-case "a built-in that reloads at its top level fails with that message"
  (define p (build-path home "reloads-at-load.rkt"))
  (display-to-file "#lang racket/base\n(require rackmac/loader-info)\n(reload-extensions!)\n" p #:exists 'truncate)
  (define echoed (box ""))
  (add-hook! 'echo (lambda (m) (set-box! echoed (string-append (unbox echoed) m "\n"))))
  (check-false (load-extension! p #:builtin? #t))   ; the failure is reported, not raised
  (check-regexp-match #rx"cannot reload extensions while one is loading" (unbox echoed))
  (delete-file p))
