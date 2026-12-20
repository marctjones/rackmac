#lang racket/base
;; The Library's door through the loader (split from tests/extension-api-test.rkt at Library's move): with Library
;; loaded as the app loads it, two extensions that require rackmac/ext/library/api get that one loaded Library, its
;; open index, not a second one each (rule 4: another extension's api.rkt is taken from it).
;; Loader only (rule 6): no Library module is required here; the probes read it through the door.
(require "no-front.rkt")   ; first: GUI tests must never take keyboard focus
(require "isolated-home.rkt")   ; second: before any ../rackmac module reads a setting
(require rackunit racket/file racket/runtime-path
         "with-builtin-extensions.rkt"
         (only-in "../rackmac/eval.rkt" load-extension! extension-ref)
         (only-in "../rackmac/owner.rkt" unload-extension!)
         (only-in "../rackmac/settings.rkt" setting-set!))

;; A person's extension names the app as rackmac/...: the checkout on the collection path, as extension-api-test does.
(define-runtime-path root "..")
(current-library-collection-paths (cons root (current-library-collection-paths)))

(define lib-dir (make-temporary-directory "ext-api-loader-lib~a"))
(display-to-file "---\ntitle: Smith v. Jones\n---\n# Facts\n" (build-path lib-dir "Smith.md"))
(display-to-file "# Letter\n" (build-path lib-dir "Letter.md"))

(define probe-dir (make-temporary-directory "ext-api-libdoor~a"))
;; the probe's require form is built with format: migration-test's rule-6 grep reads a require form naming an extension
;; anywhere in this file, inside a string or a comment too, as a static require of it
(define probe-require (format "(~a rackmac/ext/library/api)" 'require))
(define (probe! name)
  (define f (build-path probe-dir (string-append name ".rkt")))
  (display-to-file (string-append "#lang racket/base\n" probe-require "\n"
                                  "(provide note? ready? titles)\n(define note? index-note?)\n"
                                  "(define (ready?) (library-index-ready?))\n"
                                  "(define (titles) (map index-note-title (library-index-notes)))\n")
                   f)
  (load-extension! f))

(with-builtin-extensions '(library)
  (setting-set! 'library-folders (list (path->string lib-dir)))
  (run-launch-handlers-of 'library 'launch-enable)         ; the index opens, as at launch
  (test-case "two extensions that require rackmac/ext/library/api read the one loaded Library and its open index"
    (define a (probe! "door-probe-a"))
    (define b (probe! "door-probe-b"))
    (check-not-false a "the first probe loads")
    (check-not-false b "the second probe loads")
    (let loop ([n 0]) (unless (or ((extension-ref a 'ready?)) (> n 500)) (sleep 0.02) (loop (add1 n))))
    (check-true ((extension-ref a 'ready?)) "the index finished its first pass")
    ;; index-note? has no contract, so it is one value however often it is imported
    (check-eq? (extension-ref a 'note?) (extension-ref b 'note?) "one instance of the Library's modules")
    (check-equal? ((extension-ref a 'titles)) '("Letter" "Smith v. Jones") "it reads the open index")
    (check-equal? ((extension-ref b 'titles)) ((extension-ref a 'titles)))
    (unload-extension! b)
    (unload-extension! a)))

(delete-directory/files probe-dir)
