#lang racket/base
;; Format libraries and shared models stand on their own (rackmac#727; design "Format libraries, shared
;; models, one editor per model", layer 1 and 2). Each package may require only the
;; packages its row below names: never gui-lib, never ffi/unsafe/objc, never the editor, and
;; draw-lib only where a row says so. A format library may also require the one model it maps to, once
;; its lens exists. The package's info.rkt must not declare more than its row allows either, so a
;; package installed alone (raco pkg install ./rackmac-flow) needs nothing it does not name.
;;
;; tools/layers.rkt states the layers of the whole checkout (text, models, libs ...); this test is the
;; per-package rule of the format split, which the layers cannot say (they know no packages).
;;
;; Requires are read from the compiled modules (tools/layers.rkt's module-requires), so `raco make` the
;; libraries first. Tests and benchmarks are not runtime code and are not checked here.
(require rackunit racket/list racket/string racket/path setup/getinfo setup/dirs pkg/path syntax/modresolve
         "../tools/layers.rkt")

;; (package allowed-packages exceptions). exceptions: (file package issue): one module of the package that
;; may require one more package until the issue moves it out.
(define packages
  '(("rackmac-flow"     ("base") ())
    ("rackmac-slides"   ("base" "rackmac-flow") ())
    ("rackmac-lens"     ("base") ())
    ;; the new core (docs/KERNEL.md §1); rackmac-kernel/tests/layering-test.rkt holds the order of its modules
    ("rackmac-kernel"   ("base" "rally-text") ())
    ("rackmac-docx"     ("base") ())
    ("rackmac-code"     ("base" "syntax-color-lib") ())
    ("rackmac-llm"      ("base") ())
    ("rackmac-compound" ("base") ())
    ("rackmac-old-office" ("base" "rackmac-compound" "rackmac-docx" "rackmac-sheets" "rackmac-flow" "rackmac-slides" "rackmac-pptx" "rackmac-svg") ())
    ("rackmac-docling"  ("base") ())
    ("rackmac-iwork"    ("base" "rackmac-docx" "rackmac-sheets" "rackmac-flow" "rackmac-slides" "rackmac-pptx") ())
    ("rackmac-mail"     ("base" "rackmac-compound") ())
    ("rackmac-pdf"      ("base") ())
    ("rackmac-svg"      ("base" "rackmac-docx") ())
    ("rackmac-sheets"   ("base" "rackmac-docx" "rackmac-svg") ())
    ("rackmac-pptx"     ("base" "rackmac-docx" "rackmac-sheets" "rackmac-flow" "rackmac-slides" "rackmac-svg") ())
    ("rackmac-odf"      ("base" "rackmac-docx" "rackmac-sheets" "rackmac-flow" "rackmac-slides" "rackmac-svg") ())
    ("rackmac-rtf"      ("base" "rackmac-docx" "rackmac-svg") ())
    ;; layout.rkt and pdf.rkt are a renderer, not the format: #734 moves them to the flowing-text renderer
    ("rackmac-markdown" ("base" "rally-text" "rackmac-flow") (("pdf.rkt" "draw-lib" 734) ("layout.rkt" "draw-lib" 734)))
    ("rackmac-mdslides" ("base" "rackmac-markdown" "rackmac-flow" "rackmac-slides") ())))

;; Never, whatever the row says.
(define forbidden-modules '("ffi/unsafe/objc" "ffi/objc"))

;; The package a library require (a module path string such as "racket/list") comes from.
(define collects-dirs (map simple-form-path (get-collects-search-dirs)))
(define (library-package r)
  (cond
    [(regexp-match? #rx"^#%" r) "base"]
    [else
     (define p (with-handlers ([exn:fail? (lambda (_) #f)]) (resolve-module-path (string->symbol r) #f)))
     (define file (if (and (pair? p) (eq? (car p) 'submod)) (cadr p) p))
     (cond
       [(not p) (format "a module that does not resolve here (~a)" r)]
       [(not (path? file)) "base"]
       [(not (or (file-exists? file) (file-exists? (path-replace-extension file #".ss"))))
        (format "a module that is not installed here (~a)" r)]
       [(path->pkg file) => values]
       [(for/or ([d (in-list collects-dirs)]) (string-prefix? (path->string (simple-form-path file)) (path->string d))) "base"]
       [else (format "an unknown package (~a)" file)])]))

;; The package a checkout file belongs to: its top directory, but rally/rally-text/, the text model, and rally/text, its public module, are told apart
;; from the rest of Rally: a library may use it and no more of Rally.
(define (checkout-package rel)
  (define parts (string-split rel "/"))
  (if (or (string-prefix? rel "rally/rally-text/") (equal? rel "rally/rally/text.rkt")) "rally-text" (car parts)))

;; Why one require of the module `rel` (in package `pkg`) breaks the row, or #f.
(define (require-problem pkg allowed exceptions rel r)
  (define file (file-name-from-path rel))
  (define (excepted? p) (for/or ([e (in-list exceptions)])
                          (and (equal? (path->string file) (first e)) (equal? p (second e)))))
  (cond
    [(and (string? r) (member r forbidden-modules)) (format "~a requires ~a, the macOS bridge" rel r)]
    [(string? r)
     (define p (library-package r))
     (and (not (member p allowed)) (not (excepted? p))
          (format "~a requires ~a, from ~a, which ~a's row does not allow" rel r p pkg))]
    [(checkout-file? r)
     (define p (checkout-package (relative-to-root r)))
     (and (not (equal? p pkg)) (not (member p allowed))
          (format "~a requires ~a: ~a may not require ~a" rel (relative-to-root r) pkg p))]
    [else #f]))

(for ([row (in-list packages)])
  (define-values (pkg allowed exceptions) (apply values row))
  (test-case (format "~a requires only what its row allows" pkg)
    (define problems
      (for*/list ([p (in-list (source-files))]
                  [rel (in-value (relative-to-root p))]
                  #:when (string-prefix? rel (string-append pkg "/"))
                  [r (in-list (module-requires p))]
                  [why (in-value (require-problem pkg allowed exceptions rel r))]
                  #:when why)
        why))
    (check-equal? problems '()))
  (test-case (format "~a's info.rkt declares only what its row allows" pkg)
    (define info (get-info/full (build-path repo-root pkg)))
    (define deps (for/list ([d (in-list ((or info (lambda _ '())) 'deps (lambda () '())))])
                   (if (pair? d) (car d) d)))
    ;; rally-text ships inside the rally package until Rally's repository splits (rally #1)
    (define extra (append (if (member "rally-text" allowed) '("rally") '()) (map second exceptions)))
    (check-equal? (filter (lambda (d) (not (or (member d allowed) (member d extra)))) deps) '()
                  (format "~a declares a dependency its row does not allow" pkg))))

(test-case "every library and model has a row"
  ;; rally/ is a library root too, but the GUI toolkit (its own repository, with its own layering test), not a format
  (for ([lib (in-list lib-roots)] #:unless (equal? lib "rally"))
    (check-not-false (assoc lib packages) (format "~a has no row in this test" lib))))

(test-case "the rule catches what it is for"
  (check-not-false (require-problem "rackmac-flow" (list "base") (list) "rackmac-flow/x.rkt" "racket/gui/base"))
  (check-regexp-match #rx"macOS bridge" (require-problem "rackmac-flow" '("base") '() "rackmac-flow/x.rkt" "ffi/unsafe/objc"))
  (check-regexp-match #rx"may not require rackmac-shell$"
                      (require-problem "rackmac-flow" '("base") '() "rackmac-flow/x.rkt"
                                       (simple-form-path (build-path repo-root "rackmac-shell" "main.rkt"))))
  (check-false (require-problem "rackmac-markdown" '("base") '(("pdf.rkt" "draw-lib" 734)) "rackmac-markdown/pdf.rkt" "racket/draw"))
  (check-false (require-problem "rackmac-flow" '("base") '() "rackmac-flow/x.rkt" "racket/list")))
