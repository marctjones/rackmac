#lang racket/base
;; tools/move-feature.rkt on a fixture checkout (a temporary git repository): what rule 7's generated commit does, and
;; that a second run changes nothing.
(require rackunit racket/file racket/port racket/system racket/string racket/runtime-path
         (only-in "../tools/move-feature.rkt" move-feature! root))

(define-runtime-path tool-file "../tools/move-feature.rkt")
(define dir (make-temporary-directory "move-feature~a"))
(define (put! rel . lines) (make-parent-directory* (build-path dir rel))
  (display-to-file (string-join lines "\n") (build-path dir rel) #:exists 'truncate))
(define (get rel) (file->string (build-path dir rel)))
(define (git . args)
  (define out (open-output-string))
  (parameterize ([current-directory dir] [current-output-port out] [current-error-port out])
    (apply system* (find-executable-path "git") args))
  (get-output-string out))
(define (quietly thunk) (parameterize ([current-output-port (open-output-nowhere)]) (thunk)))

(put! "main.rkt" "#lang racket/base" "(require \"rackmac/app.rkt\")")
(put! "rackmac/app.rkt" "#lang racket/base"
      "(require \"editor.rkt\"   ; the core"
      "         \"a.rkt\"        ; feature a"
      "         \"code/colorers.rkt\""
      "         \"editor.rkt\" \"b.rkt\""
      "         \"library/sidebar.rkt\""
      "         \"ui/sidebar.rkt\")")
(put! "rackmac/editor.rkt" "#lang racket/base")
(put! "rackmac/a.rkt" "#lang racket/base"
      ";; a.rkt needs b.rkt (a comment, left as it is)"
      "(require racket/runtime-path \"editor.rkt\" \"b.rkt\" \"../rackmac-markdown/main.rkt\" (submod \"b.rkt\" t))"
      "(define-runtime-path worker \"a-worker.rkt\")"
      "(define (go) (dynamic-require (build-path worker 'up \"b.rkt\") #f) (dynamic-require 'rackmac/b #f))")
(put! "rackmac/b.rkt" "#lang racket/base" "(require \"editor.rkt\")")
(put! "rackmac/a-worker.rkt" "#lang racket/base")
(put! "rackmac/code/colorers.rkt" "#lang racket/base" "(require \"../editor.rkt\")")
(put! "rackmac/library/sidebar.rkt" "#lang racket/base" "(require \"../editor.rkt\" \"../ui/sidebar.rkt\")")
(put! "rackmac/ui/sidebar.rkt" "#lang racket/base" "(require \"../editor.rkt\")")
(put! "rackmac/compiled/eval_rkt.zo" "stale")
(put! "rackmac/compiled/a_rkt.zo" "stale")
(put! "rackmac-markdown/main.rkt" "#lang racket/base")
(put! "tests/a-test.rkt" "#lang racket/base"
      "(require racket/runtime-path \"../rackmac/a.rkt\" rackmac/b)"
      "(define-runtime-path w \"../rackmac/a-worker.rkt\")"
      "(define allowed '(\"code/colorers.rkt\"))"
      "(define ext-text \"(require rackmac/b)\")"
      "(define top \"/main.rkt\")   ; an absolute .rkt string: the old-path check must not raise on it")
(put! "tools/bench.rkt" "#lang racket/base" "(require \"../rackmac/code/colorers.rkt\")")
(void (git "init" "-q") (git "add" "-A") (git "-c" "user.name=t" "-c" "user.email=t@t" "commit" "-qm" "fixture"))

(test-case "two files that would land on one name are refused"
  (parameterize ([root dir])
    (check-exn #rx"two files would land" (lambda () (move-feature! "lib" '("library/sidebar.rkt" "ui/sidebar.rkt")))))
  (check-true (file-exists? (build-path dir "rackmac/ui/sidebar.rkt")) "nothing moved"))

(define ok1 (parameterize ([root dir])
              (quietly (lambda () (move-feature! "feat" '("a.rkt" "b.rkt" "a-worker.rkt" "code/colorers.rkt"))))))
(define ok2 (parameterize ([root dir])
              (quietly (lambda () (move-feature! "lib" '("library/sidebar.rkt" "ui/sidebar.rkt:ui/sidebar.rkt"))))))

(test-case "the files move, keeping or dropping a subfolder as asked"
  (check-true ok1) (check-true ok2)
  (for ([f '("rackmac/ext/feat/a.rkt" "rackmac/ext/feat/b.rkt" "rackmac/ext/feat/a-worker.rkt"
             "rackmac/ext/feat/colorers.rkt" "rackmac/ext/lib/sidebar.rkt" "rackmac/ext/lib/ui/sidebar.rkt")])
    (check-true (file-exists? (build-path dir f)) f))
  (check-false (file-exists? (build-path dir "rackmac/a.rkt")))
  (check-regexp-match #rx"R. rackmac/a.rkt -> rackmac/ext/feat/a.rkt" (git "status" "--short") "a git rename"))

(test-case "a moved file's own paths: siblings that moved with it, the core, a library beside rackmac/, runtime paths"
  (define a (get "rackmac/ext/feat/a.rkt"))
  (check-regexp-match (regexp-quote "\"../../editor.rkt\" \"b.rkt\" \"../../../rackmac-markdown/main.rkt\" (submod \"b.rkt\" t)") a)
  (check-regexp-match (regexp-quote "(define-runtime-path worker \"a-worker.rkt\")") a)
  (check-regexp-match (regexp-quote "(dynamic-require 'rackmac/ext/feat/b #f)") a "the collection form")
  (check-regexp-match (regexp-quote ";; a.rkt needs b.rkt (a comment") a "comments are left")
  (check-regexp-match (regexp-quote "(require \"../../editor.rkt\")") (get "rackmac/ext/feat/colorers.rkt") "a dropped subfolder")
  (check-regexp-match (regexp-quote "(require \"../../../editor.rkt\")") (get "rackmac/ext/lib/ui/sidebar.rkt") "a kept one")
  (check-regexp-match (regexp-quote "(require \"../../editor.rkt\" \"ui/sidebar.rkt\")") (get "rackmac/ext/lib/sidebar.rkt")
                      "the same base name in two places"))

(test-case "the requirers: tests and tools by path and by collection, define-runtime-path; app.rkt's lines go"
  (define t (get "tests/a-test.rkt"))
  (check-regexp-match (regexp-quote "\"../rackmac/ext/feat/a.rkt\" rackmac/ext/feat/b)") t)
  (check-regexp-match (regexp-quote "(define-runtime-path w \"../rackmac/ext/feat/a-worker.rkt\")") t)
  (check-regexp-match (regexp-quote "\"(require rackmac/ext/feat/b)\"") t "a collection name inside a string")
  (check-regexp-match (regexp-quote "'(\"code/colorers.rkt\")") t "a path relative to something else is not touched")
  (check-regexp-match (regexp-quote "\"../rackmac/ext/feat/colorers.rkt\"") (get "tools/bench.rkt"))
  (check-equal? (get "rackmac/app.rkt")
                (string-append "#lang racket/base\n(require \"editor.rkt\"   ; the core\n"
                               "         \"editor.rkt\" \n" "         )\n")))

(test-case "main.rkt and load-order, written once; stale compiled files deleted"
  (define m (get "rackmac/ext/feat/main.rkt"))
  (check-regexp-match (regexp-quote "(require \"a.rkt\"\n         \"b.rkt\"\n         \"a-worker.rkt\"\n         \"colorers.rkt\")") m)
  (check-regexp-match (regexp-quote "(define priority 100)") m)
  (check-false (file-exists? (build-path dir "rackmac/compiled/eval_rkt.zo")))
  (check-false (file-exists? (build-path dir "rackmac/compiled/a_rkt.zo"))))

(test-case "a second run changes nothing"
  (git "add" "-A") (git "-c" "user.name=t" "-c" "user.email=t@t" "commit" "-qm" "moved")
  (define again (parameterize ([root dir])
                  (quietly (lambda () (move-feature! "feat" '("a.rkt" "b.rkt" "a-worker.rkt" "code/colorers.rkt"))))))
  (check-true again)
  (check-equal? (git "status" "--short") ""))

(test-case "the old-path check fails on an old path left in code, and lists one relative to something else"
  (put! "tests/late-test.rkt" "#lang racket/base" "(require \"../rackmac/b.rkt\")")
  (define out (open-output-string))
  (define ok (parameterize ([root dir] [current-output-port out])
               (move-feature! "feat" '("a.rkt" "b.rkt" "a-worker.rkt" "code/colorers.rkt"))))
  (check-true ok "rewritten on this run, so nothing is left")
  (check-regexp-match #rx"fix by hand[^\n]*code/colorers.rkt" (get-output-string out)))

(test-case "the command line exits non-zero when a step raises"
  (define tool (path->string tool-file))
  (define err (open-output-string))
  (define code (parameterize ([current-output-port (open-output-nowhere)] [current-error-port err])
                 (system*/exit-code (find-executable-path "racket") tool "--root" (path->string dir) "feat" "no-such-file.rkt")))
  (check-not-equal? code 0 (get-output-string err)))

(delete-directory/files dir)
