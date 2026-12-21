#lang racket/base
;; The in-process half of tools/bench.rkt: run as `racket tools/bench-worker.rkt TREE` in a fresh process, with a
;; throwaway RACKMAC_HOME. It loads the app the way main.rkt does and prints one line per measurement:
;;   gui MS              requiring racket/gui/base (Racket's own GUI library, before any of Rackmac)
;;   require MS          requiring rackmac/app.rkt after it (the core and the libraries it names), compiled code only
;;   mem-core MB         memory in use after that, after a major collection
;;   builtins MS         loading the built-ins a launch loads, in one batch: those that load on first use (#618) wait
;;   builtin NAME MS     each one's share of that (eval.rkt's builtin-load-times), in load order
;;   builtins-gc MS      of which the garbage collector's time (a major collection lands on whichever built-in is loading)
;;   mem-builtins MB     memory in use after the built-ins, after a major collection
;;   deferred MS         after the launch is ready: loading those that waited (app.rkt queues it after the first paint)
(require "../tests/no-front.rkt")   ; first: never take keyboard focus
(require racket/path)

(define tree (path->complete-path (vector-ref (current-command-line-arguments) 0)))
(current-library-collection-paths (cons tree (current-library-collection-paths)))   ; as main.rkt does

(define (ms-since t0) (real->decimal-string (- (current-inexact-milliseconds) t0) 1))
(define (mb) (collect-garbage) (collect-garbage)
  (real->decimal-string (/ (current-memory-use) 1048576.0) 1))

(define g0 (current-inexact-milliseconds))
(dynamic-require 'racket/gui/base #f)
(printf "gui ~a\n" (ms-since g0))
(define t0 (current-inexact-milliseconds))
(dynamic-require (build-path tree "rackmac" "app.rkt") #f)
(printf "require ~a\n" (ms-since t0))
(printf "mem-core ~a\n" (mb))

(define eval.rkt (build-path tree "rackmac" "eval.rkt"))
(define load-builtin-extensions! (dynamic-require eval.rkt 'load-builtin-extensions!))
((dynamic-require eval.rkt 'defer-builtins!))   ; as app.rkt's main: Word, Docling, Publishing wait (#618)
(define all-t0 (current-inexact-milliseconds))
(define gc0 (current-gc-milliseconds))
(void (load-builtin-extensions!))   ; one batch, as a launch loads them (a batch per built-in would build 18 namespaces)
(printf "builtins ~a\n" (ms-since all-t0))
(for ([t (in-list ((dynamic-require eval.rkt 'builtin-load-times)))])
  (printf "builtin ~a ~a\n" (car t) (real->decimal-string (cdr t) 1)))
(printf "builtins-gc ~a\n" (- (current-gc-milliseconds) gc0))
(printf "mem-builtins ~a\n" (mb))

;; The rest of a launch, as app.rkt's main does it: the window (built, never shown) and one note opened.
;;   window MS           make-main-frame
;;   documents MS        launch-documents! with one short note (init.rkt and the person's extensions included)
;;   ready-at MS         the wall clock when that is done; tools/bench.rkt subtracts its spawn time (launch-ms)
(define make-main-frame (dynamic-require (build-path tree "rackmac" "frame.rkt") 'make-main-frame))
(define launch-documents! (dynamic-require (build-path tree "rackmac" "app.rkt") 'launch-documents!))
(define w0 (current-inexact-milliseconds))
(void (make-main-frame))
(printf "window ~a\n" (ms-since w0))
(define note (build-path (find-system-path 'temp-dir) (format "rackmac-bench-~a.md" (current-milliseconds))))
(with-output-to-file note (lambda () (printf "# Bench\n\nA line.\n")))
(define d0 (current-inexact-milliseconds))
(launch-documents! (list (path->string note)))
(printf "documents ~a\n" (ms-since d0))
(printf "ready-at ~a\n" (real->decimal-string (current-inexact-milliseconds) 1))
(define l0 (current-inexact-milliseconds))
((dynamic-require eval.rkt 'load-deferred-builtins!))
(printf "deferred ~a\n" (ms-since l0))
(delete-file note)
