#lang racket/base
;; The in-process half of tools/bench.rkt: run as `racket tools/bench-worker.rkt TREE` in a fresh process, with a
;; throwaway RACKMAC_HOME. It loads the app the way app.rkt's main does and prints one line per measurement:
;;   host MS             requiring Rally's host (rally/host/window.rkt: the window system, RALLY_HOST's backend)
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

(define h0 (current-inexact-milliseconds))
(dynamic-require (build-path tree "rally" "host" "window.rkt") #f)
(printf "host ~a\n" (ms-since h0))
(define app.rkt (build-path tree "rackmac" "app.rkt"))
(define t0 (current-inexact-milliseconds))
(dynamic-require app.rkt #f)
(printf "require ~a\n" (ms-since t0))
(printf "mem-core ~a\n" (mb))

(define eval.rkt (build-path tree "rackmac" "eval.rkt"))
(define rally-app.rkt (build-path tree "rackmac" "rally-app.rkt"))
;; the built-ins and the launch-enable point, as app.rkt's main loads them before the window
(define load-app-extensions! (dynamic-require rally-app.rkt 'load-app-extensions!))
((dynamic-require eval.rkt 'defer-builtins!))   ; as app.rkt's main: Word, Docling, Publishing wait (#618)
(define all-t0 (current-inexact-milliseconds))
(define gc0 (current-gc-milliseconds))
(void (load-app-extensions!))   ; one batch, as a launch loads them (a batch per built-in would build 18 namespaces)
(printf "builtins ~a\n" (ms-since all-t0))
(for ([t (in-list ((dynamic-require eval.rkt 'builtin-load-times)))])
  (printf "builtin ~a ~a\n" (car t) (real->decimal-string (cdr t) 1)))
(printf "builtins-gc ~a\n" (- (current-gc-milliseconds) gc0))
(printf "mem-builtins ~a\n" (mb))

;; The rest of a launch, as app.rkt's main does it: the window on one short note, then the person's customizations.
;;   window MS           open-rally-app on the note: the window, the note read and its view made
;;   documents MS        launch-documents! (init.rkt and the person's extensions)
;;   ready-at MS         the wall clock when that is done; tools/bench.rkt subtracts its spawn time (launch-ms)
;;   mem-launch MB       memory in use then, after a major collection
(define open-rally-app (dynamic-require rally-app.rkt 'open-rally-app))
(define launch-documents! (dynamic-require app.rkt 'launch-documents!))
(define note (build-path (find-system-path 'temp-dir) (format "rackmac-bench-~a.md" (current-milliseconds))))
(with-output-to-file note (lambda () (printf "# Bench\n\nA line.\n")))
(define w0 (current-inexact-milliseconds))
(void (open-rally-app note))   ; the built-ins are loaded already, as in app.rkt's main
(printf "window ~a\n" (ms-since w0))
(define d0 (current-inexact-milliseconds))
(launch-documents! '())
(printf "documents ~a\n" (ms-since d0))
(printf "ready-at ~a\n" (real->decimal-string (current-inexact-milliseconds) 1))
(printf "mem-launch ~a\n" (mb))
(define l0 (current-inexact-milliseconds))
(void ((dynamic-require eval.rkt 'load-deferred-builtins!)))
(printf "deferred ~a\n" (ms-since l0))
(delete-file note)
