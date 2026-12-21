#lang racket/base
;; Hardening item 8 (F6's leak test; docs/PLAN-2026-12-20-BETTER-EMACS.md, stage A2): after an extension
;; unloads, nothing of it stays reachable. The registries' counts (F6) say every registration was undone;
;; this asks the garbage collector itself. A weak box holds the extension's record and a value of its own;
;; once the extension unloads and three major collections run, both must be gone. Something that still
;; holds them (a registry entry left behind, a closure in a core table, a thread) fails it.
(require "no-front.rkt")   ; first: GUI tests must never take keyboard focus
(require "isolated-home.rkt")   ; second: before any ../rackmac module reads a setting
(require rackunit racket/file racket/path racket/runtime-path
         "../rackmac/command.rkt" "../rackmac/eval.rkt" "../rackmac/owner.rkt" "../rackmac/hook.rkt")

(define-runtime-path root "..")
(current-library-collection-paths (cons root (current-library-collection-paths)))   ; #lang rackmac

(define home (make-temporary-file "rackmac-home~a" 'directory))
(void (putenv "RACKMAC_HOME" (path->string home)))
(define (write! rel . lines)
  (define p (build-path home rel))
  (make-directory* (path-only p))
  (display-to-file (apply string-append lines) p #:exists 'truncate))

;; An extension that registers through the main doors: a command, a hook, a wrap of a core command, a
;; Language, and a command whose body adds a hook after the load (hardening 10). `payload` is its own value.
(write! "ext/leak-probe.rkt"
        "#lang rackmac\n"
        "(define payload (make-vector 100000 'probe))\n(provide payload)\n"
        "(define-command (leak-probe-cmd) #:menu #f (vector-length payload))\n"
        "(declare-hook! 'leak-probe-hook '() \"a probe hook\")\n(declare-hook! 'leak-probe-later '() \"a probe hook\")\n"
        "(add-hook! 'leak-probe-hook (lambda () (vector-ref payload 0)))\n"
        "(wrap-command! 'leak-core-cmd (lambda (next) (vector-ref payload 0) (next)))\n"
        "(define-mode leak-probe-mode #:label \"Leak Probe\" #:parent 'text-mode #:files '(\"*.leakprobe\"))\n"
        "(define-command (leak-probe-later) #:menu #f (add-hook! 'leak-probe-later (lambda () payload)))\n")

(define-command (leak-core-cmd) #:menu #f (void))

;; Loads the probe, uses it, and answers weak boxes on its record and its payload; no strong reference
;; leaves this function.
(define (load-and-use!)
  (load-init!)
  (define e (findf (lambda (e) (equal? (extension-name e) "leak-probe")) (loaded-extensions)))
  (check-not-false e "the probe loaded")
  (run-command 'leak-probe-cmd)
  (run-command 'leak-probe-later)
  (run-command 'leak-core-cmd)
  (run-hook 'leak-probe-hook)
  (values (make-weak-box e) (make-weak-box (extension-ref "leak-probe" 'payload))))

(define (collect!) (for ([_ 3]) (collect-garbage 'major)))

(test-case "an unloaded extension's record and values are collected"
  (define-values (record payload) (load-and-use!))
  (collect!)
  (check-not-false (weak-box-value payload) "while loaded, the payload is held (the check can see a leak)")
  (unload-all-extensions!)
  (check-false (find-command 'leak-probe-cmd))
  (collect!)
  (check-false (weak-box-value payload) "the extension's own value is gone")
  (check-false (weak-box-value record) "and so is its record"))
