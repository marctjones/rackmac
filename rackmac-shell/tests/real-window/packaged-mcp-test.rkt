#lang racket/base
;; The packaged program as Claude Code starts it (docs/CLAUDE-CODE.md), on GitHub's machines only: whether it answers on standard input and output. On Windows and
;; macOS it is a program without a terminal, which need not have any. RACKMAC_PACKAGE names the folder that tools/package/main.rkt wrote into. It opens no window;
;; RALLY_HOST has to be headless. Its other end is a stand-in for the connection of a running Rackmac, in the real folder, where the program looks.
(require "only-on-github.rkt" rackunit json racket/list
         (only-in "../../../rally/rally/main.rkt" screens) (only-in "../../../rally/rally/test.rkt" run-host-step!) (only-in "../../../rally/rally/door.rkt" door-close!)
         "../../application.rkt" "../../assistant-tool-list.rkt" (submod "../../rally-door.rkt" application))

(define package (path->complete-path (or (getenv "RACKMAC_PACKAGE") (error "RACKMAC_PACKAGE names no folder"))))
(define program
  (apply build-path package
         (case (system-type 'os) [(macosx) '("Rackmac.app" "Contents" "MacOS" "Rackmac")] [(windows) '("Rackmac" "Rackmac.exe")] [else '("Rackmac" "bin" "cl.skpt.rackmac")])))
(void (screens))      ; starts the headless host

;; The minutes are for a machine that hangs, not a limit on speed.
(define (until what ok?)
  (define end (+ (current-inexact-monotonic-milliseconds) 120000))
  (let loop ()
    (run-host-step! #:timeout 0.02)
    (cond [(ok?)] [(> (current-inexact-monotonic-milliseconds) end) (error 'until "waited in vain for ~a" what)] [else (loop)])))

(define-values (process out in _errors) (parameterize ([current-subprocess-custodian-mode 'kill]) (subprocess #f #f (current-error-port) program "--mcp")))
(define heard '())     ; the lines, the newest first
(void (thread (lambda () (for ([line (in-lines out 'any)]) (printf "~a\n" (if (> (string-length line) 300) (substring line 0 300) line)) (set! heard (cons line heard))))))
(define (rpc method params)
  (define before (length heard))
  (write-json (hasheq 'jsonrpc "2.0" 'id before 'method method 'params params) in) (newline in) (flush-output in)
  (until method (lambda () (> (length heard) before)))
  (hash-ref (string->jsexpr (first heard)) 'result))
(define (call name)
  (define r (rpc "tools/call" (hasheq 'name name 'arguments (hasheq))))
  (cons (hash-ref r 'isError) (hash-ref (first (hash-ref r 'content)) 'text)))

(test-case "the packaged program is the server: it answers, finds the connection, and ends with its input"
  (check-equal? (hash-ref (hash-ref (rpc "initialize" (hasheq 'protocolVersion "2025-06-18" 'capabilities (hasheq) 'clientInfo (hasheq 'name "claude-code" 'version "2"))) 'serverInfo) 'name) "rackmac")
  (check-not-false (member (listed-name (first claude-code-list)) (map (lambda (t) (hash-ref t 'name)) (hash-ref (rpc "tools/list" (hasheq)) 'tools))))
  (define off (call "list_documents"))
  (check-true (car off)) (check-regexp-match #rx"its connection is off" (cdr off))
  (define door
    (open-reading-door (lambda () '()) #:name application-name #:directory (doors-folder) #:ask (lambda (_name answer) (answer 'read))
                       #:requests (hash "list_documents" (cons 'read (lambda (_request) (hasheq 'text "a stand-in\u2019s \u201cn\u00e4me\u201d" 'error #f))))))
  (define on (call "list_documents"))
  (door-close! door)
  (check-false (car on)) (check-regexp-match #rx"a stand-in\u2019s \u201cn\u00e4me\u201d$" (cdr on))
  (close-output-port in)
  (until "its end" (lambda () (not (eq? (subprocess-status process) 'running))))
  (check-equal? (subprocess-status process) 0))
