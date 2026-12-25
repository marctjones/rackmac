#lang racket/base
;; Starts a program of the person's in the system's own terminal (rackmac #904), where it has their full rights; there is no terminal in Rackmac (docs/DECISIONS.md,
;; entry 35). Whoever calls this has asked them first (code-question.rkt).
;; On macOS and Linux the terminal is given a small script that is written here, with every name in quotes, so that no name of a file is ever read as a command.
(require racket/contract/base racket/file racket/list racket/path)
(provide
 (contract-out
  ;; program, its arguments, and the folder that it starts in. Raises in words for the person when there is no terminal.
  [run-in-terminal! (-> path? (listof (or/c string? path?)) path? any)]
  [run-in-terminal-with! (-> procedure? void?)]                                      ; a stand-in, for the tests
  [start-script (-> path? path? (listof (or/c string? path?)) path? bytes?)]))       ; what the terminal gets: its own place first, then as above

(define (quoted v)
  (bytes-append #"'" (regexp-replace* #rx#"'" (if (path? v) (path->bytes v) (string->bytes/utf-8 v)) (lambda (_) #"'\\''")) #"'"))
(define (start-script itself program arguments folder)
  (define command (apply bytes-append (add-between (map quoted (cons program arguments)) #" ")))
  (bytes-append #"#!/bin/sh\n"
                ;; a script that is running can be deleted, and nobody else would
                #"rm -f " (quoted itself) #"\nrmdir " (quoted (path-only itself)) #"\n"
                #"cd " (quoted folder) #" || exit 1\n"
                command #"\n"
                #"printf '\\nThe script has ended. Press Return.\\n'\nread -r _\n"))

;; Terminals of Linux, each with what comes before a command. The first is the one that the person chose, where a system has it.
(define terminals
  '(("xdg-terminal-exec") ("ptyxis" "--") ("kgx" "--") ("gnome-terminal" "--") ("konsole" "-e") ("xfce4-terminal" "-x") ("xterm" "-e")))

(define (launch! program arguments folder)
  (case (system-type)
    ;; The system gives a program of the console a window of its own. No shell reads the names, and none has a " in it there.
    [(windows)
     (define (said v) (let ([s (if (path? v) (path->string v) v)]) (if (path? v) (string-append "\"" s "\"") s)))
     (void (shell-execute "open" (path->string program) (apply string-append (add-between (map said (cons "-i" arguments)) " ")) folder 'sw_shownormal))]
    [else
     (define found (and (not (eq? (system-type) 'macosx))
                        (for/or ([t (in-list terminals)]) (let ([exe (find-executable-path (first t))]) (and exe (cons exe (rest t)))))))
     (unless (or found (eq? (system-type) 'macosx)) (raise-user-error "No terminal was found on this computer."))
     (define script (build-path (make-temporary-directory "rackmac-terminal-~a") "Rackmac.command"))
     (call-with-output-file script #:permissions #o700 (lambda (out) (void (write-bytes (start-script script program arguments folder) out))))
     (if found
         (start! (first found) (append (rest found) (list "/bin/sh" script)))
         (start! (string->path "/usr/bin/open") (list "-a" "Terminal" script)))]))
;; It goes on when Rackmac ends, and what it says goes nowhere.
(define (start! exe arguments)
  (define-values (in out) (values (open-input-file "/dev/null") (open-output-file "/dev/null" #:exists 'append)))
  (define-values (_program _out _in _err)
    (parameterize ([current-subprocess-custodian-mode #f]) (apply subprocess out in out exe arguments)))
  (close-input-port in)
  (close-output-port out))

(define launcher launch!)      ; no parameter: the window's callbacks would not see a test's
(define (run-in-terminal! program arguments folder) (launcher program arguments folder))
(define (run-in-terminal-with! proc) (set! launcher proc))
