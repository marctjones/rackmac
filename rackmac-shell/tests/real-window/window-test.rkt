#lang racket/base
;; Rackmac in a real window, on GitHub's machines only (rackmac #970, #971, #972). Each scene (scenes.rkt) is a run of Rackmac, a process of its own,
;; for a person whose folder is new or who was there before.
(require "only-on-github.rkt" rackunit compiler/find-exe racket/file racket/runtime-path racket/system
         (only-in "../../../rally/rally/platform/paths.rkt" app-dirs-data app-paths) "screen.rkt")

(define-runtime-path rackmac.rkt "rackmac.rkt")
(define (new-person) (make-temporary-directory "person-~a"))

;; Runs the scene, and gives what it ended with; #f when it did not end in five minutes, and was killed. until: a file whose coming ends it
;; at once, as a power cut would; the result is then 'killed.
(define (play person scene #:until [sign #f] #:files [files '()])
  (define variables (environment-variables-copy (current-environment-variables)))
  (environment-variables-set! variables #"RACKMAC_TEST_PERSON" (path->bytes person))
  (define-values (run out in _errors)
    (parameterize ([current-environment-variables variables] [current-subprocess-custodian-mode 'kill])
      (apply subprocess (current-output-port) #f (current-error-port) (find-exe) rackmac.rkt (symbol->string scene) files)))
  (close-output-port in)
  (define end (+ (current-inexact-monotonic-milliseconds) (* 5 60000)))
  (let loop ()
    (cond [(sync/timeout 0.1 run) (subprocess-status run)]
          [(and sign (file-exists? sign)) (stop! run) 'killed]
          [(> (current-inexact-monotonic-milliseconds) end) (stop! run) #f]
          [else (loop)])))
(define (stop! run) (subprocess-kill run #t) (sync run))

;; Nobody here holds the process that Rackmac started, and it would keep the log open. Gives whether there was one to end.
(define (end-safe-mode!)
  (if (eq? (system-type 'os) 'windows)
      (system* (find-executable-path "powershell.exe") "-NoProfile" "-Command"
               ;; by its window, since Racket's own start cuts what the system knows of its arguments
               (string-append "$p = Get-Process | Where-Object { $_.MainWindowTitle -like '*(Safe Mode)*' };"
                              "if (-not $p) { exit 1 }; $p | Stop-Process -Force; exit 0"))
      (system* (find-executable-path "pkill") "-9" "-f" "main.rkt --safe")))

(test-case "Rackmac starts with its start screen, and shows a document of each format"
  (check-equal? (play (new-person) 'show) 0))

(test-case "what was computed in the background reaches the window"
  (check-equal? (play (new-person) 'news) 0))

(test-case "what is typed is there, is saved, is taken back and brought back, and goes over the clipboard"
  (check-equal? (play (new-person) 'edit) 0))

(test-case "Emacs's shortcuts, chosen in Settings, are heard in the text and in the menus"
  (check-equal? (play (new-person) 'emacs-keys) 0))

(test-case "the menus and the toolbar do what they say"
  (check-equal? (play (new-person) 'menus) 0))

(test-case "a click places the caret, two choose a word, a drag chooses text, tabs come to the front, and the wheel scrolls"
  (check-equal? (play (new-person) 'mouse) 0))

(test-case "a table in a note is typed in, cell by cell, and saved"
  (check-equal? (play (new-person) 'table) 0))

(test-case "a slide show goes on by the keyboard and a click, and Escape ends it"
  (check-equal? (play (new-person) 'slides) 0))

(test-case "the slides of a note are typed on, added and changed where they show, and the note is saved with it"
  (check-equal? (play (new-person) 'note-slides) 0))

(test-case "Find a Command runs one, and closing asks about unsaved text"
  (check-equal? (play (new-person) 'finding) 0))

(test-case "a command that reads a file elsewhere asks first; Return and Escape refuse, Allow does it, and Tools > Parts says how often"
  (check-equal? (play (new-person) 'permission) 0))

(test-case "names are offered while a program is typed, and Return takes one"
  (check-equal? (play (new-person) 'names) 0))

(test-case "the system's spelling checker marks words, and the menu of a right click corrects one"
  (check-equal? (play (new-person) 'spelling) 0))

(test-case "Today shows the tasks of a folder of notes, and a click on a box does one"
  (check-equal? (play (new-person) 'today) 0))

(test-case "the assistant changes the note while it answers, with marks, and Undo Changes takes the whole request back"
  (check-equal? (play (new-person) 'assistant) 0))

(test-case "the assistant changes a Word document, with marks; Undo Changes brings back its words and formatting, and what is saved has the change"
  (check-equal? (play (new-person) 'assistant-word) 0))

(test-case "the assistant changes cells of a spreadsheet, with marks; Undo Changes takes them back, and what is saved has the change"
  (check-equal? (play (new-person) 'assistant-sheet) 0))

(test-case "Control with Tab goes round the tabs, and the Window menu has them"
  (check-equal? (play (new-person) 'tabs) 0))

(test-case "a click with the command key follows a link"
  (check-equal? (play (new-person) 'link) 0))

(unless (eq? (system-type 'os) 'macosx)
  (test-case "a file that is dropped on the window from another program opens"
    (check-equal? (play (new-person) 'dropped) 0)))

(test-case "the next start brings back the tabs"
  (define person (new-person))
  (check-equal? (play person 'leave) 0)
  (check-equal? (play person 'return) 0))

(test-case "work that was not saved when Rackmac was killed is offered at the next start"
  (define person (new-person))
  (check-equal? (play person 'killed #:until (build-path person "kill-me")) 'killed)
  (check-equal? (play person 'recovered) 0))

;; The run in safe mode is Rackmac's own, with this machine's folders and not the person's: it is over with its start when its mark has come and gone.
(test-case "Restart in Safe Mode ends this run and starts another, which shows its window"
  (define mark (build-path (app-dirs-data (app-paths "Rackmac")) "starting"))
  (check-equal? (play (new-person) 'restart) 0)
  (define (wait what ok?)
    (define end (+ (current-inexact-monotonic-milliseconds) (* 5 60000)))
    (let loop () (cond [(ok?) (void)] [(> (current-inexact-monotonic-milliseconds) end) (fail what)] [else (sleep 0.05) (loop)])))
  (wait "the start in safe mode did not begin" (lambda () (file-exists? mark)))
  (wait "the start in safe mode did not finish" (lambda () (not (file-exists? mark))))
  (picture! (build-path (getenv "RACKMAC_TEST_PICTURES") "safe-mode.png"))
  (check-true (end-safe-mode!) "it was still running"))
