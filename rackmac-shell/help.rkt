#lang racket/base
;; What the menu Help opens (rackmac #968): a note to practise in, and the guide by task. Both are Markdown files in the folder help, and open as
;; copies, so nobody changes the files themselves. The guide can only be read.
;;
;; The files write a key as on a Mac, with Cmd and Option; on another system it is shown with Ctrl and Alt.
(require racket/contract/base racket/file racket/runtime-path racket/string
         (only-in "../rally/rally/main.rkt" action action? call-soon)
         "../rackmac-kernel/main.rkt" "files.rkt" "stop.rkt" "workspace.rkt")
(provide (contract-out
          [get-started-action (-> action?)]
          [keys-for (-> symbol? string? string?)]))      ; the text with the keys of this system, as system-type names it

(define-runtime-path texts "help")

(define (keys-for system text)
  (if (eq? system 'macosx)
      text
      (for/fold ([text text]) ([from (in-list '("Shift+Cmd+" "Option+Cmd+" "Cmd+" "Cmd-click" "Option+"))] [to (in-list '("Ctrl+Shift+" "Ctrl+Alt+" "Ctrl+" "Ctrl-click" "Alt+"))])
        (string-replace text from to))))

(define (open-text! name file #:to-read? to-read?)
  (define text (keys-for (system-type 'os) (file->string (build-path texts file))))
  (void (open-copy! name (string->bytes/utf-8 text) #:to-read? to-read?)))

(define-command (get-started)
  #:title "&Get Started" #:help "Opens a note to practise in, with a few things to try." #:repeatable? #f
  (call-soon (lambda () (open-text! "Get Started.md" "get-started.md" #:to-read? #f))))
(define-command (read-guide)
  #:title "Rackmac Gu&ide" #:help "Opens the guide: short answers, by task." #:repeatable? #f
  (call-soon (lambda () (open-text! "Rackmac Guide.md" "guide.md" #:to-read? #t))))

(define (action-for command title) (action command title #:run (lambda () (void (run-from-window! #f command)))))
(define (get-started-action) (action-for 'get-started "&Get Started"))
(add-way-out! get-started-action)
(add-way-out! (lambda () (action-for 'read-guide "Rackmac Gu&ide")))
