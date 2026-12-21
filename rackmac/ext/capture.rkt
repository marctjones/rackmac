#lang racket/base
;; Quick Capture: put a thought down in seconds, from any document, without leaving it (the
;; developers-and-modes plan, B1). One shortcut asks for a line of text and adds it to the end of the
;; Inbox note in the first Library folder, as a checklist item by default, so it shows up in Today.
;; The Inbox is an ordinary Markdown note (`Inbox.md`), made the first time with a heading.
;;
;; When the Inbox is open in a tab the line goes into that tab (one Undo takes it back) and the tab is
;; left for the person to save, as any edit is; otherwise it is appended to the file on disk and the
;; Library index notices the change as it notices any other.
;;
;; Written as an outside author would: rackmac/api, the Library's door and Racket's own libraries
;; (tests/capture-test.rkt checks the imports).
(require racket/file racket/path racket/string
         "../api.rkt"                         ; an outside extension writes (require rackmac/api)
         "library/api.rkt")                   ; ... and (require rackmac/ext/library/api)

(provide capture-line inbox-path capture!)

(declare-extension! #:name "Quick Capture" #:version "0.1" #:requires-api 1
                    #:doc "Add a line to your Inbox note from anywhere, in seconds.")

(define-setting capture-inbox-name
  #:contract (lambda (v) (and (string? v) (regexp-match? #px"^[^/\\\\:*?\"<>|]+\\.md$" v)))
  #:default "Inbox.md"
  #:doc "The file name of the Inbox note, in the first Library folder."
  #:category "Quick Capture"
  #:label "Inbox note")

(define-setting capture-as-task
  #:contract boolean?
  #:default #t
  #:doc "Add each captured line as a checklist item, so it shows up in Today."
  #:category "Quick Capture"
  #:label "Capture as a task")

;; The Markdown line for `text` (one line: line breaks become spaces), without a line break.
(define (capture-line text #:task? [task? (setting-ref 'capture-as-task)])
  (define one (string-normalize-spaces (string-trim text)))
  (if task? (string-append "- [ ] " one) (string-append "- " one)))

;; The Inbox's path, or #f when there is no Library folder.
(define (inbox-path)
  (define folders (library-folder-paths))
  (and (pair? folders) (path->string (build-path (car folders) (setting-ref 'capture-inbox-name)))))

(define inbox-start "# Inbox\n\n")

(define (open-tab-for path)
  (define want (simplify-path (path->complete-path path)))
  (for/first ([b (in-list (all-buffers))]
              #:when (and (text-buffer? b) (buffer-path b)
                          (equal? (simplify-path (path->complete-path (buffer-path b))) want)))
    b))

;; Adds `text` to the Inbox. Returns the Inbox's path, or #f (nothing to capture, or no Library folder).
(define (capture! text)
  (define line (and (non-empty-string? (string-trim text)) (capture-line text)))
  (define path (inbox-path))
  (cond
    [(not line) #f]
    [(not path) (message "Add a Library folder first: the Inbox note lives in it.") #f]
    [else
     (define tab (open-tab-for path))
     (cond
       [tab
        (define end (buffer-length tab))
        (define before (if (zero? end) "" (buffer-substring (sub1 end) end tab)))
        (replace-range! end end (string-append (if (or (zero? end) (string=? before "\n")) "" "\n") line "\n") tab)]
       [else
        (define old (if (file-exists? path) (file->string path) inbox-start))
        (define sep (if (or (string=? old "") (string-suffix? old "\n")) "" "\n"))
        (call-with-atomic-output-file path
          (lambda (out _tmp) (write-string (string-append old sep line "\n") out)))])
     (message "Added to ~a" (file-name-from-path path))
     path]))

(define-command (quick-capture [text (ask-text "Capture to Inbox")])
  #:title "Quick Capture\u2026"
  #:menu "File" #:menu-order 15
  #:keys ("Mod-Shift-i")
  #:icon "new"
  #:aliases ("capture" "inbox" "jot down" "add to inbox" "quick note" "remember this")
  #:category "Quick Capture"
  #:help "Add a line to your Inbox note without leaving what you are doing."
  #:doc "Ask for a line of text and add it to the end of the Inbox note in your first Library folder, as a checklist item (see the Capture as a task setting)."
  (capture! text))

(define-command (open-inbox)
  #:title "Open Inbox"
  #:aliases ("inbox" "captured notes")
  #:category "Quick Capture"
  #:help "Open the Inbox note that Quick Capture adds to."
  (define path (inbox-path))
  (cond
    [(not path) (message "Add a Library folder first: the Inbox note lives in it.")]
    [else
     (unless (file-exists? path) (display-to-file inbox-start path))
     (set-current-buffer! (open-file! path))]))
