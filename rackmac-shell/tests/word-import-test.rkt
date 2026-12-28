#lang racket/base
;; Import Word Document as a Note (rackmac #613), as a person does it.
(require "isolated.rkt" "support.rkt" rackunit racket/file racket/runtime-path racket/string
         (only-in "../../rally/rally/test.rkt" current-file-choice) (only-in "../../rally/rally/draw.rkt" fill-rect! render-picture write-picture)
         "../../rackmac-kernel/main.rkt" "../files.rkt" "../window.rkt" "../workspace.rkt")
(start-shell!)
(define-runtime-path redline "../../rackmac-docx/tests/corpus/pandoc-redline.docx")
(void (open-shell!))
(define view (open-file! (put! "Start.md" "Start\n")))

;; Chooses the document, and then where the note goes.
(define (import! from to)
  (parameterize ([current-file-choice (lambda (mode . _) (list (path->string (if (eq? mode (quote save)) to from))))])
    (run! view 'import-word)
    (until "the note" (lambda () (file-exists? to)))
    (until "its tab" (lambda () (view-of-file to))))
  (file->string to))
(define (told? rx) (until "the message" (lambda () (ormap (lambda (m) (regexp-match? rx m)) (messages)))))
(define (put-bytes! name bytes) (call-with-output-file (file name) #:exists 'truncate (lambda (out) (write-bytes bytes out))) (file name))

(test-case "a note that was exported comes back, with its picture in a folder beside it"
  (define red (write-picture (render-picture 20 10 (lambda (g) (fill-rect! g "#cc0000" 0 0 20 10))) 'png))
  (put-bytes! "red.png" red)
  (define text "# Plan\n\nSee ![A red box](red.png) here.\n\n- one\n- two\n")
  (define note (open-file! (put! "Plan.md" text)))
  (choosing (file "Plan.docx") (run! note 'export-as-word) (until "the file" (lambda () (file-exists? (file "Plan.docx")))))
  (check-equal? (import! (file "Plan.docx") (file "Back again.md")) (string-replace text "red.png" "Back%20again%20assets/Picture%201.png"))
  (check-equal? (file->bytes (build-path folder "Back again assets" "Picture 1.png")) red)
  (check-not-false (told? #rx"Back again.md. is made of .Plan.docx.[.]$")))

(test-case "what is not in the note is named, and the document stays as it is"
  (define bytes (file->bytes redline))
  (define from (put-bytes! "Terms.docx" bytes))
  (check-regexp-match #rx"^# Settlement Term Sheet\n" (import! from (file "Terms.md")))
  (check-not-false (told? #rx"without 2 comments"))
  (check-equal? (file->bytes from) bytes))

(test-case "an .rtf file, too"
  (check-equal? (import! (put! "Old.rtf" "{\\rtf1\\ansi Some {\\b bold} words.\\par}") (file "Old.md")) "Some **bold** words.\n"))

(test-case "a file that is no document is refused in words, and no note is made"
  (parameterize ([current-file-choice (lambda _ (list (path->string (put! "Bad.docx" "no document"))))])
    (run! view 'import-word)
    (check-not-false (told? #rx"Bad.docx. was not imported[.]")))
  (check-false (file-exists? (file "Bad.md"))))
