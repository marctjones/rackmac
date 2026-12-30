#lang racket/base
;; What reads a file format or asks a language model is loaded when that is first needed, and not when Rackmac starts (#1077, late.rkt).
(require "isolated.rkt" rackunit racket/path racket/runtime-path (only-in "../docx.rkt" new-docx) "../files.rkt" "../late.rkt" "support.rkt" (only-in "../printing.rkt"))
(require-late "loaded-where.rkt" folder-when-loaded)
(define-runtime-path root "../..")

(define libraries '("rackmac-docx/main.rkt" "rackmac-odf/main.rkt" "rackmac-rtf/main.rkt" "rackmac-iwork/main.rkt" "rackmac-old-office/doc.rkt" "rackmac-docling/main.rkt"
                    "rackmac-mdslides/main.rkt" "rackmac-pptx/main.rkt" "rackmac-slides/main.rkt" "rackmac-flow/main.rkt" "rackmac-sheets/main.rkt" "rackmac-svg/main.rkt"
                    "rackmac-code/main.rkt" "rackmac-llm/main.rkt" "rackmac-mail/main.rkt" "rackmac-mail/decode.rkt" "rackmac-pdf/main.rkt" "rackmac-pdf/words.rkt"))
(define (loaded) (for/list ([l (in-list libraries)] #:when (module-declared? (simple-form-path (build-path root l)) #f)) l))

(test-case "Rackmac starts, with all of its parts, without any of them"
  (for ([l (in-list libraries)]) (check-pred file-exists? (build-path root l)))
  (start-shell!)
  (check-equal? (loaded) '())
  (check-false (module-declared? 'syntax-color/racket-lexer #f)))   ; DrRacket's reader of code

(test-case "what was not there at the start works in a part, and has only what is asked for loaded"
  (open-file! (put! "table.csv" "Name,Price\nTea,3.50\n"))
  (until "the table" (lambda () (member "rackmac-sheets/main.rkt" (loaded))))
  (check-false (member "rackmac-docx/main.rkt" (loaded))))

(test-case "what a run used can be loaded before it is called for, and that does not count as use"
  (define sheets (filter (lambda (n) (regexp-match? #rx"sheets-work" n)) (late-used)))
  (check-pred pair? sheets)
  (define before (late-used))
  (thread-wait (load-late-soon! (append '("no such module" "(submod)") before)))
  (check-equal? (late-used) before)
  ;; one that nobody called for: the same name with the other library
  (define pdf (path->string (simple-form-path (build-path root "rackmac-shell/pdf-program.rkt"))))
  (check-false (member "rackmac-pdf/main.rkt" (loaded)))
  (thread-wait (load-late-soon! (list (format "~s ~s" (string->path pdf) '|late ../rackmac-pdf/main.rkt|))))
  (check-not-false (member "rackmac-pdf/main.rkt" (loaded)))
  (check-equal? (late-used) before))

(test-case "a note loads what makes slides when it is a deck"
  (open-file! (put! "plain.md" "---\ntitle: Tea\n---\n\n# Tea\n\n---\n\nGreen\n"))
  (turns)
  (sleep 0.5)
  (turns)
  (for ([l (in-list '("rackmac-mdslides/main.rkt" "rackmac-pptx/main.rkt"))]) (check-false (member l (loaded)) l))
  (open-file! (put! "talk.md" "---\nslides: true\n---\n\n# Tea\n\n# Green\n"))
  (until "the slides" (lambda () (member "rackmac-pptx/main.rkt" (loaded)))))

(test-case "whoever is ended while it waits for one leaves it whole for the next, and two can ask at once"
  (define first-one (thread (lambda () (new-docx))))
  (sleep 0)
  (kill-thread first-one)
  (define answers (make-vector 2 #f))
  (for-each thread-wait (for/list ([i (in-range 2)]) (thread (lambda () (vector-set! answers i (new-docx))))))
  (check-pred bytes? (vector-ref answers 0))
  (check-equal? (vector-ref answers 0) (vector-ref answers 1))
  (check-not-false (member "rackmac-docx/main.rkt" (loaded))))

(test-case "one is loaded with the system's folder as the current one, where nobody else can put a library"
  (parameterize ([current-directory test-temp-dir])
    (check-equal? (folder-when-loaded) (find-system-path 'sys-dir))))
