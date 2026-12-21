#lang racket/base
;; Formatting on a Docling page (Bold, Italic, Strikethrough, Insert Link, Underline, Superscript,
;; Subscript; docling-view.rkt `docling-format!`, docs/DOCLING-MODE-DESIGN.md §3 rule 2): the
;; commands change the runs of the paragraphs the selection touches, never the text, as one undo
;; step, and Save writes the runs as an inline group.
(require "rally-window.rkt")   ; first: Rally's headless host, the app's window on it and its loop
(require "isolated-home.rkt")   ; second: before any ../rackmac module reads a setting
(require rackunit racket/file racket/class racket/list racket/string  racket/runtime-path
         "../rackmac/editor.rkt" "../rackmac/mode.rkt" "../rackmac/modes.rkt" "../rackmac/command.rkt"
         "../rackmac/ext/markdown/md-format.rkt" "../rackmac/ext/docling/lang-docling.rkt" "../rackmac/ext/docling/docling-view.rkt"
         "docling-page-util.rkt"
         "../rackmac/ext/docling/model/json.rkt" "../rackmac/ext/docling/model/model.rkt")

(define dir (make-temporary-file "rackmac-docling-format~a" 'directory))
(void (putenv "RACKMAC_HOME" (path->string dir)))
(define-runtime-path fixtures "data/docling")
(define (open name)
  (define p (make-temporary-file (string-append "~a-" name) #f dir))
  (delete-file p)
  (copy-file (build-path fixtures name) p)
  (open-file! p))
(define (original-bytes name) (file->bytes (build-path fixtures name)))
(define (saved b) (string->jdoc (bytes->string/utf-8 (send b file-bytes))))
(define (pos-of b str)
  (define m (regexp-match-positions (regexp-quote str) (page-chars b)))
  (and m (caar m)))
(define (para-of b str) (position-paragraph b (pos-of b str)))
(define (run! b cmd s [e s])
  (set-current-buffer! b)
  (send (pg b) set-position s e)
  (run-command cmd))
(define (page-runs b p)
  (for/list ([part (paragraph-runs b p)])
    (define r (vector-ref part 0))
    (list (page-string b (vector-ref part 1) (vector-ref part 2))
          (and r (run-bold r)) (and r (run-italic r)) (and r (run-underline r)) (and r (run-strike r))
          (and r (run-script r)) (and r (run-link r)))))

(define comments "docx_comments.docx.json")
(define par "This is the first paragraph that has a comment attached to it.")

(test-case "Bold, Italic and Strikethrough work on a Docling page; Insert Link too"
  (define b (open comments))
  (set-current-buffer! b)
  (for ([c '(toggle-bold toggle-italic toggle-strikethrough insert-link)])
    (check-true (command-enabled? (find-command c)) (symbol->string c))))

(test-case "bolding a word splits the paragraph into runs; the text does not change; one undo undoes it"
  (define b (open comments))
  (define text (page-string b))
  (define at (+ (pos-of b par) (string-length "This is the first ")))     ; in "paragraph"
  (run! b 'toggle-bold (+ at 3))                                           ; a caret in the word
  (check-equal? (page-string b) text "the same characters")
  (define p (para-of b par))
  (check-equal? (map car (page-runs b p)) '("This is the first" "paragraph" "that has a comment attached to it."))
  (check-equal? (map cadr (page-runs b p)) '(#f #t #f))
  (check-eq? (send (style-at b (+ at 3)) get-weight) 'bold "drawn bold")
  (check-not-eq? (send (style-at b (+ (pos-of b par) 2)) get-weight) 'bold)
  (check-equal? (page-caret b) (+ at 3) "the caret stays")
  (define d (saved b))
  (define split (findf (lambda (x) (equal? (map run-text (block-runs x)) '("This is the first" "paragraph" "that has a comment attached to it.")))
                       (docling-blocks d)))
  (check-not-false split "an inline group of three runs")
  (check-equal? (map run-bold (block-runs split)) '(#f #t #f))
  (check-equal? (length (block-comments split)) 1)
  (send (pg b) undo)
  (check-equal? (send b file-bytes) (original-bytes comments) "one undo step")
  (check-equal? (map car (page-runs b p)) (list par))
  (send (pg b) redo)
  (check-equal? (map cadr (page-runs b p)) '(#f #t #f)))

(test-case "toggling again gives one run, and the file as it was"
  (define b (open comments))
  (define at (+ (pos-of b par) (string-length "This is the first ")))
  (run! b 'toggle-bold at (+ at 9))
  (run! b 'toggle-bold at (+ at 9))
  (check-equal? (length (page-runs b (para-of b par))) 1)
  (check-equal? (send b file-bytes) (original-bytes comments)))

(test-case "a selection widens to whole words, across paragraphs, with every flag"
  (define b (open comments))
  (define s (+ (pos-of b par) 5))                 ; in "is"
  (run! b 'toggle-italic s (+ s 20))              ; "is the first paragr…"
  (check-equal? (map car (page-runs b (para-of b par))) '("This" "is the first paragraph" "that has a comment attached to it."))
  (run! b 'docling-underline (pos-of b "that has"))
  (run! b 'docling-superscript (pos-of b "comment"))
  (run! b 'toggle-strikethrough (pos-of b "attached"))
  (define runs (page-runs b (para-of b "that has")))
  (check-equal? (map car runs) '("This" "is the first paragraph" "that" "has a" "comment" "attached" "to it."))
  (check-equal? (map (lambda (r) (list-ref r 3)) runs) '(#f #f #t #f #f #f #f) "underline")
  (check-equal? (map (lambda (r) (list-ref r 5)) runs) '(baseline baseline baseline baseline super baseline baseline))
  (check-equal? (map (lambda (r) (list-ref r 4)) runs) '(#f #f #f #f #f #t #f))
  (check-true (for/or ([r (docling-strike-ranges b)]) (= (car r) (pos-of b "attached"))) "struck runs are painted")
  (check-eq? (send (style-at b (pos-of b "is the first")) get-style) 'italic))

(test-case "formatting across the runs of a paragraph that already has runs"
  (define b (open "unit_test_formatting.docx.json"))
  (define p (para-of b "Normal"))
  (define ps (paragraph-start b p))
  (define pe (paragraph-end b p))
  (run! b 'toggle-bold (add1 ps) pe)               ; the whole paragraph: Normal italic bold underline and hyperlink on the same line
  (define runs (page-runs b p))
  (check-true (andmap cadr runs) "everything is bold")
  (check-equal? (map caddr runs) (list #f #t #f #f #f #f #f) "the others' looks are kept")
  (run! b 'toggle-bold (add1 ps) pe)
  (check-equal? (map cadr (page-runs b p)) (list #f #f #f #f #f #f #f) "and off again, the bold run too")
  (check-equal? (page-string b (add1 ps) pe) "Normal italic bold underline and hyperlink on the same line"))

(test-case "Insert Link sets and removes the address on the words, asking for it"
  (define b (open comments))
  (define at (pos-of b "attached"))
  (define asked '())
  (parameterize ([docling-link-prompt (lambda (current) (set! asked (cons current asked)) "https://example.com/x")])
    (run! b 'insert-link at (+ at 8)))
  (check-equal? asked '(#f))
  (check-equal? (map (lambda (r) (list-ref r 6)) (page-runs b (para-of b par))) '(#f "https://example.com/x" #f))
  (check-equal? (jref (docling-item (saved b) (run-ref (cadr (block-runs (findf (lambda (x) (member "attached" (map run-text (block-runs x)))) (docling-blocks (saved b))))))) "hyperlink")
                "https://example.com/x")
  (parameterize ([docling-link-prompt (lambda (current) (set! asked (cons current asked)) "")])
    (run! b 'insert-link at (+ at 8)))
  (check-equal? (car asked) "https://example.com/x" "the prompt starts from the address there")
  (check-equal? (send b file-bytes) (original-bytes comments) "no link: the file as it was")
  (parameterize ([docling-link-prompt (lambda (current) #f)])
    (run! b 'insert-link at (+ at 8)))
  (check-equal? (send b file-bytes) (original-bytes comments) "cancelled: nothing"))

(test-case "typing in a run after formatting, and a bold word near the start of a paragraph"
  (define b (open comments))
  (define start (pos-of b par))
  (run! b 'toggle-bold (+ start 1))                 ; "This"
  (define p (para-of b par))
  (check-equal? (map car (page-runs b p)) '("This" "is the first paragraph that has a comment attached to it."))
  (send (pg b) insert "!" (+ start 4))                   ; at the end of the bold run
  (send (pg b) insert "?" (+ start 7))                   ; in the second run
  (check-equal? (map car (page-runs b p)) '("This!" "i?s the first paragraph that has a comment attached to it."))
  (define d (saved b))
  (check-true (for/or ([x (docling-blocks d)]) (equal? (map run-text (block-runs x)) '("This!" "i?s the first paragraph that has a comment attached to it.")))))

(test-case "a Docling page's Language switch and recovery keep the runs"
  (define b (open comments))
  (run! b 'toggle-bold (+ (pos-of b par) 1))
  (define bytes (send b file-bytes))
  (send b set-mode! 'text-mode)
  (send b set-mode! 'docling-mode)
  (check-equal? (send b file-bytes) bytes)
  (check-equal? (map cadr (page-runs b (para-of b par))) '(#t #f)))
