#lang racket/base
;; Line breaks inside an item's text (rackmac/docling-edit.rkt `docling-break%`; found by the corpus:
;; code blocks, poems and Word's soft returns have "\n" in their text): the item stays one paragraph of
;; the page, the break is one position that reads as the character, the file comes back byte for byte,
;; and the breaks can be added (Shift-Enter; Enter in a code block), deleted, split and joined across.
(require "rally-window.rkt")   ; first: Rally's headless host, the app's window on it and its loop
(require "isolated-home.rkt")   ; second: before any ../rackmac module reads a setting
(require (only-in "../rackmac/ext/docling/docling-page.rkt" dl-break?) (only-in "../rally/rally-text/main.rkt" decoration-spec)
         rackunit racket/file racket/class racket/list racket/string
         "../rackmac/editor.rkt" "../rackmac/modes.rkt" "../rackmac/ext/docling/lang-docling.rkt" "../rackmac/command.rkt"
         "docling-page-util.rkt" "../rackmac/ext/docling/docling-view.rkt" "../rackmac/ext/markdown/md-format.rkt"
         "../rackmac/ext/docling/model/json.rkt" "../rackmac/ext/docling/model/model.rkt" "../rackmac/ext/docling/model/sync.rkt")

(define dir (make-temporary-file "rackmac-docling-breaks~a" 'directory))
(void (putenv "RACKMAC_HOME" (path->string dir)))

(define (item n label text [extra ""])
  (format "{\"self_ref\": \"#/texts/~a\", \"parent\": {\"$ref\": \"#/body\"}, \"children\": [], \"content_layer\": \"body\", \"label\": \"~a\", \"prov\": [], \"orig\": ~a, \"text\": ~a~a}"
          n label (jsexpr->json text) (jsexpr->json text) extra))
(define (jsexpr->json s) (string-append "\"" (regexp-replace* #rx"\r" (regexp-replace* #rx"\n" (regexp-replace* #rx"\"" s "\\\\\"") "\\\\n") "\\\\r") "\""))
(define (doc-json)
  (string-append
   "{\"schema_name\": \"DoclingDocument\", \"version\": \"1.10.0\", \"name\": \"breaks\", "
   "\"furniture\": {\"self_ref\": \"#/furniture\", \"children\": [], \"content_layer\": \"furniture\", \"name\": \"_root_\", \"label\": \"unspecified\"}, "
   "\"body\": {\"self_ref\": \"#/body\", \"children\": [" (string-join (for/list ([i 4]) (format "{\"$ref\": \"#/texts/~a\"}" i)) ", ") "], \"content_layer\": \"body\", \"name\": \"_root_\", \"label\": \"unspecified\"}, "
   "\"groups\": [], \"texts\": ["
   (string-join (list (item 0 "code" "import sys\nprint(sys.argv)\n\nx = 1" ", \"code_language\": \"python\"")
                      (item 1 "text" "First line\nSecond line")
                      (item 2 "text" "plain")
                      (item 3 "text" "Windows\r\nends"))
                ", ")
   "], \"pictures\": [], \"tables\": [], \"key_value_items\": [], \"form_items\": [], \"pages\": {}}"))
(define (open)
  (define p (make-temporary-file "breaks~a.json" #f dir))
  (call-with-output-file p #:exists 'truncate (lambda (o) (write-string (doc-json) o)))
  (define b (open-file! p))
  (set-current-buffer! b)
  b)
(define (saved b) (string->jdoc (bytes->string/utf-8 (send b file-bytes))))
(define (texts b) (for/list ([x (docling-blocks (saved b))]) (apply string-append (map run-text (block-runs x)))))
(define (para-start b n) (paragraph-start b n))

(test-case "an item with line breaks is one paragraph, and the file comes back byte for byte"
  (define b (open))
  (check-equal? (last-paragraph b) 4 "four items, then the empty last paragraph")
  (check-equal? (send b file-bytes) (string->bytes/utf-8 (doc-json)))
  (check-equal? (texts b) '("import sys\nprint(sys.argv)\n\nx = 1" "First line\nSecond line" "plain" "Windows\r\nends"))
  (define breaks (for/sum ([d (in-list (page-units-on b 0))]) (if (dl-break? (decoration-spec d)) 1 0)))
  (check-equal? breaks 3 "the code block's three line breaks are break units"))

(test-case "the break is one position that reads as the character"
  (define b (open))
  (define start (para-start b 1))
  (define text (page-string b (add1 start) (paragraph-end b 1)))
  (check-equal? text "First line\nSecond line")
  (check-equal? (- (paragraph-end b 1) (add1 start)) (string-length "First line\nSecond line")
                "as many positions as characters"))

(test-case "Shift-Enter puts a break in the paragraph, one undo step; Enter splits the item as before"
  (define b (open))
  (send (pg b) set-position (+ (add1 (para-start b 2)) 2))
  (run-command 'docling-line-break)
  (check-equal? (texts b) '("import sys\nprint(sys.argv)\n\nx = 1" "First line\nSecond line" "pl\nain" "Windows\r\nends"))
  (check-equal? (page-caret b) (+ (add1 (para-start b 2)) 3))
  (send (pg b) undo)
  (check-equal? (send b file-bytes) (string->bytes/utf-8 (doc-json))))

(test-case "Enter in a code block adds a line to the block instead of splitting it"
  (define b (open))
  (send (pg b) set-position (+ (add1 (para-start b 0)) 10))        ; after "import sys"
  (run-command 'docling-enter)
  (check-equal? (length (texts b)) 4)
  (check-equal? (car (texts b)) "import sys\n\nprint(sys.argv)\n\nx = 1")
  (check-true (null? (tree-problems (saved b)))))

(test-case "a break is deleted like a character"
  (define b (open))
  (define at (+ (add1 (para-start b 1)) (string-length "First line")))    ; just before the break
  (send (pg b) delete at (add1 at))
  (check-equal? (texts b) '("import sys\nprint(sys.argv)\n\nx = 1" "First lineSecond line" "plain" "Windows\r\nends")))

(test-case "Enter at a break's end splits a text item there, nothing lost"
  (define c (open))
  (send (pg c) set-position (+ (add1 (para-start c 1)) (string-length "First line\n")))
  (run-command 'docling-enter)
  (check-equal? (take (drop (texts c) 1) 2) '("First line\n" "Second line")
                "at a break's end the item is split there: nothing lost")
  (void))

(test-case "a split in the middle of a multi-line text keeps every character, and merging puts it back"
  (define b (open))
  (send (pg b) set-position (+ (add1 (para-start b 1)) (string-length "First line\nSec")))
  (run-command 'docling-enter)
  (check-equal? (take (drop (texts b) 1) 2) '("First line\nSec" "ond line"))
  (run-command 'docling-backspace)
  (check-equal? (send b file-bytes) (string->bytes/utf-8 (doc-json))))

(test-case "the carriage return of a CRLF is its own break, and the file comes back"
  (define b (open))
  (check-equal? (send b file-bytes) (string->bytes/utf-8 (doc-json)))
  (define start (add1 (para-start b 3)))
  (check-equal? (page-string b start (paragraph-end b 3)) "Windows\r\nends"))

(test-case "bolding the word after a line break keeps the break in the saved text"
  (define b (open))
  (define at (+ (para-start b 1) 1 (string-length "First line\nS")))   ; inside "Second"
  (send (pg b) set-position at)
  (run-command 'toggle-bold)
  (define runs (block-runs (list-ref (docling-blocks (saved b)) 1)))
  (check-equal? (string-join (map run-text runs) " ") "First line\nSecond line" "the break is still there")
  (check-equal? (map run-bold runs) '(#f #t #f) "the bold part widens to the spaces around the break: \"line\\nSecond\"")
  (send (pg b) undo)
  (check-equal? (send b file-bytes) (string->bytes/utf-8 (doc-json)) "one undo")
  (kill-buffer! b))
