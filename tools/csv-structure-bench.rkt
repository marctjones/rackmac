#lang racket/base
;; The CSV structure provider's per-keystroke cost (D5b part 1, #557) on a generated CSV of about 5 MB
;; (or MB megabytes): a full parse, then the mean of N keystrokes, one transaction each, on a state with
;; the history and the structure field, for the fixed comma provider and the sniffing one registered for
;; table-mode: a character typed inside a field at the start (inside the sniff window), the middle and the
;; end; a new record (a line break typed); and a quote typed at a field's start in the middle, which by the
;; rules makes the rest of the file one field (a rescan to the end), then the quote that closes it.
;;   racket tools/csv-structure-bench.rkt [N] [MB]
(require racket/list racket/string
         "../rally/rally-text/main.rkt"
         "../rackmac/text-engine/structure.rkt"
         "../rackmac/ext/tables/csv-structure.rkt")

(define args (current-command-line-arguments))
(define n (if (> (vector-length args) 0) (string->number (vector-ref args 0)) 50))
(define mb (if (> (vector-length args) 1) (string->number (vector-ref args 1)) 5))

;; About mb megabytes: records of eight fields, some quoted (with a comma, a doubled quote, a line break).
(define (make-csv bytes [quotes? #t])
  (define out (open-output-string))
  (write-string "ID,Matter,Client,Opened,Status,Hours,Rate,Note\r\n" out)
  (let loop ([i 0])
    (when (< (file-position out) bytes)
      (write-string
       (format (if quotes?
                   "PRIV-~a,\"Smith v. Jones, ~a\",Acme Inc.,2026-~a-~a,~a,~a.5,450,~a\r\n"
                   "PRIV-~a,Smith v. Jones ~a,Acme Inc.,2026-~a-~a,~a,~a.5,450,~a\r\n")
               (~r i) i (add1 (modulo i 12)) (add1 (modulo i 28)) (if (even? i) "Open" "Closed") (modulo i 97)
               (case (if quotes? (modulo i 5) 2)
                 [(0) "\"said \"\"hold\"\"\""] [(1) "\"two\nlines\""] [else "plain note text"]))
       out)
      (loop (add1 i))))
  (get-output-string out))
(define (~r i) (number->string i))

(define (time-ms thunk)
  (collect-garbage 'minor)
  (define t0 (current-inexact-milliseconds))
  (thunk)
  (- (current-inexact-milliseconds) t0))

(define (state text p)
  (define s0 (make-editor-state text #:extensions (list (history-extension) structure-field)))
  (apply-transaction s0 (structure-provider-transaction s0 p)))

;; mean ms per keystroke typing n times `ins` at pos (pos moves on with the typing)
(define (typing-ms s0 pos ins)
  (define-values (s total)
    (for/fold ([s s0] [total 0.0]) ([i (in-range n)])
      (define at (+ pos (* i (string-length ins))))
      (define tr (make-transaction s #:changes (list (list at at ins))))
      (define s2 #f)
      (define ms (time-ms (lambda () (set! s2 (apply-transaction s tr)))))
      (values s2 (+ total ms))))
  (set! last-typed s)
  (/ total n))
(define last-typed #f)

(define (fmt x) (real->decimal-string x 3))

;; The state's tree is the one a fresh parse of its text gives (at full size, beyond the tests' texts).
(define (check-fresh! s p what)
  (unless (equal? (csv-tree-dump (structure-tree (state-structure s)))
                  (csv-tree-dump (fresh-structure-tree p (editor-state-text s))))
    (error 'csv-structure-bench "~a: the updated tree is not a fresh parse's" what)))

(define text (make-csv (* mb 1000 1000)))
(define rope (string->text text))
(printf "CSV: ~a characters, ~a records\n" (string-length text)
        (csv-record-count (fresh-structure-tree csv-structure-provider rope)))

(for ([p (list csv-structure-provider table-structure-provider)] [name '("comma" "sniffing")])
  (define parse-ms (time-ms (lambda () (fresh-structure-tree p rope))))
  (printf "~a: full parse ~a ms (~a MB/s)\n" name (fmt parse-ms) (fmt (/ (string-length text) parse-ms 1000.0)))
  (define s0 (state text p))
    (define mid (quotient (string-length text) 2))
  ;; a position inside the field after the record start nearest mid
  (define tr (structure-tree (state-structure s0)))
  (define mid-rec (csv-record-index-at tr mid))
  (define in-field (+ 2 (csv-record-start tr mid-rec)))
  (define field-start (car (csv-field-range tr mid-rec 4)))   ; the Status field: unquoted
  (printf "  inside a field: start ~a ms, middle ~a ms, end ~a ms\n"
          (fmt (typing-ms s0 60 "x")) (fmt (typing-ms s0 in-field "x"))
          (fmt (typing-ms s0 (- (string-length text) 3) "x")))
  (printf "  a new record (CRLF typed) in the middle: ~a ms\n" (fmt (typing-ms s0 in-field "\r\n")))
  ;; the quote that opens a field to the end, and the one that closes it
  (define (type! at ins)
    (time-ms (lambda () (set! s0 (apply-transaction s0 (make-transaction s0 #:changes (list (list at at ins))))))))
  (define open-ms (type! field-start "\""))
  (define inside-ms (typing-ms s0 (+ field-start 3) "y"))
  (define st (structure-tree (state-structure s0)))
  (define close-ms (type! (+ field-start 6) "\""))
  (printf "  a quote opening a field in the middle: ~a ms (unclosed at ~a); typing inside it ~a ms; closing it ~a ms\n"
          (fmt open-ms) (csv-tree-unclosed st) (fmt inside-ms) (fmt close-ms))
  (check-fresh! last-typed p "typing inside the opened field")
  (check-fresh! s0 p "after closing the quote"))

;; The worst case: a file with no quote after the caret. A quote typed at a field's start makes the rest of
;; the file one field: every keystroke until it closes rescans to the end.
(let ()
  (define plain (make-csv (* mb 1000 1000) #f))
  (define s0 (state plain csv-structure-provider))
  (define tr (structure-tree (state-structure s0)))
  (define mid-rec (csv-record-index-at tr (quotient (string-length plain) 2)))
  (define at (car (csv-field-range tr mid-rec 4)))
  (define s1 #f)
  (define open-ms (time-ms (lambda () (set! s1 (apply-transaction s0 (make-transaction s0 #:changes (list (list at at "\""))))))))
  (printf "no quotes after the caret (~a characters): a quote opening a field in the middle ~a ms (unclosed at ~a); typing inside it ~a ms\n"
          (string-length plain) (fmt open-ms) (csv-tree-unclosed (structure-tree (state-structure s1)))
          (fmt (typing-ms s1 (+ at 2) "y")))
  (check-fresh! last-typed csv-structure-provider "typing inside a field open to the end")
  (define top-ms (time-ms (lambda () (apply-transaction s0 (make-transaction s0 #:changes (list (list 0 0 "\"")))))))
  (printf "  a quote opening the first field: ~a ms\n" (fmt top-ms)))
