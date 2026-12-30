#lang rackmac/part
;; What a program printed, as the table that Org makes of it: the rule of a shell's block, and of one in R. It knows nothing of blocks.
(require racket/list racket/string)
(provide printed-table)

;; between: what stands between cells; or #f to tell from the text, as Org does: a tab when every line has one. Otherwise a comma when every line after the first without a tab has one,
;; so also when there is only one line, which is why a single line of words is not cut into cells. Otherwise white space.
;; -> the rows, each a list of texts, in which a number is written as Emacs writes it
(define (printed-table text between)
  (define lines (if (string=? "" text) '() (string-split text "\n" #:trim? #f)))
  (define no-tab (memf (lambda (l) (not (or (string=? l "") (string-contains? l "\t")))) lines))
  (define way
    (cond [between between]
          [(not no-tab) "\t"]
          [(andmap (lambda (l) (or (string=? l "") (string-contains? l ","))) (rest no-tab)) ","]
          [else #f]))
  (for/list ([l (in-list lines)])
    (map as-emacs (cond [(not way) (let ([words (string-split l)]) (if (null? words) '("") words))]
                        [(string=? way ",") (map string-trim (comma-cells l))]
                        [else (map string-trim (string-split l way #:trim? #f))]))))

;; A cell in quotes may have commas in it.
(define (comma-cells l)
  (define m (regexp-match #px"^[ \t]*\"((?:[^\"]|\"\")*)\"[ \t]*(?:,(.*))?$" l))
  (define plain (regexp-match #px"^([^,]*),(.*)$" l))
  (cond [m (cons (string-replace (second m) "\"\"" "\"") (if (third m) (comma-cells (third m)) '()))]
        [plain (cons (second plain) (comma-cells (third plain)))]
        [else (list l)]))

(define (as-emacs cell)
  (cond [(regexp-match #px"^[+]?(-?)0*([0-9]+)[.]?$" cell) => (lambda (m) (if (string=? (third m) "0") "0" (string-append (second m) (third m))))]
        [(regexp-match? #px"^[-+]?[0-9]*[.]?[0-9]+(?:[eE][-+]?[0-9]{1,2})?$" cell) (number->string (exact->inexact (string->number (string-append "#e" cell))))]
        [(regexp-match #px"^\"([^\"]*)\"$" cell) => second]
        [else cell]))
