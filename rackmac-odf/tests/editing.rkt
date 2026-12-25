#lang racket/base
;; An OpenDocument text changed as an editor changes one, for tests.
(require racket/list racket/string "../../rackmac-docx/model.rkt" "../../rackmac-docx/text.rkt" "../../rackmac-docx/write.rkt" "../../rackmac-docx/office-file.rkt" "../../rackmac-docx/xml.rkt"
         "../as-word.rkt" "../from-word.rkt" "../package.rkt")
(provide edited typed set-to words settings-of place content part-text canonical-content (struct-out word-text))

;; odt -> odt. change: word-text -> word-text
(define (edited bytes . changes)
  (define d (open-docx (odt->word bytes)))
  (word->odt (docx->bytes (docx-with-text d (for/fold ([t (docx->text d)]) ([c (in-list changes)]) (c t))))))
;; from..to replaced; what is said of the places after moves along
(define ((typed from to new) t)
  (define s (word-text-string t))
  (define by (- (string-length new) (- to from)))
  (define (moved at) (cond [(<= at from) at] [(>= at to) (+ at by)] [else from]))
  (define settings (for*/list ([x (in-list (word-text-settings t))] [a (in-value (if (or (and (= from to) (= (first x) from)) (< from (first x) to)) (+ to by) (moved (first x))))] [b (in-value (moved (second x)))] #:when (< a b)) (list* a b (cddr x))))
  ;; a new paragraph is as the one that it is made in
  (define end (for/first ([c (in-string s to)] [i (in-naturals to)] #:when (char=? c #\newline)) i))
  (define like (for/list ([x (in-list (word-text-settings t))] #:when (and end (<= (first x) end) (< end (second x)) (not (memq (third x) '(word-paragraph inserted deleted))))) (cddr x)))
  (define breaks
    (append* (for/list ([c (in-string new)] [i (in-naturals from)] #:when (char=? c #\newline)) (cons (list i (add1 i) 'word-paragraph 'new) (for/list ([l (in-list like)]) (list* i (add1 i) l))))))
  ;; and words are as the letter before them, or the one after
  (define near (cond [(and (> from 0) (not (char=? (string-ref s (sub1 from)) #\newline))) (sub1 from)] [(< to (string-length s)) to] [else #f]))
  (define letters (for/list ([x (in-list (word-text-settings t))] #:when (and near (<= (first x) near) (< near (second x)) (memq (third x) '(bold italic underline strike heading word-font word-size word-color word-highlight word-caps word-position)))) (cddr x)))
  (define words (for*/list ([m (in-list (regexp-match-positions* #rx"[^\n]+" new))] [l (in-list letters)]) (list* (+ from (car m)) (+ from (cdr m)) l)))
  (word-text (string-append (substring s 0 from) new (substring s to)) (append breaks words settings)))
;; from..to has this value of a key; #f takes it away
(define ((set-to from to key value) t)
  (word-text (word-text-string t)
             (append (if value (list (list from to key value)) '())
                     (append* (for/list ([s (in-list (word-text-settings t))])
                                (define-values (a b) (values (first s) (second s)))
                                (cond [(or (not (equal? (third s) key)) (<= b from) (<= to a)) (list s)]
                                      [else (append (if (< a from) (list (list* a from (cddr s))) '()) (if (< to b) (list (list* to b (cddr s))) '()))]))))))
(define (text-of bytes) (docx->text (open-docx (odt->word bytes))))
(define (words bytes) (word-text-string (text-of bytes)))
;; the ranges of a key: (list from to value)
(define (settings-of bytes key) (for/list ([s (in-list (word-text-settings (text-of bytes)))] #:when (equal? (third s) key)) (list (first s) (second s) (fourth s))))
(define (place bytes s) (caar (regexp-match-positions (regexp-quote s) (words bytes))))
(define (part-text bytes name) (let ([b (office-part (open-odf bytes 'text) name content-most)]) (and b (bytes->string/utf-8 b))))
;; what is in office:text, as it is written
(define (content bytes) (cadr (regexp-match #rx"<office:text[^>]*>(.*)</office:text>" (part-text bytes "content.xml"))))
(define (canonical-content bytes) (canonical (office-tree (open-odf bytes 'text) "content.xml" content-most)))
