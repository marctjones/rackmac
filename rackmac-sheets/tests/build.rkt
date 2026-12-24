#lang racket/base
;; Workbooks for tests, made part by part. No file of anybody's is read.
(require racket/list racket/string file/zip)
(provide main zip relations workbook-of)

(define main "http://schemas.openxmlformats.org/spreadsheetml/2006/main")
(define office "http://schemas.openxmlformats.org/officeDocument/2006/relationships")
(define (zip parts)
  (define out (open-output-bytes))
  (zip->output (for/list ([p (in-list parts)])
                 (define b (if (bytes? (cdr p)) (cdr p) (string->bytes/utf-8 (cdr p))))
                 (make-zip-entry 'file (car p) (open-input-bytes b) (bytes-length b) (hash) 6))
               out)
  (get-output-bytes out))
(define (relations . all)
  (format "<Relationships>~a</Relationships>"
          (string-append* (for/list ([r (in-list all)]) (format "<Relationship Id=\"~a\" Type=\"~a/~a\" Target=\"~a\"/>" (first r) office (second r) (third r))))))
;; sheets: lists of a name, a state and what is in the worksheet. more: what is said of the workbook beside them.
(define (workbook-of sheets #:styles [styles ""] #:texts [texts ""] #:about [about ""])
  (define ids (for/list ([i (in-range (length sheets))]) (format "s~a" i)))
  (zip (append
        (list (cons "_rels/.rels" (relations '("r" "officeDocument" "xl/workbook.xml")))
              (cons "xl/workbook.xml"
                    (format "<workbook xmlns=\"~a\" xmlns:r=\"~a\">~a<sheets>~a</sheets></workbook>" main office about
                            (string-append* (for/list ([s (in-list sheets)] [id (in-list ids)] [n (in-naturals 1)])
                                              (format "<sheet name=\"~a\" sheetId=\"~a\" state=\"~a\" r:id=\"~a\"/>" (first s) n (second s) id)))))
              (cons "xl/_rels/workbook.xml.rels"
                    (apply relations '("t" "sharedStrings" "sharedStrings.xml") '("y" "styles" "styles.xml")
                           (for/list ([id (in-list ids)]) (list id "worksheet" (format "worksheets/~a.xml" id)))))
              (cons "xl/sharedStrings.xml" (format "<sst xmlns=\"~a\">~a</sst>" main texts))
              (cons "xl/styles.xml" (format "<styleSheet xmlns=\"~a\">~a</styleSheet>" main styles)))
        (for/list ([s (in-list sheets)] [id (in-list ids)])
          (cons (format "xl/worksheets/~a.xml" id) (format "<worksheet xmlns=\"~a\">~a</worksheet>" main (third s)))))))
