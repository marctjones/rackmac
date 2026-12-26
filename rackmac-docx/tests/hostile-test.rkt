#lang racket/base
;; Files made to do harm are refused with words for the person, and without the room or the time they ask for (#861).
(require racket/file racket/list racket/runtime-path racket/string rackunit "../model.rkt" "../package.rkt" "../text.rkt" "build.rkt")
(define-runtime-path corpus "corpus")

(define refused #rx"^This file cannot be opened: ")
(define (check-refused what bytes) (check-exn refused (lambda () (open-docx bytes)) what))

(test-case "a part that unpacks to more than any document holds"
  (check-refused "zip bomb" (package->bytes (package-set (make-package (doc-xml "<w:p/>")) "word/media/a.bin" (make-bytes (* 257 1024 1024) 0)))))

(test-case "two parts of one name"
  (define its (make-package (doc-xml "<w:p/>")))
  (check-refused "duplicate" (package->bytes (pkg (append (pkg-parts its) (list (part "word/DOCUMENT.xml" #"<x/>")))))))

(test-case "elements nested without end"
  (check-refused "depth" (docx-bytes (string-append (string-append* (for/list ([_ (in-range 5000)]) "<w:sdt>"))
                                                    (string-append* (for/list ([_ (in-range 5000)]) "</w:sdt>"))))))

(test-case "a document type, which could declare entities that expand"
  (check-refused "doctype"
                 (package->bytes (make-package (string-append "<?xml version=\"1.0\"?><!DOCTYPE a [<!ENTITY b \"c\">]>" (substring (doc-xml "<w:p/>") 57))))))

(define plain (docx-bytes "<w:p><w:r><w:t>Hello</w:t></w:r></w:p>"))
(define (with-main text) (package->bytes (package-set (read-package plain) "word/document.xml" text)))

(test-case "parts that are damaged"
  (check-refused "a tag that is not closed" (with-main #"<w:document><w:body>"))
  (check-refused "no element" (with-main #"nothing"))
  (check-refused "an empty part" (with-main #""))
  (check-refused "a character that Unicode does not have" (with-main (string->bytes/utf-8 (doc-xml "<w:p><w:r><w:t>&#xD800;</w:t></w:r></w:p>"))))
  (check-refused "a part of another format" (with-main #"<a:theme xmlns:a=\"http://schemas.openxmlformats.org/drawingml/2006/main\"/>"))
  (define at (caar (regexp-match-positions #rx#"word/document.xml" plain)))
  (check-refused "packed data that is overwritten" (bytes-append (subbytes plain 0 (+ at 17)) (make-bytes 60 255) (subbytes plain (+ at 77)))))

(test-case "a name that no part can have, and a file that is cut off"
  (define more (package->bytes (package-set (read-package plain) "word/x.xml" #"<x/>")))
  (check-refused "a null character" (regexp-replace* #rx#"word/x.xml" more #"word/\0.xml"))
  (check-refused "cut off" (subbytes plain 0 (- (bytes-length plain) 40)))
  (check-refused "no zip" #"words"))

(test-case "an ordinary document is not refused"
  (check-true (docx? (open-docx (docx-bytes "<w:p><w:r><w:t>Hello</w:t></w:r></w:p>")))))

;; ---- files that are damaged at random, the same ones each time -----------------------------------------

(define (one-of l) (list-ref l (random (length l))))
(define (put b place new) (bytes-append (subbytes b 0 (car place)) new (subbytes b (cdr place))))
(define (some-bytes b) (let ([from (random (bytes-length b))]) (cons from (min (bytes-length b) (+ from 1 (random 300))))))
(define (damaged-bytes b)
  (define-values (this other) (values (some-bytes b) (some-bytes b)))
  (case (random 4)
    [(0) (put b this #"")]
    [(1) (put b this (subbytes b (car other) (cdr other)))]
    [(2) (subbytes b 0 (car this))]
    [else (define new (bytes-copy b)) (for ([_ (in-range 6)]) (bytes-set! new (random (bytes-length new)) (random 256))) new]))
;; Values that no program writes, and elements that are gone or stand elsewhere.
(define (damaged-xml b)
  (define values (regexp-match-positions* #rx#"=\"[^\"]*\"" b))
  (define elements (regexp-match-positions* #rx#"<[^/?!][^>]*/>|<[^/?!][^>]*>[^<]*</[^>]+>" b))
  (cond [(null? elements) (damaged-bytes b)]
        [(and (pair? values) (zero? (random 2))) (put b (one-of values) (one-of '(#"=\"\"" #"=\"-1\"" #"=\"99999999999\"" #"=\"1e400\"" #"=\"1/0\"" #"=\"abc\"")))]
        [else (define other (one-of elements)) (put b (one-of elements) (one-of (list #"" (subbytes b (car other) (cdr other)))))]))
(define (damaged b)
  (define p (read-package b))
  (define (one p) (define name (one-of (package-names p))) (package-set p name ((if (zero? (random 8)) damaged-bytes damaged-xml) (package-ref p name))))
  (if (zero? (random 4)) (damaged-bytes b) (package->bytes (for/fold ([p p]) ([_ (in-range (add1 (random 3)))]) (one p)))))

(test-case "a damaged file is a document or is refused in words, soon and in little room"
  (random-seed 861)
  (for* ([path (in-list (sort (directory-list corpus #:build? #t) path<?))] #:when (regexp-match? #rx"[.]docx$" path) [n (in-range 40)])
    (define bytes (damaged (file->bytes path)))
    (define what #f)
    (define owner (make-custodian))
    (custodian-limit-memory owner (* 1024 1024 1024) owner)
    (define reading
      (parameterize ([current-custodian owner])
        (thread (lambda () (set! what (with-handlers ([exn:fail:user? (lambda (e) (if (regexp-match? refused (exn-message e)) 'refused (exn-message e)))] [exn:fail? exn-message])
                                        (docx->text (open-docx bytes))
                                        'read))))))
    (define ended? (sync/timeout 60 reading))
    (custodian-shutdown-all owner)
    (check-true (and ended? (memq what '(read refused)) #t) (format "~a, number ~a: ~a" path n (if ended? what "no end")))))
