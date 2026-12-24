#lang rackmac/part
;; A Word document as a file and back, and what is done to the file itself.
(require racket/list rackmac/docx rackmac/text "format.rkt")
(provide decode encode remake! remade put-in-place!)

;; The text also says which file it is from, in 'word-file on all of it: its styles and lists are looked up there, and what is saved is that file with what was
;; changed since. Typing never takes away the last break of a text, so it is always found.
(define (decode bytes)
  (define read (read-docx bytes))
  (cond [(string? read) read]
        [else (define file (bytes->immutable-bytes bytes))
              (make-document (string->rope (car read)) (cons (list 0 (string-length (car read)) 'word-file file) (cdr read)))]))
(define (encode document)
  (define settings (property-set->list (document-properties document)))
  (write-docx (for/first ([s (in-list settings)] #:when (eq? (third s) 'word-file)) (fourth s)) (rope->string (document-text document)) settings))

;; For what the text cannot say by itself, such as a field or a footnote: it is done to the file, and the text is read from that anew. One step of undo, which
;; also brings back the file as it was. change: the bytes -> new ones, or in words for the person why not.
(define (remake! ctx label change) (put-in-place! ctx label (remade (context-value ctx) change)))
(define (remade document change)
  (define (or-told v) (if (string? v) (error v) v))
  (or-told (decode (or-told (change (or-told (encode document)))))))
(define (put-in-place! ctx label new)
  (define document (context-value ctx))
  (define-values (a b) (values (rope->string (document-text document)) (rope->string (document-text new))))
  ;; only what is between the same beginning and the same end is put in anew, so that the caret and the scrolled place stay
  (define shorter (min (string-length a) (string-length b)))
  (define from (or (for/first ([i (in-range shorter)] #:unless (char=? (string-ref a i) (string-ref b i))) i) shorter))
  (define end (or (for/first ([i (in-range (- shorter from))]
                              #:unless (char=? (string-ref a (- (string-length a) i 1)) (string-ref b (- (string-length b) i 1)))) i)
                  (- shorter from)))
  (define edits (if (string=? a b) '() (list (list from (- (string-length a) end) (substring b from (- (string-length b) end))))))
  (define keys (remove-duplicates (map third (property-set->list (document-properties document)))))
  (commit-structure! ctx label
    (text-change document edits #:set (property-set->list (document-properties new)) #:remove (for/list ([key (in-list keys)]) (list 0 (string-length b) key)))))
