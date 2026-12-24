#lang rackmac/part
;; The References menu of a Word document: cross-references to headings and numbered paragraphs. In the file each is a field of Word's, which says again what its
;; place is called when it is brought up to date, here or in Word.
(require racket/list rackmac/docx rackmac/shell rackmac/text "file.rkt" "format.rkt" "tracked.rkt" "typing.rkt")
(provide add-reference-commands!)

(define (add-reference-commands! here)
  (register! 'menu 'word-references (menu-title "Re&ferences" 26) #:scope here)
  (add-command! here 'word-reference "Cross-&Reference\u2026" "Puts in the number of a numbered paragraph, or the words of a heading, and follows them when they change."
                refer! #f 10 10 #:menu 'word-references #:arguments (list (make-argument 'place word-place-type #:prompt "Refer to")))
  (add-command! here 'word-update-references "&Update Cross-References" "Brings every cross-reference up to date with the place that it is to."
                (lambda (ctx) (remake! ctx "Update Cross-References" (lambda (bytes) (references-updated bytes (tracked ctx))))) #f 10 20 #:menu 'word-references))

(define (tracked ctx) (and (tracking? (context-value ctx)) (stamp ctx)))

;; Where something is put in: the caret, or the end of what is selected, when words could be typed there.
(define (place-for ctx)
  (define document (context-value ctx))
  (define at (second (context-selection ctx)))
  (define end (paragraph-end document at))
  (unless (and (changeable? document end) (null? (filter (lambda (f) (and (memq (third f) '(word-field deleted)) (< (first f) at (second f)))) (property-set-in (document-properties document) (max 0 (sub1 at)) (add1 at)))))
    (error "Nothing can be put in here."))
  at)
(define (refer! ctx place)
  (define at (place-for ctx))
  (remake! ctx "Cross-Reference" (lambda (bytes) (reference-added bytes at (word-place-at place) (tracked ctx)))))
