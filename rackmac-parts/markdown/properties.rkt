#lang rackmac/part
;; The front matter of a note, which is what stands between two lines of dashes at its start, as one line with the note's title and tags (rackmac #963). It opens where the caret is in
;; it: with a click, with Note Properties, or when Find goes there, and closes when the caret leaves. So nothing is typed before it unseen, and in a note that is opened the caret begins below it. Nothing is kept about it, and the file is as it was.
;; Note Fields shows the same in a form (rackmac-shell/note-fields.rkt).
(require racket/list racket/string rackmac/editor rackmac/markdown rackmac/shell rackmac/text "editing.rkt")
(provide add-properties!)

;; Where it ends, or #f: read from the look, which moves with every edit, as this is asked at each key. It is the only thing that is dim from the start of a note that begins so.
(define (end-in look text)
  (and (decoration-set? look) (>= (rope-length text) 7) (string=? (rope-ref-string text 0 3) "---")
       (for/first ([d (in-list (decorations-in look 0 1))] #:when (and (eq? (decoration-kind d) 'mark) (= (decoration-from d) 0) (> (decoration-to d) 3))) (decoration-to d))))
(define (end-of record) (end-in (hash-ref (document-record-derived record) 'markdown-look #f) (document-text (document-record-value record))))
(define (end-here ctx) (and (context-view ctx) (context-value ctx) (end-in (context-derived ctx 'markdown-look) (document-text (context-value ctx)))))

(define (in-it? selection end)
  (and selection
       (for/or ([r (in-list (selection-ranges selection))])
         (or (<= (sel-range-head r) end) (and (<= (sel-range-to r) end) (> (sel-range-to r) (sel-range-from r)))))))

;; ---- the line ---------------------------------------------------------------------------------------

;; The words for it, and the decoration, which stays the same one while they do.
(define last-shown (cons #f '()))      ; its text, and what shows
(define (closed text)
  (unless (equal? text (car last-shown))
    (define words (summary text))
    (set! last-shown (cons text (if words (list (decoration-set (list (replace-range 0 (string-length text) words #:style 'dim)))) '()))))
  (cdr last-shown))
(define (summary text)      ; or #f where it is none any more
  (define its (findf md:front-matter? (md:document-children (md:parse-document text #:extensions md:all-extensions))))
  (define fields (if its (md:front-matter-fields its) '()))
  (define (said . names)
    (or (for*/first ([f (in-list fields)] #:when (member (string-foldcase (car f)) names)) (cdr f)) ""))
  (define title (let ([t (said "title")]) (if (string? t) (string-normalize-spaces t) "")))
  (define tags (let ([t (said "tags" "tag" "keywords")]) (filter (lambda (s) (not (string=? s ""))) (map string-normalize-spaces (if (string? t) (string-split t ",") t)))))
  (define parts (append (if (string=? title "") '() (list title)) (if (null? tags) '() (list (string-join (map (lambda (t) (string-append "#" (string-trim t "#" #:right? #f))) tags) " ")))))
  (define names (append (map car fields) (if its (md:front-matter-skipped its) '())))
  (and its
       (string-append "\u25B8 "
                      (short (cond [(pair? parts) (string-join parts " \u00B7 ")]
                                   [(pair? names) (string-append "Properties: " (string-join names ", "))]
                                   [else "Properties"])))))
(define (short s) (if (> (string-length s) 120) (string-append (substring s 0 119) "\u2026") s))

(define (shown record selection)
  (define end (end-of record))
  (if (and end (not (in-it? selection end))) (closed (rope-ref-string (document-text (document-record-value record)) 0 end)) '()))

;; ---- the caret --------------------------------------------------------------------------------------

;; The start of the line below the front matter, which ends at end, or the end of the text.
(define (below text end)
  (define after (rope-ref-string text end (min (rope-length text) (+ end 200))))
  (+ end (cdr (first (or (regexp-match-positions #px"^[ \t]*\r?\n" after) '((0 . 0)))))))
;; The same for a text that has no look yet; 0 where there is none.
(define (start-of value)
  (define text (document-text value))
  (define first-part (rope-ref-string text 0 (min (rope-length text) 20000)))
  (define its (regexp-match-positions #px"^---[ \t]*\r?\n(?:[^\n]*\n)*?(?:---|[.]{3})[ \t]*(?=\r?\n|$)" first-part))
  (if its (below text (cdr (first its))) 0))
(define (open-or-close ctx)
  (define-values (text end) (values (document-text (context-value ctx)) (end-here ctx)))
  (define its (or (context-selection ctx) '(0 0)))
  (select! ctx (if (<= (second its) end)
                   (below text end)
                   (cdr (first (regexp-match-positions #rx"^[^\n]*\n[^\r\n]*" (rope-ref-string text 0 end)))))))      ; the end of the first property

(define (add-properties!)
  (define in-source (in-mode 'markdown-source #:kind 'markdown))
  (register! 'selection-decorations 'markdown-properties shown #:scope here)
  (register! 'selection-decorations 'markdown-properties (lambda (_record _selection) '()) #:scope in-source)
  (register! 'text-start 'markdown start-of #:scope here)
  (for ([scope (in-list (list here in-source))] [applies (in-list (list (lambda (ctx) (and (end-here ctx) #t)) (lambda (_ctx) #f)))])
    (add-command! 'note-properties "Note &Properties" "Opens the lines at the start of a note that hold its title, tags and other properties, and closes them again." open-or-close
                  #:applies applies #:repeatable? #f #:scope scope))
  (register! 'menu-item 'note-properties (menu-item 'note-properties 'view 15 50) #:scope here))
