#lang racket/base
;; The links that lead to a heading of a note, in that note and in the others, when the heading gets other words (rackmac #767). What the heading says is the Markdown part's
;; (rackmac-parts/markdown/headings.rkt), which runs this command; the notes are read and written here.
(require racket/contract/base racket/list
         (only-in "../rally/rally/main.rkt" call-soon) (only-in "../rally/rally/editor.rkt" rope->string)
         "../rackmac-kernel/main.rkt" (only-in "../rackmac-kernel/part/text.rkt" document-text)
         (only-in "commands.rkt" edit-document! read-only-document? text-edits-type) "folders.rkt" "links.rkt" "note-changes.rkt" "note-links.rkt" "note-rename.rkt" "note-texts.rkt" "typing.rkt")
(provide change-heading)

;; edits: what changes in the heading itself. old, new: what it says without its marks, before and after. clash?: whether another heading of the note says the new words, so that the
;; links would lead to that. The links to the old words are taken for links to this heading.
(define-command (change-heading [edits text-edits-type] [old string-type] [new string-type] [clash? boolean-type])
  #:title "Change a Heading and the Links to It" #:help "Gives a heading other words, and changes the links that lead to it in this note and in others." #:repeatable? #f
  #:applies (lambda (ctx) (let ([record (context-record ctx)]) (and (context-view ctx) record (eq? (document-record-kind record) 'markdown) (not (read-only-document? record)))))
  (let ()
    (define text (rope->string (document-text (context-value ctx))))
    (define path (document-record-source (context-record ctx)))
    (define file (and (path? path) path))
    (define view (context-view ctx))
    (define (to-it links) (filter (lambda (l) (and (note-link-heading l) (string=? (slug (note-link-heading l)) (slug old)))) links))
    (define (link-edits text links) (for/list ([l (in-list links)]) (link-to-heading text l new)))
    (define its-own (to-it (filter (lambda (l) (or (not (note-link-path l)) (and file (same-file? (note-link-path l) file)))) (links-in text file))))
    (define here-edits (without-overlaps (sort (append edits (link-edits text its-own)) < #:key first)))
    (define (check-clear links)
      (when (and clash? (pair? links)) (raise-user-error (format "There is another heading \u201C~a\u201D here, and the links to this one would lead to that." new))))
    (check-clear its-own)
    (cond
      [(not (and file (any-notes-folder?))) (edit-document! ctx here-edits #:label "Rename Heading")]
      [else
       (define (changes-in notes left-out)
         (define index (notes-index notes left-out))
         (define (to-this? l) (let ([to (link-note index l)]) (and to (same-file? to file))))
         (cons (length left-out)
               (for*/list ([n (in-list notes)] #:unless (same-file? (note-text-path n) file)
                           [found (in-value (to-it (filter to-this? (note-text-links n))))] #:when (pair? found))
                 (note-change (note-text-path n) (note-text-text n) (sort (link-edits (note-text-text n) found) < #:key first)))))
       (define (go! answer)
         (define changes (cdr answer))
         (define (rename! also)
           (try! "The heading was not renamed"
                 (lambda ()
                   (check-clear also)
                   (cond [(pair? also) (change-notes! old new (cons (note-change file text here-edits) also))]
                         [(equal? (open-text file) text) (void (send-edits! view 'replace-text here-edits))]
                         [else (raise-user-error "the note was changed meanwhile")]))))
         (ask-about-links! old (length changes) (car answer) "Links that are left lead to the note, and not to the heading."
                           (lambda (change?) (rename! (if change? changes '())))))
       (call-soon (lambda () (call-with-notes! (lambda (grants) (with-note-texts! grants changes-in go!)))))])))
;; A link in the heading itself is in the words that are replaced.
(define (without-overlaps edits)
  (for/fold ([kept '()] #:result (reverse kept)) ([e (in-list edits)])
    (if (and (pair? kept) (< (first e) (second (first kept)))) kept (cons e kept))))
