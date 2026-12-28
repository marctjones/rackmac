#lang racket/base
;; Renaming a heading of a note with the links that lead to it, in this note and in others (rackmac #767).
(provide add-markdown-headings!)
(require racket/list racket/string
         (only-in "../rally/rally/main.rkt" call-soon) (only-in "../rally/rally/text.rkt" apply-edits edit)
         (only-in "../rally/rally/editor.rkt" rope->string sel-range-from selection-cursor selection-main)
         (except-in "../rackmac-kernel/main.rkt" register! define-command) "markdown-as-shell.rkt" (only-in "../rackmac-kernel/part/text.rkt" document-text)
         (prefix-in md: "../rackmac-markdown/main.rkt") (only-in "../rackmac-markdown/index.rkt" document-headings) (only-in "../rackmac-markdown/headings.rkt" inlines->text)
         (only-in "commands.rkt" edit-document! read-only-document?) "entries.rkt" "folders.rkt" "links.rkt" "menus.rkt" "note-changes.rkt" "note-links.rkt" "note-rename.rkt"
         "note-texts.rkt" (only-in "outline.rkt") "typing.rkt" "workspace.rkt" "markdown-parse.rkt")

(define here (in-kind 'markdown))
(define (in-note? ctx)
  (define record (context-record ctx))
  (and (context-view ctx) record (eq? (document-record-kind record) 'markdown) (not (read-only-document? record))))

(define (title-of h) (string-trim (inlines->text (md:block-inlines h))))
;; The heading of the row that was chosen in the outline, or else the one the caret is under; #f above the first.
(define (heading-of ctx)
  (define s (context-subject ctx))
  (define chosen (or (subject-focus s) (let ([all (subject-selection s)]) (and (pair? all) (first all)))))
  (define v (if (presented? chosen) (presented-value chosen) chosen))
  (define caret (sel-range-from (selection-main (or (view-state-selection (view-of (context-workspace ctx) (context-view ctx))) (selection-cursor 0)))))
  (define at (if (outline-entry? v) (outline-entry-position v) caret))
  (define doc (parsed (context-value ctx)))
  ;; one in a quote or a list has nothing under it, as in the outline
  (define outermost (filter md:heading? (md:document-children doc)))
  (for/last ([h (in-list (document-headings doc))] #:break (> (md:block-start h) at) #:when (or (memq h outermost) (<= at (md:block-end h)))) h))
;; Where its words are, without the marks round them and a word such as TODO at their start.
(define (words-place text h)
  (define pieces (md:heading-segments h))
  (define start (md:segment-source-start (first pieces)))
  (define end (let ([s (last pieces)]) (+ (md:segment-source-start s) (md:segment-source-length s))))
  (define key (md:heading-keyword h))
  (define from (if key (+ start (cdar (regexp-match-positions (pregexp (string-append "^" (regexp-quote key) "\\s*")) (substring text start end)))) start))
  (values from end))
(define (words-now ctx)
  (define h (and (in-note? ctx) (heading-of ctx)))
  (and h (let*-values ([(text) (rope->string (document-text (context-value ctx)))] [(from to) (words-place text h)]) (string-normalize-spaces (substring text from to)))))

(define (add-markdown-headings!)
(define-command (rename-heading [words string-type #:prompt "New words for the heading" #:default words-now])
  #:title "Rename Headin&g\u2026" #:help "Gives the heading that the caret is under other words, and changes the links to it." #:applies in-note? #:scope here #:repeatable? #f
  (let ()
    (define h (heading-of ctx))
    (unless h (raise-user-error "There is no heading here."))
    (define new (string-normalize-spaces words))
    (define text (rope->string (document-text (context-value ctx))))
    (define-values (from to) (words-place text h))
    (define change (list from to new))
    ;; what it says once it is there: the words may have marks
    (define then
      (findf (lambda (n) (= (md:block-start n) (md:block-start h)))
             (document-headings (md:parse-document (apply-edits text (list (edit from to new))) #:extensions md:all-extensions))))
    (when (or (string=? new "") (not then) (string=? (title-of then) "")) (raise-user-error "A heading needs words."))
    (define-values (old-title title) (values (title-of h) (title-of then)))
    (define others (remq h (document-headings (parsed (context-value ctx)))))
    (define (has? hs s) (ormap (lambda (o) (string=? (slug (title-of o)) (slug s))) hs))
    (define path (document-record-source (context-record ctx)))
    ;; a link leads to the first heading with its words
    (define leads-here?
      (and (not (string=? (slug old-title) (slug title))) (not (has? (filter (lambda (o) (< (md:block-start o) (md:block-start h))) others) old-title))))
    (define (to-it links) (if leads-here? (filter (lambda (l) (and (note-link-heading l) (string=? (slug (note-link-heading l)) (slug old-title)))) links) '()))
    (define (edits text links) (for/list ([l (in-list links)]) (link-to-heading text l title)))
    (define file (and (path? path) path))
    (define view (context-view ctx))
    (define links (links-in text file))
    (define its-own (to-it (append (filter (lambda (l) (not (note-link-path l))) links) (if file (filter (lambda (l) (and (note-link-path l) (same-file? (note-link-path l) file))) links) '()))))
    (define here-edits (without-overlaps (sort (cons change (edits text its-own)) < #:key first)))
    (define (check-clear n)
      (when (and (positive? n) (has? others title)) (raise-user-error (format "There is another heading \u201C~a\u201D here, and the links to this one would lead to that." title))))
    (check-clear (length its-own))
    (define (only-here!) (edit-document! ctx here-edits #:label "Rename Heading"))
    (cond
      [(not (and file leads-here? (any-notes-folder?))) (only-here!)]
      [else
       (define (changes-in notes left-out)
         (define index (notes-index notes left-out))
         (define (to-this? l) (let ([to (link-note index l)]) (and to (same-file? to file))))
         (cons (length left-out)
               (for*/list ([n (in-list notes)] #:unless (same-file? (note-text-path n) file)
                           [found (in-value (to-it (filter to-this? (note-text-links n))))] #:when (pair? found))
                 (note-change (note-text-path n) (note-text-text n) (sort (edits (note-text-text n) found) < #:key first)))))
       (define (go! answer)
         (define changes (cdr answer))
         (define (rename! also)
           (try! "The heading was not renamed"
                 (lambda ()
                   (check-clear (length also))
                   (cond [(pair? also) (change-notes! old-title title (cons (note-change file text here-edits) also))]
                         [(equal? (open-text file) text) (void (send-edits! view 'replace-text here-edits))]
                         [else (raise-user-error "the note was changed meanwhile")]))))
         (ask-about-links! old-title (length changes) (car answer) "Links that are left lead to the note, and not to the heading."
                           (lambda (change?) (rename! (if change? changes '())))))
       (call-soon (lambda () (call-with-notes! (lambda (grants) (with-note-texts! grants changes-in go!)))))])))
;; A link in the heading itself is in the words that are replaced.
(define (without-overlaps edits)
  (for/fold ([kept '()] #:result (reverse kept)) ([e (in-list edits)])
    (if (and (pair? kept) (< (first e) (second (first kept)))) kept (cons e kept))))

(void (register! 'menu-item 'rename-heading (menu-item 'rename-heading 'format 25 90) #:scope here)))
