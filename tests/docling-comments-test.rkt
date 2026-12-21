#lang racket/base
;; A Docling page's comments in the shared Comments panel (docling-view.rkt, annotations.rkt,
;; docs/DOCLING-MODE-DESIGN.md §0, §2): read from the notes layer with the page, anchored on the
;; commented paragraph's text, carried across edits by Track 3's session store, shown with their
;; author and time, and never written unless they are changed: the file's notes layer is as it was.
(require "rally-window.rkt")   ; first: Rally's headless host, the app's window on it and its loop
(require "isolated-home.rkt")   ; second: before any ../rackmac module reads a setting
(require rackunit racket/file racket/class racket/list racket/string  racket/runtime-path
         "../rackmac/editor.rkt" "../rackmac/mode.rkt" "../rackmac/modes.rkt" "../rackmac/command.rkt"
         "../rackmac/annotations.rkt" "../rackmac/document.rkt"
         "../rackmac/ext/docling/lang-docling.rkt" "../rackmac/ext/docling/docling-view.rkt" "docling-page-util.rkt"
         "../rackmac/ext/markdown/md-format.rkt"
         "../rackmac/ext/docling/model/json.rkt")

(define dir (make-temporary-file "rackmac-docling-comments~a" 'directory))
(void (putenv "RACKMAC_HOME" (path->string dir)))
(define-runtime-path fixtures "data/docling")
(define (open-text name text)
  (define p (make-temporary-file (string-append "~a-" name) #f dir))
  (call-with-output-file p #:exists 'truncate (lambda (o) (write-string text o)))
  (open-file! p))
(define (fixture name) (file->string (build-path fixtures name)))
(define (open name) (open-text name (fixture name)))
(define comments "docx_comments.docx.json")
(define (pos-of b str)
  (define m (regexp-match-positions (regexp-quote str) (page-chars b)))
  (and m (caar m)))
(define (range a) (let-values ([(s e) (annotation-range a)]) (cons s e)))

(test-case "each comment is an annotation on the paragraph it comments, with author, time and text"
  (define b (open comments))
  (define as (document-annotations b))
  (check-equal? (length as) 3)
  (define a1 (first as))
  (check-equal? (annotation-id a1) (cons "#/groups/0" 0))
  (check-equal? (annotation-author a1) "John Reviewer")
  (check-equal? (annotation-text a1) "This is a sample reviewer comment on the first paragraph.")
  (check-equal? (annotation-time a1) 1767505687 "2026-01-04T05:48:07Z in seconds")
  (check-eq? (annotation-kind a1) 'comment)
  (check-eq? (annotation-state a1) 'open)
  (check-equal? (annotation-replies a1) '())
  (define par "This is the first paragraph that has a comment attached to it.")
  (check-equal? (range a1) (cons (pos-of b par) (+ (pos-of b par) (string-length par))) "the paragraph's text")
  (check-equal? (annotation-quote b a1) par)
  (check-equal? (annotation-author (second as)) "Jane Editor")
  (check-equal? (annotation-author (third as)) "" "an anonymous comment")
  (check-equal? (annotation-text (third as)) "Anonymous feedback on this paragraph.")
  (check-false (anchor-stale? (annotation-anchor a1))))

(test-case "the panel can show them and change them (docling-comments-edit-test), but not reply to or resolve them"
  (define b (open comments))
  (check-eq? (annotations-editable b) #t)
  (for ([cap '(add edit delete)]) (check-true (annotation-capable? b cap) (symbol->string cap)))
  (for ([cap '(reply resolve suggest)]) (check-false (annotation-capable? b cap) (symbol->string cap)))
  (check-exn exn:fail:user? (lambda () (reply-to! b (first (document-annotations b)) "x")))
  (define newer (open-text "newer.json" (string-replace (fixture comments) "\"1.10.0\"" "\"1.11.0\"")))
  (check-regexp-match #rx"read-only" (annotations-editable newer))
  (check-equal? (length (document-annotations newer)) 3 "a newer schema's comments are still shown"))

(test-case "reading comments leaves the file as it was, and switching Language removes them"
  (define b (open comments))
  (check-equal? (bytes->string/utf-8 (send b file-bytes)) (fixture comments))
  (send b set-mode! 'text-mode)
  (check-equal? (document-annotations b) '())
  (send b set-mode! 'docling-mode)
  (check-equal? (length (document-annotations b)) 3))

(test-case "a comment stays on its paragraph through typing, formatting, undo and re-rendering"
  (define b (open comments))
  (define par "This is the first paragraph that has a comment attached to it.")
  (define start (pos-of b par))
  (define before (range (first (document-annotations b))))
  (send (pg b) insert "Really! " start)               ; before the paragraph's first character: stays outside
  (check-equal? (range (first (document-annotations b))) (cons (+ (car before) 8) (+ (cdr before) 8)))
  (send (pg b) insert " Indeed." (+ (cdr before) 8))                 ; at the end: stays outside
  (check-equal? (range (first (document-annotations b))) (cons (+ (car before) 8) (+ (cdr before) 8)))
  (send (pg b) insert "very " (+ (car before) 8 (string-length "This is the first ")))
  (check-equal? (range (first (document-annotations b))) (cons (+ (car before) 8) (+ (cdr before) 8 5)) "typed inside: the range grows")
  (check-eq? (annotation-state (first (document-annotations b))) 'open)
  (define r (range (first (document-annotations b))))
  ;; formatting rebuilds the paragraph's snips, not its text
  (set-current-buffer! b)
  (send (pg b) set-position (+ (car r) 8))
  (run-command 'toggle-bold)
  (check-equal? (range (first (document-annotations b))) r)
  (check-eq? (annotation-state (first (document-annotations b))) 'open)
  (send (pg b) undo)
  (check-equal? (range (first (document-annotations b))) r "undoing the formatting")
  (check-eq? (annotation-state (first (document-annotations b))) 'open)
  (send (pg b) redo)
  (check-equal? (range (first (document-annotations b))) r)
  (check-false (anchor-stale? (annotation-anchor (first (document-annotations b)))))
  (docling-rerender! b)
  (check-equal? (length (document-annotations b)) 3 "re-rendered")
  (check-equal? (annotation-text (first (document-annotations b))) "This is a sample reviewer comment on the first paragraph."))

(test-case "a comment whose prefix does not parse shows its raw text; a bad time is no time"
  (define raw (string-replace (string-replace (fixture comments) "[author: John Reviewer (JR), time: 2026-01-04T05:48:07.000+00:00]: This is" "[note] This is")
                              "time: 2026-01-04T05:48:07.000+00:00]: Anonymous" "time: yesterday]: Anonymous"))
  (define b (open-text "raw.json" raw))
  (define as (document-annotations b))
  (check-equal? (annotation-text (first as)) "[note] This is a sample reviewer comment on the first paragraph.")
  (check-equal? (annotation-author (first as)) "")
  (check-false (annotation-time (third as)))
  (check-equal? (annotation-text (third as)) "Anonymous feedback on this paragraph."))

(test-case "one comment on several items is one annotation for each"
  (define d (string->jdoc (fixture comments)))
  (define v (jdoc-value d))
  (define texts (jref v "texts"))
  (define (add-comment-ref it ref)
    (jset it "comments" (append (jref it "comments" '()) (list (jobj (list (cons "$ref" ref)))))))
  (define texts* (for/list ([t texts] [i (in-naturals)]) (if (= i 3) (add-comment-ref t "#/groups/0") t)))
  (define b (open-text "shared.json" (jdoc->string (struct-copy jdoc d [value (jset v "texts" texts*)]))))
  (define as (document-annotations b))
  (check-equal? (length as) 4)
  (check-equal? (map annotation-id as) (list (cons "#/groups/0" 0) (cons "#/groups/1" 0) (cons "#/groups/0" 1) (cons "#/groups/2" 0))
                "in reading order")
  (check-equal? (annotation-quote b (third as)) "This third paragraph has no comments attached to it.")
  (check-equal? (annotation-text (first as)) (annotation-text (third as))))

(test-case "a document without comments has none"
  (check-equal? (document-annotations (open "unit_test_formatting.docx.json")) '()))
