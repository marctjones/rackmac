#lang racket/base
;; Replace All on an engine Docling page (the find bar, ui/find-bar.rkt): the page's text holds a head
;; (U+FFFC) at the start of every paragraph, which Replace All must leave in place, and the page's guard
;; (docling-page.rkt) decides what an edit may do. The test records what really happens.
(require "no-front.rkt")   ; first: GUI tests must never take keyboard focus
(require rackunit racket/file racket/class racket/list racket/string racket/gui/base
         "isolated-home.rkt"
         (only-in "../rackmac/editor.rkt" set-current-buffer! open-file!)
         (only-in "../rackmac/ext/base/commands.rkt")
         (only-in "../rackmac/frame.rkt" make-main-frame)
         (only-in "../rackmac/window-bars.rkt" set-current-bars-window! make-bars-window)
         (only-in "../rackmac/ext/find/find-bar.rkt" find-bar-session)
         (only-in "../rackmac/ext/find/find-session.rkt" find-session-match-count)
         (only-in "../rackmac/ext/find/find-bar.rkt" show-find-bar! hide-find-bar! set-find-options! replace-all!)
         "../rackmac/hook.rkt" "../rackmac/modes.rkt" "../rackmac/ext/docling/lang-docling.rkt"
         "docling-page-util.rkt")

(define f (make-main-frame))
;; the find bar lives in the window bars (window-bars.rkt), drawn on Rally; here only its state
(set-current-bars-window! (make-bars-window))
(define dir (make-temporary-file "rackmac-find-docling~a" 'directory))

(define (item n text)
  (format "{\"self_ref\": \"#/texts/~a\", \"parent\": {\"$ref\": \"#/body\"}, \"children\": [], \"content_layer\": \"body\", \"label\": \"text\", \"prov\": [], \"orig\": \"~a\", \"text\": \"~a\"}" n text text))
(define (doc-json texts)
  (string-append
   "{\"schema_name\": \"DoclingDocument\", \"version\": \"1.10.0\", \"name\": \"find\", "
   "\"furniture\": {\"self_ref\": \"#/furniture\", \"children\": [], \"content_layer\": \"furniture\", \"name\": \"_root_\", \"label\": \"unspecified\"}, "
   "\"body\": {\"self_ref\": \"#/body\", \"children\": [" (string-join (for/list ([i (length texts)]) (format "{\"$ref\": \"#/texts/~a\"}" i)) ", ") "], \"content_layer\": \"body\", \"name\": \"_root_\", \"label\": \"unspecified\"}, "
   "\"groups\": [], \"texts\": [" (string-join (for/list ([t texts] [i (in-naturals)]) (item i t)) ", ")
   "], \"pictures\": [], \"tables\": [], \"key_value_items\": [], \"form_items\": [], \"pages\": {}}"))
(define (open texts)
  (define p (make-temporary-file "find~a.json" #f dir))
  (call-with-output-file p #:exists 'truncate (lambda (o) (write-string (doc-json texts) o)))
  (define b (open-file! p))
  (set-current-buffer! b)
  b)
(define (heads b) (for/sum ([c (in-string (page-chars b))]) (if (char=? c (integer->char #xFFFC)) 1 0)))

(test-case "Replace All on a Docling page keeps every paragraph head and changes no text"
  (define b (open '("cat one" "dog two" "cat three")))
  (define before (page-chars b))
  (define n (heads b))
  (check-true (>= n 3) "a head per paragraph")
  (define said '())
  (define (hear! . args) (set! said (cons args said)))
  (add-hook! 'echo hear!)
  (show-find-bar!)
  (set-find-options! "cat" #:replace "cow")
  (replace-all!)
  ;; The guard refuses a replacement across paragraphs: the heads, and so the page, stay as they were.
  (check-equal? (heads b) n "the heads survive")
  (check-equal? (page-chars b) before "the whole-range replacement is refused, nothing is half done")
  (remove-hook! 'echo hear!)
  (check-true (for/or ([a (in-list said)]) (regexp-match? #rx"not available" (format "~a" a)))
              "and it says so, rather than \"Replaced 2 occurrences\"")
  (check-false (for/or ([a (in-list said)]) (regexp-match? #rx"Replaced" (format "~a" a))))
  (hide-find-bar!))
