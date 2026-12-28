#lang racket/base
;; A note as somebody without Rackmac should get it (rackmac #769): with the answer of each view in the place of its question. What writes a note as another format starts from
;; text-with-results; Save a Copy with Results writes it as Markdown. The note itself stays as it is.
(require racket/contract/base racket/file racket/list racket/path racket/string
         (only-in "../rally/rally/main.rkt" call-soon choose-file) (only-in "../rally/rally/editor.rkt" rope->string)
         (except-in "../rackmac-kernel/main.rkt" register! define-command) "markdown-as-shell.rkt" (only-in "../rackmac-kernel/files.rkt" may-be-granted? write-whole-file!) (only-in "../rackmac-kernel/part/text.rkt" document-text)
         (prefix-in md: "../rackmac-markdown/main.rkt") (only-in "../rackmac-markdown/tables.rkt" blocks-in) "../rackmac-notes/view-query.rkt" "../rackmac-notes/view-table.rkt"
         (only-in "folders.rkt" listed-notes name-of tell!) "menus.rkt" "note-views.rkt" "workspace.rkt" "markdown-view.rkt" (only-in "note-blocks.rkt" view-block? view-words))
(provide add-markdown-results!
         (contract-out
          ;; this: the title of the note. done: is given the text, on the window's thread, at once when it has no view. For the window's thread.
          [text-with-results (-> string? (or/c #f string?) (-> string? any) void?)]))

(define (text-with-results text this done)
  (define views (if (regexp-match? #rx"(?i:```|~~~)" text) (filter view-block? (blocks-in (md:document-children (md:parse-document text #:extensions md:all-extensions)))) '()))
  (define break (if (regexp-match? #rx"\r\n" text) "\r\n" "\n"))
  ;; one after another, from the last, so that the places of those before it stay
  (let next ([left (reverse views)] [text text])
    (cond
      [(null? left) (void (done text))]
      [else
       (define b (first left))
       (define-values (from to) (values (md:block-start b) (md:block-end b)))
       (ask-notes! (view-words text b) this
                   (lambda (a)
                     (define end (if (regexp-match? #rx"\n$" (substring text from to)) break ""))
                     (next (rest left) (string-append (substring text 0 from) (results a break) end (substring text to)))))])))

(define (results a break)
  (cond
    [(string? a) (string-append "*This list could not be made: " (regexp-replace* #px"[*_`\\[\\]<>\\\\]" a "\\\\&") "*")]
    [(null? (answer-groups a)) "*Nothing found*"]
    [else
     (define hidden (- (answer-found a) (length (remove-duplicates (append-map (lambda (g) (map row-record (group-rows g))) (answer-groups a)) eq?))))
     (string-append (answer-table a #:line-break break) (if (positive? hidden) (format "~a~a*\u2026 and ~a more*" break break hidden) ""))]))

(define (is-note? ctx) (let ([r (context-record ctx)]) (and (context-view ctx) r (eq? (document-record-kind r) 'markdown))))
(define (add-markdown-results!)
(define-command (save-with-results)
  #:title "Save a Copy with Res&ults\u2026" #:repeatable? #f #:applies is-note? #:scope (in-kind 'markdown)
  #:help "Saves a copy of this note in which each view is a plain table with what it shows now, for somebody who does not have your notes."
  (let* ([text (rope->string (document-text (context-value ctx)))] [source (document-record-source (context-record ctx))] [path (and (path? source) source)] [title (and path (stem-of-path path))])
    (call-soon
     (lambda ()
       (choose-file #f 'save #:name (string-append (or title "Note") " with results.md") #:title "Save a Copy with Results"
                    (lambda (paths)
                      (when paths
                        (define to (simple-form-path (first paths)))
                        (cond
                          ;; a copy in the place of a note would take that note's text away
                          [(or (equal? to path) (hash-has-key? (listed-notes) (path->string to))) (tell! "That is one of your notes. Choose another name for the copy.")]
                          [(not (may-be-granted? to)) (tell! "The copy cannot be written there.")]
                          [else
                           (text-with-results text title
                             (lambda (made)
                               (with-handlers ([exn:fail? (lambda (e) (tell! (string-append "The copy was not written. " (exn-message e))))])
                                 (write-whole-file! to (string->bytes/utf-8 made))
                                 (change-workspace! (message-change (make-message (format "\u201C~a\u201D has the note with its results as they are now." (name-of to))))))))]))))))))
(void (register! 'menu-item 'save-with-results (menu-item 'save-with-results 'file 30 60) #:scope (in-kind 'markdown))))
