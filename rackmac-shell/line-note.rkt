#lang racket/base
;; Add Note About This Line (rackmac #904): a note beside a program, with a link back to the line that the caret is in, and that line as it is now. All that are
;; made about one program go in one note, "tidy.py notes.md".
(require racket/contract/base racket/path racket/string net/uri-codec
         (only-in "../rally/rally/main.rkt" call-soon)
         (only-in "../rally/rally/editor.rkt" rope-length rope-line->offset rope-line-end rope-offset->line rope-ref-string sel-range-head selection-cursor selection-main)
         "../rackmac-kernel/main.rkt" (only-in "../rackmac-kernel/part/text.rkt" document-text)
         (only-in "entries.rkt" menu-item) "files.rkt" "links.rkt" (only-in "menus.rkt") "workspace.rkt")
(provide add-note-about-line
         (contract-out [note-about (-> string? exact-positive-integer? string? string?)]))      ; a file's name, the line's number and what is in it

(define (note-about name number line)
  ;; longer than any that the line has
  (define fence (make-string (apply max 3 (map (lambda (s) (add1 (string-length s))) (regexp-match* #rx"`+" line))) #\`))
  (format "## [~a, line ~a](~a#L~a)\n\n~a\n~a\n~a\n\n" (regexp-replace* #rx"[][\\\\*_`<]" name "\\\\&") number (uri-path-segment-encode name) number fence (string-trim line #:left? #f) fence))

(define (its-file ctx) (let ([record (context-record ctx)]) (and record (eq? (document-record-kind record) 'code) (path? (document-record-source record)) (document-record-source record))))

(define-command (add-note-about-line)
  #:title "Add &Note About This Line" #:help "Starts a note beside the program, with a link back to the line that the caret is in." #:repeatable? #f
  #:applies (lambda (ctx) (and (context-view ctx) (its-file ctx) #t))
  (let* ([path (its-file ctx)]
         [name (path->string (file-name-from-path path))]
         [text (document-text (context-value ctx))]
         [selection (view-state-selection (view-of (context-workspace ctx) (context-view ctx)))]
         [number (rope-offset->line text (if selection (min (sel-range-head (selection-main selection)) (rope-length text)) 0))]
         [words (note-about name number (rope-ref-string text (rope-line->offset text number) (rope-line-end text number)))])
    (define note (build-path (path-only path) (string-append name " notes.md")))
    (call-soon (lambda () (add-to! note words)))))
(void (register! 'menu-item 'add-note-about-line (menu-item 'add-note-about-line 'edit 5 7)))

(define (add-to! path words)
  (make-note! path)
  (define view (view-of-file path))
  (when view
    (define text (document-text (document-record-value (view-record (current-workspace) view))))
    (define end (rope-length text))
    (define between (if (or (zero? end) (string=? (rope-ref-string text (max 0 (- end 2)) end) "\n\n")) "" "\n\n"))
    (when (eq? (run-from-window! view 'replace-text (list (list end end (string-append between words)))) 'done)
      (update-view! view #:selection (selection-cursor (+ end (string-length between) (string-length words)))))))
