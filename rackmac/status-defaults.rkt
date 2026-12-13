#lang racket/base
;; The default status-bar segments: position, word/selection count, encoding, line ending,
;; Language and zoom. Registered through the same registry extensions use (rackmac/status.rkt).
(require racket/class "buffer-caret.rkt" racket/string "status.rkt" "editor.rkt" "mode.rkt" "hook.rkt" "theme.rkt" "fileio.rkt"
         "command.rkt" "document-kind.rkt"        ; Tools > Word Count
         "md-view.rkt" "md-view-commands.rkt")   ; the view segment and the command it runs
(provide word-count word-count-scans reset-word-count-scans! word-count-text)   ; test instrumentation

;; ---- word count: cached per buffer, invalidated on edits ------------------
;; Re-scanning the whole document on every cursor move would make typing feel slow in a
;; large document, so the count is kept until the buffer actually changes.
(define generations (make-weak-hasheq))     ; buffer -> generation, bumped by 'text-changed
(define cache (make-weak-hasheq))           ; buffer -> (cons generation count)
(define scans 0)                            ; how many times the text was actually re-scanned
(define (word-count-scans) scans)
(define (reset-word-count-scans!) (set! scans 0))

(add-hook! 'text-changed (lambda (b) (hash-update! generations b add1 0)))

(define (count-words s)
  (set! scans (add1 scans))
  (length (regexp-match* #px"\\S+" s)))

(define (word-count b)
  (define gen (hash-ref generations b 0))
  (define cached (hash-ref cache b #f))
  (cond [(and cached (= (car cached) gen)) (cdr cached)]
        [else (define n (count-words (send b document-text)))
              (hash-set! cache b (cons gen n))
              n]))

;; Tools > Word Count (toolbar-menus audit, 2026-10-11): what Word's Tools > Word Count and
;; Pages' Show Word Count give, as a status message rather than a dialog (docs/PRODUCT.md,
;; "Calm and safe"). The selection when there is one, else the whole document; the whole-document
;; word count is the cached one the status bar shows. Lives here because this module owns the
;; count; any document, not only notes (a reviewer wants the size of a script too).
(define (with-thousands n)
  (define s (number->string n))
  (define parts (let loop ([s s] [acc '()])
                  (if (<= (string-length s) 3) (cons s acc)
                      (loop (substring s 0 (- (string-length s) 3)) (cons (substring s (- (string-length s) 3)) acc)))))
  (string-join parts ","))

(define (plural n word) (format "~a ~a~a" (with-thousands n) word (if (= n 1) "" "s")))

(define (word-count-text b)
  (define sel (buffer-selection-or-false b))
  (define s (if sel (car sel) 0))
  (define e (if sel (cdr sel) 0))
  (define text (if (> e s) (send b document-text s e) (send b document-text)))
  (define words (if (> e s) (count-words text) (word-count b)))
  (define lines (add1 (for/sum ([c (in-string text)]) (if (char=? c #\newline) 1 0))))
  (format "~a~a, ~a, ~a" (if (> e s) "Selection: " "") (plural words "word") (plural (string-length text) "character")
          (plural lines "line")))

(define-command (show-word-count)
  #:when document-open?
  #:icon "info"
  #:aliases ("word count" "count words" "character count" "document statistics" "how many words")
  #:help "Show how many words, characters and lines the document (or the selection) has."
  #:title "Word Count" #:menu "Tools" #:menu-order 50 #:category "Tools"
  #:doc "Counts the selection when there is one, otherwise the whole document. Notes also show their word count in the status bar."
  (message "~a" (word-count-text (current-buffer))))

;; A "prose" Language is one whose chain includes text-mode (so Markdown counts, Racket does not).
(define (prose-mode? mode-sym) (and (memq 'text-mode (map mode-name (mode-chain mode-sym))) #t))

;; ---- segments --------------------------------------------------------------
;; #339: notes show words and Language, like a word processor; position, encoding and line
;; endings are for code. A note whose encoding or line endings are unusual (not UTF-8, not LF)
;; still shows them, since that matters when the file goes to someone else.

(define (prose-document?) (prose-mode? (send (current-buffer) get-mode)))

(add-status-segment! 'line-col
  (lambda ()
    (define b (current-buffer))
    (and (not (prose-document?)) (line-col-text b)))
  #:command 'goto-line #:hint "Click to go to a line" #:priority 100)

(define (line-col-text b)
  (define sel (buffer-selection-or-false b))
  (define pos (if sel (car sel) 0))
  (define para (send b position-paragraph pos))
  (define col (- pos (send b paragraph-start-position para)))
  (format "Ln ~a, Col ~a" (add1 para) (add1 col)))

(add-status-segment! 'words
  (lambda ()
    (define b (current-buffer))
    (define sel (buffer-selection-or-false b))
    (define n (if sel (- (cdr sel) (car sel)) 0))
    (cond [(> n 0) (format "~a selected" n)]
          [(prose-mode? (send b get-mode)) (format "~a words" (word-count b))]
          [else #f]))
  #:priority 10)

(add-status-segment! 'encoding
  (lambda ()
    (define enc (send (current-buffer) local-ref 'encoding 'utf-8))
    (and (not (and (prose-document?) (eq? enc 'utf-8))) (encoding-label enc)))
  #:command 'show-encoding #:hint "Click to see the file's encoding" #:priority 20)

(add-status-segment! 'eol
  (lambda ()
    (define eol (send (current-buffer) local-ref 'eol "\n"))
    (and (not (and (prose-document?) (equal? eol "\n"))) (eol-label eol)))
  #:command 'set-line-endings #:hint "Click to change line endings" #:priority 30)

(add-status-segment! 'language
  (lambda () (mode-display-name (send (current-buffer) get-mode)))
  #:command 'set-language #:hint "Click to change the Language" #:priority 70)

;; #269: which view a Markdown note is in, next to its Language; clicking switches.
(add-status-segment! 'markdown-view
  (lambda () (markdown-view-label (current-buffer)))
  #:command 'toggle-markdown-view
  #:hint "Click to switch between the formatted view and Markdown source" #:priority 60)

(add-status-segment! 'zoom
  (lambda () (format "~a%" (inexact->exact (round (* 100 (/ font-size (default-font-size)))))))
  #:command 'zoom-reset #:hint "Click to reset the zoom" #:priority 50)
