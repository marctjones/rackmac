#lang racket/base
;; Paste with Formatting in a document that has formatting itself, such as a .docx: what another program copied comes in with its bold, links, headings, lists and
;; alignment. Paste puts only the words of another program there, as in a note (docs/DECISIONS.md, 2026-12-18), and what was copied in Rackmac as it was (arrivals.rkt).
;; A kind of document that has a styled-paste of its own puts the command in its Edit menu.
;; A note has a command of its own, which makes Markdown of it (rackmac-parts/markdown/arrivals.rkt, brought-in.rkt).
(require racket/list racket/string
         (only-in "../rally/rally/main.rkt" call-soon signal-peek)
         (only-in "../rally/rally/transfer.rkt" request-clipboard)
         (only-in "../rally/rally/editor.rkt" rope-length rope->string)
         "../rackmac-kernel/main.rkt" (only-in "../rackmac-kernel/part/text.rkt" document-text)
         "arrivals.rkt" (only-in "commands.rkt" read-only-document?) "elsewhere.rkt" "menus.rkt" "workspace.rkt")

(define (tell! words) (change-workspace! (message-change (make-message words #:level 'warning))))

(define-command (paste-with-formatting)
  #:title "Paste with &Formatting" #:repeatable? #f
  #:help "Pastes what was copied in another program with its headings, lists, links, bold and italic. Paste puts only the words there."
  #:applies (lambda (ctx)
              (and (context-view ctx) (context-record ctx) (not (read-only-document? (context-record ctx))) (takes-styled? (context-view ctx))))
  (let ([view (context-view ctx)]) (call-soon (lambda () (ask! view '(html rtf text))))))

(define (ask! view forms)
  (request-clipboard forms
    (lambda (form value)
      (case form
        [(#f) (tell! "There is no text to paste.")]
        [(text) (put! view (words->document value))]
        [else (void (thread (lambda ()
                              (define made (elsewhere 'read-copied #:parallel? #f (lambda () ((if (eq? form 'html) html->document rtf->document) value))))
                              (call-soon (lambda ()
                                           ;; it says nothing that can be read, or more than is read: the next form
                                           (if (and made (not (string? made)) (not (string=? (string-trim (rope->string (document-text made))) "")))
                                               (put! view made)
                                               (ask! view (rest (memq form forms)))))))))]))))
(define (put! view document) (when (and document (view-record (signal-peek workspace-signal) view)) (void (apply paste-styled! view (whole document)))))
