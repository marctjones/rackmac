#lang racket/base
;; A Docling page's engine document (F5+F5b): the engine's document of kind 'docling (its state carries
;; plain text's extensions and the page field, docling-page.rkt), with the clipboard as a
;; page wants it. Copy copies the words: a head's placeholder is no text, a line break inside an item
;; is "\n" and a table's rows are lines. Paste puts text in as one paragraph's words (Enter splits
;; items; the guard refuses a line break typed or pasted into a paragraph).
(require racket/class racket/string
         "../../text-lib.rkt" "../../text-engine/document.rkt" "docling-page.rkt"
         (only-in "../../text-engine/view-core.rkt" view-clipboard-writer view-clipboard-reader)
         (only-in "../../hook.rkt" run-hook))
(provide docling-document% page-clean-text)

;; The words of [from, to) of state s, as Copy gives them.
(define (page-clean-text s from to)
  (define t (editor-state-text s))
  (define str (text-ref-string t from to))
  (define units (state-page-units s))
  (define by-pos
    (for/hasheqv ([d (in-list (decorations-in units from (max to (add1 from))))]
                  #:when (and (<= from (decoration-from d)) (< (decoration-from d) to)))
      (values (decoration-from d) (decoration-spec d))))
  (define out (open-output-string))
  (for ([c (in-string str)] [k (in-naturals from)])
    (define u (hash-ref by-pos k #f))
    (cond
      [(dl-head? u) (void)]
      [(dl-break? u) (write-char (dl-break-ch u) out)]
      [(char=? c row-char) (write-char #\newline out)]
      [else (write-char c out)]))
  (get-output-string out))

(define docling-document%
  (class engine-document%
    (inherit get-state get-start-position get-end-position insert get-tab)
    (super-new [kind 'docling])
    ;; The page's edit guard and Backspace handler are made for one view, so it is never split and
    ;; moves its one view to the window that shows it.
    (define/override (one-view-reason) "A Docling page can't be split.")
    ;; A backup holds the file: the document's JSON with the edits written in (the tab's codec, as
    ;; Save makes it, cached until the next edit), never the page's rendering. lang-docling.rkt's
    ;; restorer reads it back as a page.
    (define/override (backup-source)
      (values (string->text (bytes->string/utf-8 (send (get-tab) file-bytes) #\?)) (get-start-position)))
    (define/override (copy [extend? #f] [time 0] . _)
      (define s (get-start-position))
      (define e (get-end-position))
      (when (< s e)
        (define t (page-clean-text (get-state) s e))
        ((view-clipboard-writer) t time)
        (run-hook 'text-copied this t)))
    (define/override (paste . _)
      (define t ((view-clipboard-reader)))
      (when (and (string? t) (not (string=? t "")))
        (insert (regexp-replace* #px"[\r\n]+" (string-trim t #px"[\r\n]+") " "))))))
