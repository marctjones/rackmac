#lang racket/base
;; An example document provider (docs/PLATFORM-DESIGN.md §10.3; #544): a `.kv` file of `key = value`
;; lines opens as a two-column table instead of as text. It uses only rackmac/api.
;;
;; The pieces: a Language with a codec. The codec's load half reads the file's bytes into a model (a
;; list of key and value pairs) and attaches a document to the tab; its save half writes the model
;; back. The document starts from basic-document%, which does everything a document must, and
;; describes its view as a panel (a table of rows, and buttons under it), which Rackmac draws with its
;; own controls in the editor's place. Nothing here draws anything.
;;
;; The Language names its kind of document, 'key-value (`#:kind`; #560), so a .kv tab is not plain text
;; to the menus: its commands ask `active-kind` in their #:when, and their menu is on the bar only
;; while such a tab is in front, as the Table menu is for a CSV file.
(require rackmac/api racket/string)

(declare-extension! #:name "Key-Value Files" #:version "0.1"
                    #:doc "Shows a .kv file of key = value lines as a table.")

;; The model: the file's lines, each (cons key value), in order; `bytes` is the file as it was read,
;; written back as it was while nothing has changed.
(define (parse bs)
  (for*/list ([line (in-list (string-split (bytes->string/utf-8 bs #\?) "\n"))]
              [m (in-value (regexp-match #px"^\\s*([^=]*?)\\s*=\\s*(.*?)\\s*$" line))]
              #:when m)
    (cons (cadr m) (caddr m))))
(define (unparse pairs)
  (string->bytes/utf-8 (string-append* (for/list ([p (in-list pairs)]) (format "~a = ~a\n" (car p) (cdr p))))))

(define kv-document%
  (class basic-document%
    (init-field pairs bytes)
    (super-new)
    (inherit changed! edit-version)
    (define/public (get-pairs) pairs)
    ;; Sorts the lines by key: one change, so the tab is marked modified and the view redraws.
    (define/public (sort-by-key!)
      (set! pairs (sort pairs string<? #:key car))
      (changed!))
    (define/public (file-bytes-now) (if (zero? (edit-version)) bytes (unparse pairs)))
    (define/override (describe-view)
      (panel-table-view #:columns '("Key" "Value")
                        #:rows (lambda () (for/list ([p (in-list pairs)] [i (in-naturals)])
                                            (panel-row i (list (car p) (cdr p)) p)))
                        #:empty "This file has no key = value lines."))
    (define/override (view-actions)
      (list (panel-action "Sort by Key" (lambda (row) (sort-by-key!)) #:when (lambda (row) (pair? pairs)))))))

;; The view's action as a command too: in a "Key-Value" menu that is there only for this kind of tab.
(define (key-value-tab?) (eq? (active-kind) 'key-value))
(define-command (kv-sort-by-key)
  #:title "Sort by Key" #:menu "Key-Value" #:menu-order 10 #:when key-value-tab?
  #:doc "Sorts the lines of a key-value file by key."
  (define d (basic-document-of (current-buffer)))
  (when (is-a? d kv-document%) (send d sort-by-key!)))

(define (kv-load! tab bs)
  (detach-document! tab)
  (attach-document! tab (new kv-document% [tab tab] [pairs (parse bs)] [bytes bs])))
(define (kv-save tab)
  (define d (buffer-document tab))
  (if (is-a? d kv-document%) (send d file-bytes-now) #""))

(define-mode kv-mode
  #:label "Key-Value File"
  #:kind 'key-value
  #:files '("*.kv")
  #:codec (codec kv-load! kv-save)
  #:doc "A file of key = value lines, shown as a table.")
