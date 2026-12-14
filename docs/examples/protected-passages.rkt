#lang racket/base
;; An example extension (docs/TEXT-ENGINE-DESIGN.md §4.4 and §7; #547): passages that cannot be edited,
;; and a log of every committed edit. It uses the three ways an extension takes part in an edit in
;; Rackmac's own text engine (Settings > Experimental), through rackmac/api alone:
;;
;; - a state field, `protected`, holding the protected passages of each document. Its update is pure:
;;   it maps the passages through each edit, so they follow the text as markers do.
;; - a transaction filter, which refuses an edit that would change a protected passage, saying why in
;;   the status bar. Pure, too: it only answers yes or no.
;; - a listener, which records each committed edit (what changed, and what the person did). Side
;;   effects belong only here: the filter may be asked about an edit that never happens.
;;
;; On a tab in Racket's text% (the setting off) none of this runs, and Rackmac says so once in
;; Messages; the commands are not offered there.
;;
;; To try it, copy it into the folder Rackmac loads extensions from (or `require` it from init.rkt).
;; - Protect Selection: the selected words can no longer be changed (typing right before or after them
;;   is still fine). They get a quiet wash.
;; - Remove Protection: every passage in this document can be edited again.
;; - Show Edit Log: the last edits, in Messages.
(require rackmac/api racket/list racket/string)
(provide protected edit-log clear-edit-log!)   ; for its test (tests/extension-transactions-test.rkt)

(declare-extension! #:name "Protected Passages" #:version "0.1"
                    #:doc "Passages of a document that cannot be edited, and a log of every edit.")

(register-decoration-set! 'example-protected #:style (decoration-style #:background 'line-highlight))

;; ---- the field: the protected passages, each (cons from to), sorted -----------------------------

(define (map-passages passages tr)
  (for*/list ([p (in-list passages)]
              ;; text typed at a passage's edge stays outside it
              [from (in-value (transaction-map-position tr (car p) #:side 'after))]
              [to (in-value (transaction-map-position tr (cdr p) #:side 'before))]
              #:when (< from to))
    (cons from to)))

(define-state-field protected
  #:init '()
  #:update (lambda (passages tr new-state) (if (null? passages) passages (map-passages passages tr))))

;; ---- the filter: refuse an edit that touches a protected passage ---------------------------------

;; Whether replacing from..to touches passage p: it removes some of it, or inserts inside it.
(define (touches? p from to)
  (if (= from to)
      (< (car p) from (cdr p))
      (and (< from (cdr p)) (> to (car p)))))

(add-transaction-filter!
 'example-protected-passages
 (lambda (state tr)
   (define passages (state-field-value state protected))
   (if (for*/or ([r (in-list (transaction-ranges tr))] [p (in-list passages)]) (touches? p (first r) (second r)))
       "That passage is protected. Use Remove Protection to edit it."
       #t)))

;; ---- the listener: a log of committed edits ------------------------------------------------------

(define entries '())    ; newest first, at most 200
(define (edit-log) (reverse entries))
(define (clear-edit-log!) (set! entries '()))

(add-transaction-listener!
 'example-edit-log
 (lambda (old new tr)
   (set! entries (take (cons (list (transaction-user-event tr) (transaction-ranges tr) (editor-state-length new)) entries)
                   (min 200 (add1 (length entries)))))))

;; ---- commands --------------------------------------------------------------------------------------

(define (on-engine?) (text-engine-buffer? (current-buffer)))

(define-command (example-protect-selection)
  #:title "Protect Selection"
  #:doc "The selected text can no longer be changed in this document, until Remove Protection."
  #:when on-engine?
  (define b (current-buffer))
  (define-values (s e) (buffer-selection b))
  (when (< s e)
    (define passages (sort (cons (cons s e) (buffer-field-value protected b)) < #:key car))
    (set-buffer-field-value! protected passages b)
    (set-buffer-decorations! 'example-protected passages b)))

(define-command (example-remove-protection)
  #:title "Remove Protection"
  #:doc "Every protected passage in this document can be edited again."
  #:when on-engine?
  (define b (current-buffer))
  (set-buffer-field-value! protected '() b)
  (clear-buffer-decorations! 'example-protected b))

(define-command (example-show-edit-log)
  #:title "Show Edit Log"
  #:doc "Lists the last edits in Messages."
  (for ([entry (in-list (take-right (edit-log) (min 20 (length entries))))])
    (log-message "~a: ~a (now ~a characters)"
                 (or (first entry) "edit")
                 (string-join (for/list ([r (in-list (second entry))]) (format "~a–~a → ~s" (first r) (second r) (third r))) ", ")
                 (third entry)))
  (show-messages!))
