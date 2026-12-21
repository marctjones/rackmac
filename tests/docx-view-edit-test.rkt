#lang racket/base
;; Typing in the Word document view (docs/RICH-DOCUMENTS-DESIGN.md §4.2 and §7.1, rd-view-edit, #448):
;; the spike's checks 6 to 8 as tests, driven through the NSTextView itself the way the text system
;; and input methods drive it (insertText:replacementRange:, deleteBackward:, setMarkedText:...,
;; unmarkText), in the real, hidden main window.
;;   6. Interception: the text system's edit is refused and sent to the model; typing "abc" is one
;;      insertion, deleting original text in track mode leaves it struck through at the same length.
;;   7. Undo is the model's, one step per typed run, per paste, per deletion.
;;   8. Marked text (input methods) lives in the storage alone; the commit is one model insertion.
;; Nothing is judged by looking: the storage's text and attributes are read back and compared with the
;; document, and the storage patched per paragraph is compared with one filled from scratch.
(require "rally-window.rkt")   ; first: Rally's headless host, the app's window on it and its loop
(require "isolated-home.rkt")
(require rackunit racket/class racket/list racket/string racket/file
         ffi/unsafe ffi/unsafe/objc
         "../rackmac/editor.rkt" "../rackmac/mode.rkt" "../rackmac/document-view.rkt"
         "../rackmac/ext/word/docx-document.rkt" (only-in "../rackmac/buffer-caret.rkt" buffer-text) (only-in "../rackmac/ext/base/status-defaults.rkt" word-count) "../rackmac/ext/word/docx-view.rkt" "../rackmac/ext/word/lang-docx.rkt"
         (only-in "../rackmac/ext/word/docx-lib.rkt" open-docx projection-suggestions)
         "../rackmac-docx/tests/build.rkt")

(define-cstruct _NSRange ([location _ulong] [length _ulong]))
(define not-found #x7FFFFFFFFFFFFFFF)
(define (ns s) (tell (tell (objc_lookUpClass "NSString") alloc) initWithUTF8String: #:type _string s))

(define f (open-test-window!))
(define (pump [n 8]) (for ([i n]) (pump-for! 0.01)))

(define dir (make-temporary-file "rackmac-docxedit~a" 'directory))
(define (para id text) (format "<w:p w14:paraId=\"~a\"><w:r><w:t xml:space=\"preserve\">~a</w:t></w:r></w:p>" id text))
(define (open-sample)
  (define p (build-path dir (format "sample~a.docx" (current-milliseconds))))
  (call-with-output-file p #:exists 'truncate
    (lambda (o) (write-bytes (docx-bytes (string-append (para "00000001" "The Company shall pay the fee within thirty days.")
                                                        (para "00000002" "Notice must be given in writing.")
                                                        (para "00000003" "The end."))) o)))
  (define b (open-file! p))
  (set-current-buffer! b)
  (pump)
  b)

(define (view) (main-document-view))
(define (tv) (send (view) get-text-view))
(define (type! s) (tellv (tv) insertText: (ns s) replacementRange: #:type _NSRange (make-NSRange not-found 0)))
(define (backspace!) (tellv (tv) deleteBackward: #f))
(define (select! loc [len 0]) (tellv (tv) setSelectedRange: #:type _NSRange (make-NSRange loc len)) (pump 3))
(define (marked! s) (tellv (tv) setMarkedText: (ns s) selectedRange: #:type _NSRange (make-NSRange (string-length s) 0)
                           replacementRange: #:type _NSRange (make-NSRange not-found 0)))
(define (marking?) (tell #:type _bool (tv) hasMarkedText))
(define (doc) (current-document))
(define (doc-text) (send (doc) document-text))
(define (stored) (storage-string (view)))
(define (selected) (let ([r (tell #:type _NSRange (tv) selectedRange)]) (cons (NSRange-location r) (NSRange-length r))))

;; the storage's look at every index, as the view draws it
(define (look)
  (for/list ([i (in-range (string-length (stored)))])
    (list (storage-attribute (view) 'color i) (storage-attribute (view) 'underline i)
          (storage-attribute (view) 'strike i) (storage-attribute (view) 'font-size i))))

(define (consistent?)
  (pump 3)
  (and (equal? (stored) (doc-text))
       (equal? (buffer-text (current-buffer)) (doc-text))))   ; the tab holds no text of its own (wave 3, K)
;; the patched storage is what a fill from scratch would give
(define (same-as-full-fill?)
  (define before (look))
  (send (view) refill!)                 ; no window: all of it
  (and (equal? before (look)) (equal? (stored) (doc-text))))

(test-case "(6) typing goes through the model: the text system's edit is refused, the storage is the projection"
  (define b (open-sample))
  (define d (doc))
  (check-false (send d typing-refusal))
  (select! 22)                                    ; after "The Company shall pay"
  (define words-before (word-count b))
  (for ([c '("a" "l" "l" " ")]) (type! c))
  (pump 3)
  (check-equal? (word-count b) (add1 words-before) "the word count's cache heard the edit ('text-changed)")
  (check-equal? (substring (doc-text) 0 30) "The Company shall pay all the ")
  (check-true (consistent?) "the storage and the tab hold the document's text")
  (check-equal? (selected) '(26 . 0) "the caret is after what was typed")
  (check-true (send d is-modified?))
  (check-true (send b is-modified?))
  (check-true (same-as-full-fill?) "patched per paragraph equals filled whole")
  (kill-buffer! b))

(test-case "(6) track mode: typing is one insertion by the author; deleting original text strikes it, same length"
  (define b (open-sample))
  (define d (doc))
  (send d set-track-changes! #t)
  (select! 22)
  (for ([c '("a" "l" "l" " ")]) (type! c))
  (check-equal? (length (projection-suggestions (send d get-projection))) 1 "one insertion holds the four characters")
  (check-equal? (storage-attribute (view) 'underline 23) 1 "shown underlined, in the author's color")
  (define at (car (car (regexp-match-positions #rx"fee" (doc-text)))))
  (define len (string-length (doc-text)))
  (select! at 3)
  (backspace!)
  (check-equal? (string-length (doc-text)) len "deleted text stays")
  (check-equal? (storage-attribute (view) 'strike at) 1 "struck through")
  (check-true (regexp-match? #rx"fee" (stored)))
  (check-equal? (selected) (cons (+ at 3) 0) "the caret goes past what was struck, as in Word")
  (check-equal? (length (projection-suggestions (send d get-projection))) 2)
  ;; deleting one's own insertion removes it outright
  (select! 26)
  (backspace!)
  (check-equal? (substring (doc-text) 22 26) "allt" "the space before the caret was the author's own: gone from the text")
  (check-true (consistent?))
  (check-true (same-as-full-fill?))
  (kill-buffer! b))

(test-case "(7) Undo is the model's: one step for a typed run, a deletion, a paste, Return"
  (define b (open-sample))
  (define d (doc))
  (define start (doc-text))
  (select! 4)
  (for ([c (in-string "word")]) (type! (string c)))
  (backspace!)
  (type! "pasted words ")
  (define before-return (doc-text))
  (type! "\n")
  (pump 3)                                 ; the view's callbacks have run before the model is asked to undo
  (check-true (consistent?))
  (check-false (equal? (doc-text) before-return) "Return made a paragraph")
  (send d undo) (pump 3)
  (check-equal? (doc-text) before-return "Return undone alone: one Undo gives back the text from before it")
  (check-true (consistent?))
  (send d undo)
  (check-false (string-contains? (doc-text) "pasted words") "then the paste")
  (check-true (consistent?))
  (send d undo)
  (check-true (string-contains? (doc-text) "word") "then the backspace")
  (send d undo)
  (check-equal? (doc-text) start "then the whole typed word: one step")
  (check-true (consistent?))
  (check-false (send d can-undo?))
  (send d redo)
  (check-true (string-contains? (doc-text) "word"))
  (check-true (consistent?))
  (check-true (same-as-full-fill?))
  (kill-buffer! b))

(test-case "(8) marked text lives in the storage alone; the commit is one insertion in the model"
  (define b (open-sample))
  (define d (doc))
  (define before-text (doc-text))
  (define before-state (send d get-edit-state))
  (select! 4)
  (marked! "k")
  (check-true (marking?))
  (check-true (string-contains? (stored) "The kCompany") "composing is shown")
  (marked! "か")                                      ; ka
  (check-true (string-contains? (stored) "The かCompany"))
  (pump 3)
  (check-equal? (doc-text) before-text "the document's text is untouched while composing")
  (check-eq? (send d get-edit-state) before-state "nothing is modelled before the commit")
  (check-false (send d is-modified?))
  (type! "漢")                                        ; kan: the commit
  (pump 5)
  (check-false (marking?))
  (check-equal? (substring (doc-text) 0 8) "The 漢Com" "one insertion")
  (check-true (consistent?) "the storage is the document's again")
  (check-true (same-as-full-fill?))
  (send d undo)
  (check-equal? (doc-text) before-text "one step undoes it")
  (check-true (consistent?))
  ;; unmarkText commits too
  (select! 4)
  (marked! "ab")
  (tellv (tv) unmarkText)
  (pump 5)
  (check-equal? (substring (doc-text) 0 10) "The abComp" "unmarkText is one insertion as well")
  (check-true (consistent?))
  (kill-buffer! b))

(test-case "typing reaches the document only where it is a place of text, and a refusal is said"
  (define b (open-sample))
  (define d (doc))
  (send d set-typing-refusal! "Typing is off.")
  (send (view) refresh-editable!)
  (select! 3)
  (type! "x")
  (pump 3)
  (check-false (string-contains? (doc-text) "xThe") "refused")
  (check-true (consistent?))
  (kill-buffer! b))
