#lang racket/base
;; What a screen reader says of the place where the caret is, besides the text: that a line is a heading, its number, or a comment that starts there. A person who
;; sees the text has that from its look.
;;
;; A kind of document says it with an entry of the registry:
;;
;;   (register! 'heard-at-caret 'wordprocessor (lambda (record place before) "Heading 2") #:scope (in-kind 'docx))
;;
;; It is asked when the caret moves. before: where the caret was in the same text, or #f when the text has just been opened. "" says nothing, and #f that it is not
;; known yet, as when it is still computed in the background (derived.rkt): then it is asked again once that has changed.
(require racket/contract/base
         (only-in "../rally/rally/main.rkt" call-after element? signal signal-map signal-observe! signal-peek signal-set! text)
         (only-in "../rally/rally/editor.rkt" sel-range-head selection-main)
         "../rackmac-kernel/main.rkt" "workspace.rkt" (only-in "../rackmac-elements/owners.rkt" while-attached!))
(provide (contract-out [caret-heard (-> view-id? element?)]))       ; shows nothing, and says it

(define-registry-kind heard-at-caret
  #:key symbol? #:value (-> document-record? exact-nonnegative-integer? (or/c #f exact-nonnegative-integer?) (or/c #f string?)) #:access '(documents read)
  #:doc "What a screen reader says of the place where the caret is, besides the text.")

;; VoiceOver leaves out the line that the caret came to when anything else is said at the same moment, so there it is said after the line has begun.
(define voiceover-wait 600)     ; milliseconds, as long as Rally gives VoiceOver to come to a dialog

(define (caret-heard view)
  (define words (signal ""))
  (define value #f)       ; of the document, when it was asked last
  (define before #f)
  (define forget! void)   ; what waits to be said is no longer true once the caret has moved on
  (define (look! now)
    (forget!)
    (define-values (record place) (values (car now) (cdr now)))
    (when (and record place)
      (define its (document-record-value record))
      ;; what was typed moved the caret, and that is heard from the text
      (define typed? (and value before (not (eq? its value))))
      (define says (if typed? "" (asked view record place before)))
      (set! value its)
      (when says
        (set! before place)
        (unless (string=? says "")
          (if (eq? (system-type) 'macosx) (set! forget! (call-after voiceover-wait (lambda () (say! says)))) (say! says))))))
  ;; A change is what is said, so the same words again are others by a space at their end.
  (define (say! says) (signal-set! words (if (string=? says (signal-peek words)) (string-append says "\u00A0") says)))
  (define at
    (signal-map (lambda (w)
                  (define v (view-of w view))
                  (define selection (and v (view-state-selection v)))
                  (cons (view-record w view) (if selection (sel-range-head (selection-main selection)) 0)))
                shown-signal
                #:equal? (lambda (a b) (and (eq? (car a) (car b)) (eqv? (cdr a) (cdr b))))))
  (define its (text "" #:height 0 #:name words #:live 'polite))
  (while-attached! its (lambda ()
                         (look! (signal-peek at))
                         (define stop (signal-observe! at look!))
                         (lambda () (stop) (forget!))))
  its)

(define (asked view record place before)
  (define entries (resolve-every 'heard-at-caret (scope-chain (signal-peek workspace-signal) (current-registry) view)))
  (if (pair? entries)
      (with-handlers ([exn:fail? (lambda (_e) "")]) ((entry-value (car entries)) record place before))      ; the kernel has reported it
      ""))
