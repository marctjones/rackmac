#lang racket/base
;; For a window that asks whether something may be done. The button that refuses has the keyboard as soon as the question is there, and again for each
;; question that takes its place, so that what somebody is typing at that moment allows nothing; Escape refuses too. A screen reader says the button's
;; name and then the question's words, which it would otherwise pass over.
(require racket/contract/base
         (only-in "../rally/rally/main.rkt" button-text call-soon element? text window-close! window-closed? window-to-front! window?)
         (only-in "../rally/rally/element.rkt" element-root-of root-add-key-hook! root-focus! root-remove-key-hook! set-property! while-attached!))
(provide
 (contract-out
  ;; page: what the window shows, with button, which refuses, in it. words: the elements that say what is asked, in the order to read them. Gives page.
  [refuses-first (-> element? element? (listof element?) (-> any) element?)]
  ;; Has a screen reader say words when it comes to button. hints-late?: whether it says what describes a button only after a pause, or never,
  ;; as VoiceOver does with a hint: the words are then part of the button's name.
  [says-with-button! (->* (element? (listof element?)) (#:hints-late? boolean?) void?)]
  ;; Closes such a window, and the one that it was asked over has the keyboard again. On macOS no window has it when Rally closes the one that had.
  [close-over! (-> window? (or/c #f window?) void?)]
  [keyboard-back! (-> (or/c #f window?) void?)]))      ; for #:on-close, which is called before the window is gone

(define (close-over! w below)
  (window-close! w)
  (to-front! below))
(define (keyboard-back! below) (call-soon (lambda () (to-front! below))))
(define (to-front! w) (when (and w (not (window-closed? w))) (window-to-front! w)))

(define (says-with-button! button words #:hints-late? [hints-late? (eq? (system-type) 'macosx)])
  (if hints-late?
      ;; what the button shows comes first, as voice control finds it by that
      (set-property! button 'labelled-by (cons (text (string-append (button-text button) ".")) words))
      (set-property! button 'described-by words)))

(define (refuses-first page button words refuse!)
  (says-with-button! button words)
  (while-attached! page
    (lambda ()
      (define root (element-root-of page))
      (define here? #t)
      (define (hear type key mods)
        (and (eq? type 'key-down) (eq? key 'escape) (null? mods)
             (begin (call-soon (lambda () (when here? (refuse!)))) #t)))
      (root-add-key-hook! root hear)
      (call-soon (lambda () (when here? (root-focus! root button))))
      (lambda ()
        (set! here? #f)
        (root-remove-key-hook! root hear)))))
