#lang racket/base
;; Tells parts of each text that is copied in Rackmac (rackmac #901):
;;
;;   (register! 'copy-listener 'clipboard-history (lambda (text) ...))
;;
;; Every Copy and Cut writes to Rally's clipboard, whatever it is in, so it is heard there. What other programs copy is not looked at, and
;; so a password that a password manager copies is never told.
(require racket/contract/base (only-in "../rally/rally/main.rkt" call-soon)
                              (only-in "../rally/rally/transfer.rkt" clip-forms clip-ref current-clipboard)
         (only-in "../rally/rally/private/tree/clipboard.rkt" clipboard clipboard-forms clipboard-read clipboard-write)     ; rally #517
         "../rackmac-kernel/main.rkt")

(define-registry-kind copy-listener
  #:key symbol? #:value (-> string? any) #:combine 'all #:access '(clipboard-read)
  #:doc "Told of each text that is copied or cut in Rackmac, after it.")

(define longest 1000000)     ; characters: more than that is not told

(define usual (current-clipboard))
(define (write! c)
  ((clipboard-write usual) c)
  (define listeners (registry-entries 'copy-listener))
  (when (and (pair? listeners) (memq 'text (clip-forms c)))
    ;; after what copies, which may be in the middle of a change
    (call-soon (lambda ()
                 (define words (clip-ref c 'text))
                 (when (<= 1 (string-length words) longest)
                   (for ([e (in-list listeners)])
                     (with-handlers ([exn:fail? void])      ; the kernel has reported it
                       ((entry-value e) (string->immutable-string words)))))))))
(void (current-clipboard (clipboard (clipboard-read usual) write! (clipboard-forms usual))))
