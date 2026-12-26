#lang rackmac/part
;; What was copied in Rackmac before, to paste again. It is kept while Rackmac runs, and nowhere on the disk.
(require rackmac/shell racket/list)
(provide start)

(define most 30)
(define copied (box '()))     ; texts, the newest first, each once

(define (start _grants)
  (register! 'copy-listener 'clipboard-history (lambda (text) (keep! (cons text (remove text (unbox copied))))))
  (register! 'command 'paste-earlier
             (make-command 'paste-earlier (lambda (ctx text) (run-named-command 'paste-words ctx text))
                           #:title "Paste from Earlier\u2026" #:help "Lists what you copied in Rackmac since it started, and pastes what you choose."
                           #:applies (lambda (ctx) (and (context-view ctx) (pair? (unbox copied))))
                           #:arguments (list (make-argument 'text (one-of-type "text that was copied" (lambda (_ctx) (unbox copied))) #:prompt "What to paste"))))
  (register! 'command 'forget-copied
             (make-command 'forget-copied (lambda (_ctx) (keep! '()))
                           #:title "Forget What Was Copied" #:help "Empties the list of Paste from Earlier."
                           #:applies (lambda (_ctx) (pair? (unbox copied)))))
  (register! 'key-binding (key-chord "Mod+Shift+V") (invocation-template 'paste-earlier '()))
  (register! 'menu-item 'paste-earlier (menu-item 'paste-earlier 'edit 20 20)))

(define (keep! texts) (set-box! copied (take texts (min most (length texts)))))
