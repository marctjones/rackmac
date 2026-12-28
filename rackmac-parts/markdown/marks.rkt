#lang rackmac/part
;; What words need to stand in a link of Markdown.
(provide in-parentheses       ; an address as it stands in a link
         escaped              ; words that show for one, or for a picture
         nameable?)           ; whether [[ ]] can have this name in it

;; An address may have parentheses, which would end the link.
(define (in-parentheses address) (regexp-replace* #rx"[)]" (regexp-replace* #rx"[(]" address "%28") "%29"))
(define (escaped words) (regexp-replace* #px"[][\\\\`*_<]" words "\\\\&"))
(define (nameable? s) (not (regexp-match? #rx"[][|#\r\n]" s)))
