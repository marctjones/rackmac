#lang racket/base
;; The words alone of a web page that is past the limits of Rally's reader (rally/rally-text/html.rkt): for a saved message and for a file.
(require racket/contract/base racket/string)
(provide (contract-out [words-of-page (-> string? string?)]))

;; The page is gone through once, tag by tag.
(define (words-of-page page)
  (define out (open-output-string))
  (define pieces (regexp-split #rx"<" page))
  (write-string (car pieces) out)
  (for/fold ([inside #f]) ([piece (in-list (cdr pieces))])      ; inside: the name of what is left out until it ends
    (define tag (string-downcase (cadr (regexp-match #px"^(/?[a-zA-Z0-9]{0,20})" piece))))
    (define now (cond [inside (and (not (string=? tag (string-append "/" inside))) inside)] [(member tag '("script" "style" "head" "title" "iframe")) tag] [else #f]))
    (unless (or now inside)
      (when (member tag '("br" "/p" "/div" "/tr" "/li" "/h1" "/h2" "/h3" "/table")) (newline out))
      (when (member tag '("/td" "/th")) (write-string "\t" out)))
    (unless now (write-string (cond [(regexp-match #rx"^[^>]*>(.*)$" piece) => cadr] [else ""]) out))
    now)
  (for/fold ([s (get-output-string out)]) ([e (in-list '(("&nbsp;" . " ") ("&lt;" . "<") ("&gt;" . ">") ("&quot;" . "\"") ("&#39;" . "'") ("&amp;" . "&")))])
    (string-replace s (car e) (cdr e))))
