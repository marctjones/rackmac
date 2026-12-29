#lang racket/base
;; What a program calls itself at the connection (claude-code.rkt), with the key of this start: a client needs one, which mcp.rkt makes anew each time it is started.
;; The key is not shown.
(require racket/contract/base racket/random racket/string file/sha1)
(provide
 (contract-out
  [fresh-key (-> string?)]
  [keyed-name (-> string? string? string?)]      ; from what the program is called and its key
  [keyed-name? (-> string? boolean?)]
  [name-shown (-> string? string?)]))             ; without the key, for the person

(define (fresh-key) (bytes->hex-string (crypto-random-bytes 12)))
;; Rally cuts a name after 60 letters and takes out what cannot be seen, so this does it first, or the key would be lost.
(define (keyed-name name key)
  (define clean (string-normalize-spaces (regexp-replace* #px"\\p{C}" name " ")))
  (define short (string-trim (substring clean 0 (min 30 (string-length clean)))))
  (string-append (if (string=? short "") "a program that gives no name" short) " #" key))
(define pattern #px"^(.+) #[0-9a-f]{24}$")
(define (keyed-name? s) (regexp-match? pattern s))
(define (name-shown s) (cond [(regexp-match pattern s) => cadr] [else s]))
