#lang racket/base
;; An example code Language (#584): `.ini` settings files, colored in Rackmac's text engine by a small
;; lexer. It uses only rackmac/api and Code languages' door, rackmac/ext/code-languages/api.
;;
;;     ; a comment                 comment
;;     [section]                   heading
;;     key = value                 keyword, then string
;;
;; The pieces: a Language that is a child of prog-mode (so Toggle Comment and the line commands apply,
;; with `;` as its comment), and a colorer registered for it with register-code-colorer!. The colorer
;; is lexer-colorer over the lexer below, which has racket-lexer's shape: given a port, it reads one
;; token and returns (values lexeme type paren start end), positions counted from 1 on the port, and an
;; eof lexeme at the end. Its types are the color keys' own names (and 'white-space, 'other), so
;; lexer-colorer's default classify (token-type-key) colors them with no classify of its own.
;;
;; The lexer carries no state from one line to the next: lexing from the start of any line gives the
;; same tokens as lexing from the top. That is what lets lexer-colorer color only the lines an edit
;; touched. A Language whose meaning does carry across lines would give whole-text-colorer a function
;; from the text to its spans instead.
;;
;; The colorer runs on a worker thread, over a snapshot of the text: it reads only the port it is given
;; and calls nothing of the app's. Everything registered here goes when the extension unloads.
(require rackmac/api rackmac/ext/code-languages/api)   ; the colorer protocol is Code languages' door

(declare-extension! #:name "INI Settings Files" #:version "0.1"
                    #:doc "Colors .ini settings files: sections, keys, values and comments.")

(define (newline? c) (char=? c #\newline))

;; One token from in. The column is the port's (lexer-colorer counts lines on it), so a token knows
;; whether it starts its line: comments, sections and keys do; anything else on a line is its value.
(define (ini-lexer in)
  (define-values (_line col pos) (port-next-location in))
  (define (read-while keep?)
    (let loop ([acc '()])
      (define c (peek-char in))
      (if (and (char? c) (keep? c))
          (begin (read-char in) (loop (cons c acc)))
          (list->string (reverse acc)))))
  (define (token lexeme type)
    (define-values (_l _c end) (port-next-location in))
    (values lexeme type #f pos end))
  (define c (peek-char in))
  (cond
    [(eof-object? c) (values c 'eof #f #f #f)]
    [(char-whitespace? c) (token (read-while char-whitespace?) 'white-space)]
    [(and (zero? col) (memv c '(#\; #\#))) (token (read-while (lambda (c) (not (newline? c)))) 'comment)]
    [(and (zero? col) (char=? c #\[)) (token (read-while (lambda (c) (not (newline? c)))) 'heading)]
    [(char=? c #\=) (read-char in) (token "=" 'other)]
    [(zero? col) (token (read-while (lambda (c) (not (or (newline? c) (char=? c #\=))))) 'keyword)]
    [else (token (read-while (lambda (c) (not (newline? c)))) 'string)]))

(define-mode ini-mode
  #:label "INI Settings"
  #:parent 'prog-mode
  #:files '("*.ini")
  #:locals '((comment-start . ";"))
  #:doc "Settings files of [sections] and key = value lines, colored, with ; comments.")

(define ini-colorer (lexer-colorer ini-lexer))
;; make: the file's path (or #f for a tab with none) -> the colorer; one colorer serves every .ini file
(register-code-colorer! 'ini-mode (lambda (path) ini-colorer))
