#lang racket/base
;; What one entry of a `#lang rackmac/keymap` file is (#916 (old text-first surfaces design §3.2),
;; `tfs-keymap-lang`): ("keys" command) for everywhere, or ("keys" command language) for one
;; Language, the keys written as bind-key! takes them ("Mod-Shift-i", "Ctrl-x Ctrl-s"). Shared by
;; the grammar (rackmac/settings/grammar.rkt, which reads both #langs) and the module language
;; (rackmac/keymap/language.rkt), so `raco make` and Rackmac agree. Nothing is evaluated.
;;
;; An entry's name is (cons keys language): the keys parsed (rackmac/keymap.rkt), so "Mod-b" and
;; "cmd-b" name the same shortcut on a Mac, and the Language, or #f. Its value is the command.
(require "../keymap.rkt")
(provide binding-shape keymap-lang-line keymap-entry-line)

(define keymap-lang-line "#lang rackmac/keymap")

;; (values name command), or (values #f message) for anything that is not a shortcut.
(define (binding-shape stx)
  (define d (syntax->datum stx))
  (define (bad msg) (values #f msg))
  (cond
    [(not (and (list? d) (<= 2 (length d) 3)))
     (bad "a shortcut is (\"keys\" command), or (\"keys\" command language), in parentheses")]
    [(not (string? (car d))) (bad "a shortcut's keys come first, in double quotes, such as \"Mod-Shift-i\"")]
    [(not (symbol? (cadr d))) (bad "a shortcut's command is a plain word, such as insert-date")]
    [(and (= (length d) 3) (not (symbol? (caddr d)))) (bad "a shortcut's Language is a plain word, such as markdown-mode")]
    [else
     (define keys (with-handlers ([exn:fail? (lambda (e) #f)])
                    (let ([ks (parse-key-sequence (car d))]) (and (pair? ks) ks))))
     (if keys
         (values (cons keys (and (= (length d) 3) (caddr d))) (cadr d))
         (bad (format "~s is not a key or keys Rackmac knows" (car d))))]))

;; How a new entry is written: keys as the person typed them, the command, the Language or #f.
(define (keymap-entry-line keys command language)
  (if language
      (format "(~s ~a ~a)" keys command language)
      (format "(~s ~a)" keys command)))
