#lang racket/base
;; One key with its modifiers, spelled "Mod+Shift+S" (docs/KERNEL.md §8.5). Mod is ⌘ on a Mac and Ctrl elsewhere.
(require racket/list racket/string)
(provide key-chord? string->key-chord key-chord->string key-chord-modifiers key-chord-key)

(struct key-chord (modifiers key)
  #:transparent
  #:property prop:custom-write (lambda (c port mode) (fprintf port "#<key-chord:~a>" (key-chord->string c))))

(define modifier-names '("Mod" "Ctrl" "Alt" "Shift"))   ; the order they are written in
(define key-names
  (append '("Enter" "Tab" "Escape" "Space" "Backspace" "Delete" "Insert" "Left" "Right" "Up" "Down" "Home" "End" "PageUp" "PageDown" "Plus")
          (for/list ([n (in-range 1 25)]) (format "F~a" n))))

(define (string->key-chord s)
  (define (bad why) (raise-arguments-error 'key-chord why "chord" s))
  (define parts (string-split s "+" #:trim? #f))
  (when (null? parts) (bad "a chord needs a key"))
  (define-values (modifiers key) (split-at-right parts 1))
  (define named
    (for/list ([m (in-list modifiers)])
      (or (findf (lambda (n) (string-ci=? n m)) modifier-names) (bad (format "~s is not a modifier (Mod, Ctrl, Alt or Shift)" m)))))
  (when (check-duplicates named) (bad "a modifier is given twice"))
  (key-chord (filter (lambda (m) (member m named)) modifier-names) (or (read-key (car key)) (bad "the key is not one Rackmac knows"))))

;; A letter is written as its capital: Shift is a modifier, not another letter.
(define (read-key s)
  (or (findf (lambda (n) (string-ci=? n s)) key-names)
      (and (= (string-length s) 1) (not (char-whitespace? (string-ref s 0))) (not (char-iso-control? (string-ref s 0))) (string-upcase s))))

(define (key-chord->string c) (string-join (append (key-chord-modifiers c) (list (key-chord-key c))) "+"))
