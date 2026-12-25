#lang racket/base
;; The colors that a question offers by name, for a command's argument: for words, and for a shape or its line, which can also have none.
(require racket/contract/base "../rackmac-kernel/presentation.rkt" (only-in "../rackmac-kernel/presentation-type.rkt" define-presentation-type))
(provide
 (contract-out
  [slide-color-type any/c]
  [slide-color-code (-> any/c string?)]                       ; as "#rrggbb"
  [slide-paint-type any/c]
  [slide-paint-code (-> any/c (or/c 'none string?))]))

(struct slide-color (name code) #:transparent
  #:methods gen:presentable
  [(define (present-title c) (slide-color-name c))
   (define (present-text c) (slide-color-name c))])
(define colors
  (for/list ([c (in-list '(("Black" "#000000") ("White" "#ffffff") ("Gray" "#7f7f7f") ("Dark Red" "#c00000") ("Red" "#ff0000") ("Orange" "#ffc000") ("Yellow" "#ffff00") ("Light Green" "#92d050")
                           ("Green" "#00b050") ("Light Blue" "#00b0f0") ("Blue" "#0070c0") ("Dark Blue" "#002060") ("Purple" "#7030a0")))])
    (slide-color (car c) (cadr c))))
(define-presentation-type slide-color
  #:contract slide-color? #:noun "color" #:examples (list (car colors)) #:candidates (lambda (_ctx) colors)
  #:doc "A color for words.")

(struct slide-paint (name code) #:transparent
  #:methods gen:presentable
  [(define (present-title c) (slide-paint-name c))
   (define (present-text c) (slide-paint-name c))])
(define paints (cons (slide-paint "None" 'none) (for/list ([c (in-list colors)]) (slide-paint (slide-color-name c) (slide-color-code c)))))
(define-presentation-type slide-paint
  #:contract slide-paint? #:noun "color" #:examples (list (cadr paints)) #:candidates (lambda (_ctx) paints)
  #:doc "A color for a shape or its line, or none.")
