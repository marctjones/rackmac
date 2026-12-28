#lang rackmac/part
;; Things of a drawing as the pane and the commands hand them to each other (docs/SVG.md, "Changing one"): which are chosen, where a drag puts them, and what Copy takes. things: what
;; drawing-things of rackmac/pictures gives. A place is where a thing stands in the file, as numbers.
(require racket/match racket/string rackmac/pictures rackmac/shell)
(provide drawing-selection drawing-selection-places drawing-selection-places-in drawing-places-in-context places-title things-with-put things->clip clip->things)

;; ---- what is chosen ---------------------------------------------------------------------------------

(struct chosen-things (things places))
;; As a value that a command can be given, or #f for none.
(define (drawing-selection v places)
  (and (pair? places)
       (chosen-value (lambda () (places-title v places)) (lambda () (string-join (filter values (map (lambda (p) (thing-words v p)) places)) "\n")) (chosen-things v places))))
(define (drawing-selection-places c) (let ([its (chosen-value-data c chosen-things?)]) (if its (chosen-things-places its) '())))
;; The places, when what was chosen stands there still among these things; or #f, as after one before it was taken out.
(define (drawing-selection-places-in c v) (let ([its (chosen-value-data c chosen-things?)]) (and its (same-things? (chosen-things-things its) v) (chosen-things-places its))))
;; Those that a command's context is about.
(define (drawing-places-in-context ctx) (let ([its (chosen-value-in ctx chosen-things?)]) (if its (chosen-things-places its) '())))

;; What they are, for the person.
(define (places-title v places) (if (= (length places) 1) (thing-title v (car places)) (format "~a things" (length places))))
(define most-said 60)
(define (thing-title v place)
  (define kind (thing-kind v place))
  (cond [(thing-words v place) => (lambda (words) (string-append (if (member kind '("text" "switch" "foreignObject")) "Words" (kind-title kind)) ": " (if (> (string-length words) most-said) (string-append (substring words 0 most-said) "\u2026") words)))]
        [else (kind-title kind)]))
(define (kind-title kind)
  (case kind
    [("rect") "Rectangle"] [("circle") "Circle"] [("ellipse") "Oval"] [("line") "Line"] [("arrow") "Arrow"] [("image") "Picture"] [("g" "a") "Group"] [("text" "switch" "foreignObject") "Words"]
    [else "Shape"]))

;; ---- moved, and copied ------------------------------------------------------------------------------

;; Put elsewhere, each from its box to another, or from its ends to others, as a picture-view's #:on-put says: the file's new bytes, or why not.
(define (things-with-put v places froms tos)
  (define (numbers all) (if (pair? (car all)) (list (car (car all)) (cdr (car all)) (car (cadr all)) (cdr (cadr all))) all))
  (define (near? a b) (let ([size (apply max 1e-6 (map abs a))]) (andmap (lambda (x y) (< (abs (- x y)) (* 0.01 size))) a b)))
  (define (there? place from)
    (define now (if (pair? (car from)) (thing-ends v place) (thing-box v place)))
    (and now (near? (numbers now) (numbers from))))
  (if (andmap there? places froms) (things-with-moves v (map list places froms tos)) "The drawing has changed since. Try it again."))

;; What is copied, as bytes for the clipboard: a line with the places, and then all of the file, since what is copied may be drawn with other things in it.
(define (things->clip v places) (bytes-append (string->bytes/utf-8 (string-join (for/list ([p (in-list places)]) (string-join (map number->string p) ".")) " ")) #"\n" (things-bytes v)))
;; What those are, or those of a drawing's file: the things of the drawing it came from and the places, or #f.
(define (clip->things bs)
  (match (regexp-match #px#"^([0-9][0-9. ]*)\n(.*)$" bs)
    [(list _ places file)
     (define v (drawing-things (bytes->immutable-bytes file)))
     (and v (cons v (for/list ([p (in-list (string-split (bytes->string/utf-8 places)))]) (filter values (map string->number (string-split p "."))))))]
    ;; the text of a drawing, as another program or a page copies it: all that is in it
    [_ (let ([v (drawing-things (bytes->immutable-bytes bs))]) (and v (cons v (things-places v))))]))
