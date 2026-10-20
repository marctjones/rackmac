#lang racket/base
;; A Docling key-value region or form (docs/DOCLING-MODE-DESIGN.md §11.6, #516), drawn as a list:
;; each key in bold at the margin, the values its links reach after it, one per line, indented, and the
;; cells no link reaches under "Other cells". A region with more than `collapse-above` keys starts
;; collapsed to one line that says how many keys and values it holds; a click opens or closes it.
;; Read-only: §3 has no rule for editing a graph.
;;
;; The snip stands for its text whether open or closed (doc-text.rkt `source-snip<%>`, as the table
;; snip does): keys and values, a tab between a key and its values, a line per key, so Find, Copy and
;; Word Count see every one. Its grapheme count is 1, so the caret steps over it whole.
(require racket/class racket/gui/base racket/list racket/string
         "doc-text.rkt"
         (rename-in "ui/tokens.rkt" [token color-token]))
(provide kv-snip% kv-plain-text collapse-above)

(define collapse-above 20)

;; entries: (cons key values) ...; loose: texts no link reaches.
(define (kv-plain-text entries loose)
  (define s (string-join (append (for/list ([e (in-list entries)]) (string-join (cons (car e) (cdr e)) "\t"))
                                 (if (null? loose) '() (list (string-join loose "\t"))))
                         "\n"))
  (if (string=? s "") " " s))

(define kv-snip-class
  (let ([c (make-object snip-class%)])
    (send c set-classname "rackmac:docling-kv")
    (send c set-version 1)
    c))

(define indent 24)
(define pad 4)

(define kv-snip%
  (class* snip% (source-snip<%>)
    (init-field entries loose [title "Key-Value Region"])
    (define text (kv-plain-text entries loose))
    (define n (string-length text))
    (define open? (<= (length entries) collapse-above))
    (super-new)
    (send this set-snipclass kv-snip-class)
    (send this set-char-and-grapheme-count n 1)
    (send this set-flags (cons 'handles-events (send this get-flags)))

    (define/public (open?*) open?)
    (define/public (toggle!)
      (set! open? (not open?))
      (define admin (send this get-admin))
      (when admin (send admin resized this #t)))
    ;; The closed line: "Key-Value Region: 379 keys, 1,246 values — Show".
    (define/public (summary)
      (define nv (for/sum ([e (in-list entries)]) (length (cdr e))))
      (format "~a: ~a ~a, ~a ~a — ~a" title (group (length entries)) (if (= 1 (length entries)) "key" "keys")
              (group nv) (if (= 1 nv) "value" "values") (if open? "Hide" "Show")))

    ;; ---- text -----------------------------------------------------------------------------
    (define/override (get-text offset num [flattened? #f])
      (substring text (min n (max 0 offset)) (min n (max 0 (+ offset (max 0 num))))))
    (define/override (grapheme-position i [end? #f]) (if (<= i 0) 0 n))
    (define/override (position-grapheme i) (if (< i n) 0 1))
    (define/override (copy)
      (define c (new kv-snip% [entries entries] [loose loose] [title title]))
      (send c set-style (send this get-style))
      c)
    (define/override (split pos first second)
      (set-box! first (make-object string-snip% (substring text 0 pos)))
      (set-box! second (make-object string-snip% (substring text pos))))

    ;; ---- layout and drawing ------------------------------------------------------------------
    (define (fonts)
      (define f (send (send this get-style) get-font))
      (values f (make-font #:size (send f get-size) #:face (send f get-face) #:family (send f get-family)
                           #:weight 'bold #:size-in-pixels? (send f get-size-in-pixels))))
    ;; The lines drawn: (list text bold? x-offset color-role).
    (define/public (drawn-lines)
      (append
       (list (list (summary) #t 0 'text-2))
       (if open?
           (append
            (append* (for/list ([e (in-list entries)])
                       (cons (list (car e) #t 0 'text)
                             (for/list ([v (in-list (cdr e))]) (list v #f indent 'text)))))
            (if (null? loose) '()
                (cons (list "Other cells" #t 0 'text-2) (for/list ([v (in-list loose)]) (list v #f indent 'text)))))
           '())))
    (define/override (get-extent dc x y [w #f] [h #f] [descent #f] [space #f] [lspace #f] [rspace #f])
      (define-values (font bold) (fonts))
      (define-values (lw lh ld la) (send dc get-text-extent "Xg" font))
      (define lines (drawn-lines))
      (when w (set-box! w (+ (* 2 pad) (for/fold ([m 0]) ([l (in-list lines)])
                                         (define-values (tw th td ta) (send dc get-text-extent (car l) (if (cadr l) bold font)))
                                         (max m (+ (caddr l) tw))))))
      (when h (set-box! h (+ (* 2 pad) (* lh (length lines)))))
      (when descent (set-box! descent (+ pad ld)))
      (when space (set-box! space 0))
      (when lspace (set-box! lspace 0))
      (when rspace (set-box! rspace 0)))
    (define/override (draw dc x y left top right bottom dx dy draw-caret)
      (define-values (font bold) (fonts))
      (define-values (lw lh ld la) (send dc get-text-extent "Xg" font))
      (define old-font (send dc get-font))
      (define old-fg (send dc get-text-foreground))
      (for ([l (in-list (drawn-lines))] [k (in-naturals)])
        (send dc set-font (if (cadr l) bold font))
        (send dc set-text-foreground (if (eq? (cadddr l) 'text) (send (send this get-style) get-foreground) (color-token (cadddr l))))
        (send dc draw-text (car l) (+ x pad (caddr l)) (+ y pad (* k lh))))
      (send dc set-font old-font)
      (send dc set-text-foreground old-fg))
    (define/override (on-event dc x y editorx editory event)
      (when (send event button-down? 'left) (toggle!)))
    (define/override (adjust-cursor dc x y editorx editory event) (make-object cursor% 'hand))))

;; 1246 -> "1,246"
(define (group k)
  (define s (number->string k))
  (let loop ([s s] [acc '()])
    (if (<= (string-length s) 3)
        (string-join (cons s acc) ",")
        (loop (substring s 0 (- (string-length s) 3)) (cons (substring s (- (string-length s) 3)) acc)))))
