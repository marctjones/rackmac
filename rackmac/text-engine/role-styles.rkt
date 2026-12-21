#lang racket/base
;; The style words (STYLE-WORDS, the old STYLE-WORDS work order): what a stack of Markdown roles does to the text,
;; folded without racket/gui. Moved out of md-engine-styles.rkt, unchanged, so Docling (docling-page.rkt) and the
;; Markdown extension (MD-3b) both take them from a core module; rackmac/ext/markdown/api.rkt is their public door.
;; md-style.rkt's apply-role and stack->fx, as the engine's view uses them. GUI-free.
(require "view-kinds.rkt" "mark-style.rkt"
         (only-in "../doc-style.rkt" heading-size document-style-size))
(provide (struct-out fx) plain-fx apply-role stack->fx fx->text-style fx->mark-style heading-text-style)

;; ---- the fold: md-style.rkt's apply-role and stack->fx, without racket/gui ------------------------

;; What a role does to the text (docs/PRODUCT.md, "Two views of a Markdown document"). size multiplies the size so far; face 'mono or #f;
;; fg and bg ui/tokens.rkt roles or #f; underline 'on (a link's), 'strike (~~), 'off or #f.
(struct fx (size bold? italic? face fg bg underline) #:transparent)
(define plain-fx (fx 1.0 #f #f #f #f #f #f))

(define (apply-role f role)
  (define (with #:size [size 1.0] #:bold [bold #f] #:italic [italic #f] #:face [face #f]
                #:fg [fg #f] #:bg [bg #f] #:underline [underline #f])
    (fx (* (fx-size f) size) (or bold (fx-bold? f)) (or italic (fx-italic? f))
        (or face (fx-face f)) (or fg (fx-fg f)) (or bg (fx-bg f))
        (or underline (fx-underline f))))
  (case role
    [(heading-1 heading-2 heading-3 heading-4 heading-5 heading-6)
     (define n (- (char->integer (string-ref (symbol->string role) 8)) 48))
     (with #:size (heading-size n) #:bold #t #:fg 'heading)]
    ;; markup is de-emphasized, never hidden; never underlined, even inside a link
    [(markup) (struct-copy fx (with #:size 0.8 #:fg 'text-2) [underline 'off])]
    [(strong) (with #:bold #t)]
    [(keyword-open) (with #:bold #t #:fg 'error)]
    [(keyword-waiting) (with #:bold #t #:fg 'warning)]
    [(keyword-done) (with #:bold #t #:fg 'success)]
    [(keyword) (with #:bold #t)]
    [(emph) (with #:italic #t)]
    [(code code-block) (with #:size (document-style-size 'code) #:face 'mono #:bg 'line-highlight)]
    [(front-matter) (with #:size (document-style-size 'code) #:face 'mono #:fg 'text-2)]
    ;; a pipe table: the mono face at the code size, every character in it (stack->fx)
    [(table) (with #:size (document-style-size 'code) #:face 'mono)]
    ;; one line per mark-style: inside ~~ a link keeps the strike (its accent ink still says link)
    [(link wiki-link image)
     (with #:fg 'accent #:underline (if (eq? (fx-underline f) 'strike) 'strike 'on))]
    ;; a line through the text (F0b's 'strike), not through its ~~ (markup sets 'off)
    [(strike) (if (eq? (fx-underline f) 'off) f (with #:underline 'strike))]
    [(tag) (with #:fg 'accent)]
    [(quote html task-done) (with #:fg 'text-2)]
    [(task-cancelled) (with #:fg 'text-disabled)]
    [else f]))                ; link-dest, date: markup only

;; In a table every character keeps the table's size (markup and code spans would narrow a column).
(define (stack->fx roles)
  (define f (for/fold ([f plain-fx]) ([r (in-list roles)]) (apply-role f r)))
  (if (memq 'table roles)
      (struct-copy fx f [size (fx-size (apply-role plain-fx 'table))])
      f))

;; The text-style an fx draws with, or #f when it changes nothing of the font or the ink.
(define (fx->text-style f)
  (and (or (not (= (fx-size f) 1.0)) (fx-bold? f) (fx-italic? f) (fx-face f) (fx-fg f))
       (text-style (fx-size f) (fx-bold? f) (fx-italic? f) (fx-face f) (fx-fg f))))
;; The mark-style: the background, and a link's underline or a strike (in the text's ink), or #f.
(define (fx->mark-style f)
  (define line (case (fx-underline f) [(on) 'straight] [(strike) 'strike] [else #f]))
  (define u? (and line #t))
  (and (or (fx-bg f) u?)
       ;; the underline's color only when there is one, so code and its backticks are one mark
       (make-mark-style #:background (fx-bg f) #:underline line
                        #:underline-color (if u? (or (fx-fg f) 'text) 'text))))


;; Level n's heading style (the f0 view test's oracle for the sizes).
(define (heading-text-style n) (fx->text-style (stack->fx (list (string->symbol (format "heading-~a" n))))))
