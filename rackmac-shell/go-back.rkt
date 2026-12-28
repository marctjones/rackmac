#lang racket/base
;; Go Back and Go Forward (rackmac #1019): to where the person was before a link, a heading of the outline, a result of a search or another jump
;; (jumps.rkt), as in a browser, also into a file whose tab was closed since.
(require racket/contract/base racket/list racket/match
         (only-in "../rally/rally/main.rkt" call-soon)
         (only-in "../rally/rally/editor.rkt" sel-range-anchor sel-range-head selection-main selection-single selection?)
         (only-in "../rackmac-kernel/part/text.rkt" document-text rope->string [document? text?])
         "../rackmac-kernel/main.rkt" "document-pane.rkt" "files.rkt" "jumps.rkt" "menus.rkt" "workspace.rkt")
(provide go-back go-forward
         (contract-out [place-after (-> string? string? exact-nonnegative-integer? exact-nonnegative-integer?)]))

;; Where a place of a text is in what became of it: it moves with what is the same at the end of both, and stays with what is the same at the start. In
;; between it is as far in as there is room.
(define (place-after old new place)
  (define-values (n m) (values (string-length old) (string-length new)))
  (define shorter (min n m))
  (define same-start (let loop ([i 0]) (if (and (< i shorter) (char=? (string-ref old i) (string-ref new i))) (loop (add1 i)) i)))
  (define same-end (let loop ([i 0]) (if (and (< i (- shorter same-start)) (char=? (string-ref old (- n i 1)) (string-ref new (- m i 1)))) (loop (add1 i)) i)))
  (cond [(<= place same-start) place]
        [(>= place (- n same-end)) (+ place (- m n))]
        [else (min place (- m same-end))]))

(define (text-of view)
  (define value (document-record-value (view-record (current-workspace) view)))
  (and (text? value) (document-text value)))
;; What is selected in the text as it is now, as from and to.
(define (selected-now s text)
  (define r (selection-main (spot-selection s)))
  (define moved
    (if (eq? text (spot-text s))
        values
        (let ([old (rope->string (spot-text s))] [new (rope->string text)]) (lambda (place) (place-after old new place)))))
  (list (moved (sel-range-anchor r)) (moved (sel-range-head r))))

;; The view that shows the document of a spot, if there is one: a file may have been opened again since.
(define (view-with s)
  (define w (current-workspace))
  (define r (view-record w (spot-view s)))
  (cond [(and r (or (not (spot-path s)) (equal? (document-record-source r) (spot-path s)))) (spot-view s)]
        [(and (spot-path s) (file-exists? (spot-path s))) (view-of-file (spot-path s))]
        [else #f]))
(define (in-text? s text) (and text (spot-text s) (selection? (spot-selection s)) #t))
;; Whether going there would change nothing.
(define (same-place? s here)
  (define view (view-with s))
  (and here view (eqv? view (spot-view here))
       (if (in-text? s (spot-text here))
           (equal? (selected-now s (spot-text here)) (selected-now here (spot-text here)))
           (equal? (spot-scroll s) (spot-scroll here)))))

(define (go! way)
  (define here (spot-now))
  (define-values (past found)
    (let loop ([past 0] [left (spots way)])
      (cond [(null? left) (values past #f)]
            [(same-place? (first left) here) (loop (add1 past) (rest left))]
            [(or (view-with (first left)) (let ([path (spot-path (first left))]) (and path (file-exists? path) (open-file! path)))) => (lambda (view) (values (add1 past) (cons view (first left))))]
            [else (loop (add1 past) (rest left))])))
  (gone! way past (and found here))
  (cond
    [found
     (match-define (cons view s) found)
     (show-view! view)
     (define text (text-of view))
     (cond [(in-text? s text) (update-view! view #:selection (apply selection-single (selected-now s text)))]
           [else (match (spot-scroll s)
                   [(list 'place its) (show-place! view its)]
                   [(? pair? its) (show-place! view its)]
                   [_ (void)])])]
    [else (change-workspace! (message-change (make-message (if (eq? way 'back) "There is no place to go back to." "There is no place to go forward to."))))]))

(define-command (go-back)
  #:title "Go &Back" #:help "Goes to where you were before a link, a heading, a search result or another jump." #:repeatable? #f
  #:applies (lambda (_ctx) (pair? (spots 'back)))
  (call-soon (lambda () (go! 'back))))
(define-command (go-forward)
  #:title "Go For&ward" #:help "Goes on to where you were before Go Back." #:repeatable? #f
  #:applies (lambda (_ctx) (pair? (spots 'forward)))
  (call-soon (lambda () (go! 'forward))))
(void (register! 'menu-item 'go-back (menu-item 'go-back 'view 2 10))
      (register! 'menu-item 'go-forward (menu-item 'go-forward 'view 2 20))
      (register! 'key-binding (key-chord "Mod+Alt+Left") (invocation-template 'go-back '()))
      (register! 'key-binding (key-chord "Mod+Alt+Right") (invocation-template 'go-forward '())))
