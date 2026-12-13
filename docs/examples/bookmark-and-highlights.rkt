#lang racket/base
;; An example extension (docs/TEXT-ENGINE-DESIGN.md §8 Phase 3, plan item 6; #544): a bookmark kept by
;; a marker, and a set of highlights kept as a decoration set. It uses only rackmac/api, and the same
;; calls work whether a tab's text is in Racket's text% or in Rackmac's own text engine (Settings >
;; Experimental), so it never asks which.
;;
;; To try it, copy it into the folder Rackmac loads extensions from (or `require` it from init.rkt).
;;
;; - Set Bookmark: remembers where the caret is in this document. The place is a marker, so it moves
;;   with the text: typing before it pushes it on, deleting around it pulls it back. The bookmarked
;;   line gets a quiet wash.
;; - Go to Bookmark: puts the caret back there.
;; - Highlight Selection Everywhere: washes every place the selected words appear.
;; - Clear Highlights: takes the highlights away. They follow edits too, and are never saved.
(require rackmac/api)

(declare-extension! #:name "Bookmark and Highlights" #:version "0.1"
                    #:doc "A bookmark that follows your edits, and highlights of every place a phrase appears.")

;; Two decoration sets, named so they never clash with another extension's. Registering them means
;; they are cleared from every tab when this extension is unloaded.
(register-decoration-set! 'example-bookmark-line #:style (decoration-style #:background 'line-highlight))
(register-decoration-set! 'example-highlights #:style (decoration-style #:background 'match #:underline 'line #:color 'accent))

;; One bookmark per document: the tab -> its marker. Weak, so a closed tab takes its bookmark with it.
(define bookmarks (make-weak-hasheq))
(define (bookmark [b (current-buffer)]) (hash-ref bookmarks b #f))

;; Washes the line the bookmark is on now.
(define (show-bookmark-line! b)
  (define m (bookmark b))
  (define pos (and m (marker-position m)))
  (cond
    [pos
     (define line (buffer-position->line pos b))
     (define s (buffer-line-start line b))
     (define e (buffer-line-end line b))
     ;; an empty line has nothing to wash; the bookmark is still there
     (set-buffer-decorations! 'example-bookmark-line (if (< s e) (list (cons s e)) '()) b)]
    [else (clear-buffer-decorations! 'example-bookmark-line b)]))

(define-command (example-set-bookmark)
  #:title "Set Bookmark"
  #:doc "Remembers the caret's place in this document; Go to Bookmark comes back to it, wherever the text has moved it."
  #:when (lambda () (text-buffer? (current-buffer)))
  (define b (current-buffer))
  (define old (bookmark b))
  (when old (delete-marker! old))
  ;; 'before: text typed exactly at the bookmark goes after it, so the bookmark stays where it was put
  (hash-set! bookmarks b (make-marker (buffer-selection-start b) b #:side 'before))
  (show-bookmark-line! b)
  (message "Bookmark set."))

(define-command (example-go-to-bookmark)
  #:title "Go to Bookmark"
  #:doc "Moves the caret to this document's bookmark."
  #:when (lambda () (and (text-buffer? (current-buffer)) (bookmark) #t))
  (define b (current-buffer))
  (define pos (marker-position (bookmark b)))
  (set-buffer-selection! pos pos b)
  (show-bookmark-line! b))

;; Every place `needle` appears in b's text, as (cons start end).
(define (occurrences b needle)
  (define text (buffer-substring 0 (buffer-length b) b))
  (define n (string-length needle))
  (let loop ([i 0] [acc '()])
    (define hit (and (> n 0) (find-from text needle i)))
    (if hit (loop (+ hit n) (cons (cons hit (+ hit n)) acc)) (reverse acc))))
(define (find-from text needle i)
  (define n (string-length needle))
  (for/first ([j (in-range i (add1 (- (string-length text) n)))]
              #:when (string=? (substring text j (+ j n)) needle))
    j))

(define-command (example-highlight-selection)
  #:title "Highlight Selection Everywhere"
  #:doc "Highlights every place the selected text appears in this document."
  #:when (lambda () (let ([sel (buffer-selection-or-false (current-buffer))]) (and sel (< (car sel) (cdr sel)))))
  (define b (current-buffer))
  (define-values (s e) (buffer-selection b))
  (define found (occurrences b (buffer-substring s e b)))
  (set-buffer-decorations! 'example-highlights found b)
  (message "~a highlighted." (length found)))

(define-command (example-clear-highlights)
  #:title "Clear Highlights"
  #:doc "Takes away the highlights Highlight Selection Everywhere made."
  #:when (lambda () (and (text-buffer? (current-buffer)) (pair? (buffer-decorations 'example-highlights)) #t))
  (clear-buffer-decorations! 'example-highlights))
