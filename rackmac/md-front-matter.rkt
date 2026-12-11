#lang racket/base
;; YAML front matter in the Formatted view (#408 md-front-matter-fold, docs/UI-DESIGN.md §2.2
;; rendering table): the block at the top of a note ("---" … "---") is one fold snip (md-fold.rkt)
;; drawn as a single dim line, "▸ title · tags", and a click on it opens the block. Open, the
;; block is ordinary text in the front-matter style (mono) and only its first line, "---", is a
;; snip: "▾ ---", whose click closes the block again and re-summarizes it from the edited text.
;; In both states the snips' `get-text` is the source they stand for, so positions, save, copy,
;; search and export see the whole block (doc-text.rkt), and nothing enters undo.
;;
;;  * A note opens with the block closed. The block closes by itself only while the caret is not
;;    in it (a block being typed stays open under the caret) and the Source view, and any other
;;    Language, always show the characters.
;;  * Find reveals a closed block a match is in by opening it (md-fold.rkt's 'reveal-range hook).
;;  * An open block whose fences are edited away is plain text again; so is a snip with no block.
(require racket/class racket/gui/base racket/list racket/string
         "hook.rkt" "md-fold.rkt" "md-style.rkt" "md-view.rkt"
         "../rackmac-markdown/main.rkt")
(provide front-matter-snip% front-matter-snip? front-matter-summary front-matter-snip-at
         close-front-matter! open-front-matter!)

;; ---- the summary: "title · tags" ----------------------------------------------------------

;; `fields` is the parser's alist, e.g. (("title" . "My Note") ("tags" "a" "b")).
(define (front-matter-summary fields)
  (define (field k) (let ([p (assoc k fields)]) (and p (cdr p))))
  (define (show v) (cond [(list? v) (string-join (map show v) ", ")] [else (format "~a" v)]))
  (define parts
    (for/list ([k (in-list '("title" "tags"))]
               #:when (let ([v (field k)]) (and v (not (equal? v '())) (not (equal? (show v) "")))))
      (show (field k))))
  (if (null? parts) "Front matter" (string-join parts " · ")))

;; ---- the snip ---------------------------------------------------------------------------------

(define front-matter-snip%
  (class fold-snip%
    (init-field [state 'closed])                 ; 'closed: the whole block; 'open: its first "---"
    (inherit get-source)
    (super-new [pill? #f])
    (define/public (get-state) state)
    (define/override (kind) 'front-matter)
    (define/override (copy)
      (define c (new front-matter-snip% [source (get-source)] [label (send this get-label)] [state state]))
      (send c set-style (send this get-style))
      c)
    (define/override (click editor)
      (if (eq? state 'closed) (open-front-matter! editor) (close-front-matter! editor)))
    (define/override (reveal! b pos) (when (eq? state 'closed) (open-front-matter! b)))))

(define (front-matter-snip? s) (is-a? s front-matter-snip%))

;; The block's snip, which sits at position 0, or #f.
(define (front-matter-snip-at b)
  (and (> (send b last-position) 0)
       (let ([s (send b find-snip 0 'after-or-none)])
         (and s (front-matter-snip? s) s))))

;; The note's front-matter block, as (values end fields), or #f: the first block when it is one.
(define (block-of b)
  (define doc (markdown-parser-document b))
  (define blocks (if doc (document-blocks doc) '()))
  (define fm (and (pair? blocks) (front-matter? (car blocks)) (car blocks)))
  (if (and fm (= (block-start fm) 0) (<= (block-end fm) (send b last-position)))
      (values (block-end fm) (front-matter-fields fm))
      (values #f #f)))

(define (formatted? b)
  (and (eq? (send b get-mode) 'markdown-mode) (not (eq? (markdown-view b) 'source))))

;; ---- opening and closing ----------------------------------------------------------------------

(define (open-front-matter! b)
  (define snip (front-matter-snip-at b))
  (when (and snip (eq? (send snip get-state) 'closed))
    (define style (send snip get-style))
    (define src (send snip get-source))
    (send b call-as-decoration
          (lambda ()
            (send b insert src 0 (string-length src) #f)
            (define head (new front-matter-snip% [source "---"] [label "▾ ---"] [state 'open]))
            (send head set-style style)
            (send b insert head 0 3 #f)))
    (render-markdown! b)               ; the characters come back in one style; the parser styles them
    (send b set-position (string-length src))))

;; Close the open block: its summary is made from the text as it is now.
(define (close-front-matter! b)
  (define snip (front-matter-snip-at b))
  (when (and snip (eq? (send snip get-state) 'open))
    (markdown-flush! b)                ; the parser has seen every edit
    (define-values (end fields) (block-of b))
    (cond
      [end
       (define style (send snip get-style))
       (define src (send b document-text 0 end))
       (send b call-as-decoration
             (lambda ()
               (define closed (new front-matter-snip% [source src]
                                   [label (string-append "▸ " (front-matter-summary fields))]
                                   [state 'closed]))
               (send closed set-style style)
               (send b insert closed 0 end #f)))
       (send b set-position end)]
      [else (restore-text! b)])))

;; Whatever snip holds the block's place goes back to its characters.
(define (restore-text! b)
  (define snip (front-matter-snip-at b))
  (when snip
    (send b call-as-decoration
          (lambda ()
            (send b insert (send snip get-source) 0 (send snip get-count) #f)))
    (render-markdown! b)))

;; ---- keeping the snip in step with the text -----------------------------------------------------

(define (sync-front-matter! b . _)
  (define snip (front-matter-snip-at b))
  (cond
    [(or (not (formatted? b)) (send b is-locked?)) (when snip (restore-text! b))]
    [else
     (define-values (end fields) (block-of b))
     (cond
       [(and snip (not end)) (restore-text! b)]                       ; the fences are gone
       [(and snip (eq? (send snip get-state) 'closed) (not (= (send snip get-count) end)))
        (restore-text! b)]
       [(and end (not snip))
        (define s (send b get-start-position))
        (define e (send b get-end-position))
        (unless (or (< 0 s (add1 end)) (< 0 e (add1 end)))            ; not while the block is being typed
          (define style (send b get-style-list))
          (define here (send b find-snip 0 'after-or-none))
          (define closed (new front-matter-snip% [source (send b document-text 0 end)]
                              [label (string-append "▸ " (front-matter-summary fields))]
                              [state 'closed]))
          (send closed set-style (send here get-style))
          (send b call-as-decoration (lambda () (send b insert closed 0 end #f))))]
       [else (void)])]))

(add-hook! 'document-restyled sync-front-matter!)
(add-hook! 'markdown-view-changed (lambda (b) (unless (formatted? b) (when (front-matter-snip-at b) (restore-text! b)))))
(add-hook! 'mode-changed (lambda (b) (unless (formatted? b) (when (front-matter-snip-at b) (restore-text! b)))))
