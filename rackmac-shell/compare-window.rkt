#lang racket/base
;; Compare Two Documents (rackmac #904): the text in front beside that of a file, in a window of its own. Both sides have the same number of lines, with an empty
;; one where only the other has something, so they scroll together line by line; for that long lines are not wrapped. What is shown is what both had when they
;; were compared, and nothing can be changed here.
(require racket/contract/base racket/list racket/path racket/string
         (only-in "../rally/rally/main.rkt" button call-soon column computed open-window row signal signal-peek signal-ref signal-set! text window-close! window-closed? window?)
         (only-in "../rally/rally/editor.rkt" decoration-set gutter-mark line-decoration rope->string rope-line->offset rope-line-count rope-offset->line string->rope style-range
                  text-document text-style text-view text-view-scroll-to! text-view-select!)
         "../rackmac-kernel/main.rkt" (only-in "../rackmac-kernel/part/kernel.rkt" file-read) (only-in "../rackmac-kernel/part/text.rkt" document-text [document? text?])
         "compare-lines.rkt" (only-in "entries.rkt" menu-item) "files.rkt" (only-in "code-language.rkt" colours-in language-of) "look.rkt" (only-in "menus.rkt") "stop.rkt" "window.rkt" "workspace.rkt")
(provide compare-documents
         (contract-out
          [compare-window (-> (or/c #f window?))]
          [compare-texts! (->* (string? string? string? string?) (#:language (or/c #f symbol?)) void?)]))      ; the name and the text of each

(define-command (compare-documents [other file-to-read-type #:prompt "The document to compare with"])
  #:title "Compare Two &Documents\u2026" #:help "Shows this text and that of a file side by side, with what differs marked." #:repeatable? #f
  ;; a .docx document has a comparison of its own, as tracked changes
  #:applies (lambda (ctx) (and (context-view ctx) (memq (document-record-kind (context-record ctx)) '(text code markdown)) #t))
  (let* ([record (context-record ctx)]
         [path (string->path (cadr (grant-request other)))]
         [bytes (file-read other)]
         [theirs (with-handlers ([exn:fail? (lambda (_) #f)]) (content-from-bytes record bytes))])      ; #f: it cannot be read as this document's kind
    (unless (text? theirs) (raise-user-error (format "\u201C~a\u201D is not a text." (name-of path))))
    (define-values (a b) (values (lines-of (context-value ctx)) (lines-of theirs)))
    (define language (and (eq? (document-record-kind record) 'code) (language-of record)))
    (define source (document-record-source record))
    (compare-lines! (if (path? source) (name-of source) "This document") a (name-of path) b language)))
(define (compare-texts! name-a a name-b b #:language [language #f])
  (compare-lines! name-a (string-split a "\n" #:trim? #f) name-b (string-split b "\n" #:trim? #f) language))
(define (compare-lines! name-a a name-b b language)
  (define pairs (lines-beside a b))
  (define sides
    (list (make-side name-a a b pairs line-pair-left line-pair-right "\u2212" language)
          (make-side name-b b a pairs line-pair-right line-pair-left "+" language)))
  (void (call-soon (lambda () (open-compare-window! sides (differences pairs))))))
(void (register! 'menu-item 'compare-documents (menu-item 'compare-documents 'tools 5 20)))
(define (name-of path) (path->string (file-name-from-path path)))
;; Without the first half of a line end of two characters.
(define (lines-of value) (map (lambda (l) (string-trim l "\r" #:left? #f)) (string-split (rope->string (document-text value)) "\n" #:trim? #f)))

;; ---- one side ---------------------------------------------------------------------------------------

;; name: of its document. words: its lines, with the empty ones. looks: decorations. figures: how many the last line's number has.
(struct side (name words looks figures))

(define whole-line (text-style #:background 'match))
;; own, others: which line of a pair is this side's, and which is the other's. sign: stands at each line that differs, so that it is not told by colour alone.
(define (make-side name lines other-lines pairs own others sign language)
  (define-values (mine theirs) (values (list->vector lines) (list->vector other-lines)))
  (define shown (for/list ([p (in-list pairs)]) (if (own p) (vector-ref mine (sub1 (own p))) "")))
  (define words (string-join shown "\n"))
  (define marks
    (let loop ([pairs pairs] [shown shown] [at 0] [marks '()])
      (cond
        [(null? pairs) (reverse marks)]
        [else
         (define-values (p line) (values (first pairs) (first shown)))
         (define end (+ at (string-length line)))
         (define its
           (cond
             [(not (own p)) '()]
             [else
              (define number (gutter-mark 'numbers (number->string (own p))))
              (cons (line-decoration at #:gutter (if (line-pair-same? p) (list number) (list number (gutter-mark 'signs sign))))
                    (cond [(line-pair-same? p) '()]
                          [(others p)
                           (define-values (from to _their-to) (middle line (vector-ref theirs (sub1 (others p)))))
                           (if (< from to) (list (style-range (+ at from) (+ at to) whole-line)) '())]
                          [(< at end) (list (style-range at end whole-line))]
                          [else '()]))]))
         (loop (rest pairs) (rest shown) (add1 end) (append its marks))])))
  (side name words (list (decoration-set marks) (decoration-set (colours-in language words))) (max 3 (string-length (number->string (max 1 (length lines)))))))

;; ---- the window -------------------------------------------------------------------------------------

(define shown #f)
(define (compare-window) (and shown (not (window-closed? shown)) shown))
(define (open-compare-window! sides starts)
  (when (compare-window) (window-close! shown))      ; it was for others
  (set! shown (open-window (hear-stop! (page sides starts (lambda () (window-close! shown))))
                           #:title "Compare Documents" #:width 1000 #:height 640 #:min-width 520 #:min-height 280
                           #:menu-bar? #f #:follow-appearance window-theme #:owner (open-shell!))))

(define above 3)      ; lines of what is the same, shown above a difference
(define (page sides starts close!)
  (define ropes (map (lambda (s) (string->rope (side-words s))) sides))
  (define top 1)      ; the line that both have at the top
  (define (go-to-line! line) (for ([el (in-list views)] [rope (in-list ropes)]) (text-view-scroll-to! el (rope-line->offset rope (max 1 (min line (rope-line-count rope)))))))
  (define views
    (for/list ([s (in-list sides)] [rope (in-list ropes)] [i (in-naturals)])
      (text-view (text-document (side-words s)) #:grow 1 #:name (side-name s) #:read-only? #t #:wrap? #f #:font (text-style #:family 'code)
                 #:gutter (list (cons 'numbers (side-figures s)) (cons 'signs 1)) #:decorations (side-looks s)
                 #:on-scroll (lambda (position)
                               (define line (rope-offset->line rope position))
                               (unless (= line top)
                                 (set! top line)
                                 (define other (- 1 i))
                                 (text-view-scroll-to! (list-ref views other) (rope-line->offset (list-ref ropes other) line)))))))
  (define at (signal #f))      ; which difference was gone to last
  (define n (length starts))
  (define (go! i)
    (define line (add1 (list-ref starts i)))
    (signal-set! at i)
    (for ([el (in-list views)] [rope (in-list ropes)]) (let ([place (rope-line->offset rope line)]) (text-view-select! el place place)))
    (set! top (max 1 (- line above)))
    (go-to-line! top))
  (define (step by) (lambda () (let ([now (signal-peek at)]) (go! (if now (max 0 (min (sub1 n) (+ now by))) 0)))))
  (define words
    (computed (lambda ()
                (define now (signal-ref at))
                (cond [(zero? n) "Nothing differs."]
                      [now (format "Difference ~a of ~a" (add1 now) n)]
                      [(= n 1) "1 difference"]
                      [else (format "~a differences" n)]))))
  (column #:align 'stretch
          (apply row #:grow 1 #:gap 12 #:align 'stretch
                 (for/list ([s (in-list sides)] [el (in-list views)])
                   (column #:grow 1 #:gap 6 #:align 'stretch (row #:padding 8 (text (side-name s) #:grow 1)) el)))
          (row #:padding 12 #:gap 8 #:align 'center
               (text words #:live 'polite #:grow 1)
               (button "Previous Difference" #:enabled? (computed (lambda () (let ([now (signal-ref at)]) (and now (positive? now))))) #:action (step -1))
               (button "Next Difference" #:enabled? (computed (lambda () (let ([now (signal-ref at)]) (and (positive? n) (or (not now) (< now (sub1 n))))))) #:action (step 1))
               (button "Close" #:action close!))))
