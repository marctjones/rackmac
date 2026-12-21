#lang racket/base
;; The lens laws for editing a Docling page (docs/DOCLING-MODE-DESIGN.md §8, dl-sync), through
;; rackmac-lens and the real editor: the source is the file's text, the view is what the page
;; holds (each text block's label and runs, read from the head and join snips), `get` opens the
;; file, and `put` opens it, types or deletes inside one run, and saves. Random documents come
;; from docling-gen.rkt.
;;
;;   get-put      opening and saving changes nothing (byte for byte)
;;   put-get      the file an edit wrote opens as the edited page
;;   undo         undoing the edit in the editor and saving gives back the old file
;;   locality     no other block changed, and the references are still a sound tree
(require "rally-window.rkt")   ; first: Rally's headless host, the app's window on it and its loop
(require "isolated-home.rkt")   ; second: before any ../rackmac module reads a setting
(require rackunit racket/file racket/class racket/list racket/string
         "../rackmac-lens/main.rkt"
         "../rackmac/editor.rkt" "../rackmac/modes.rkt" "../rackmac/ext/docling/lang-docling.rkt" "docling-page-util.rkt"
         "../rackmac/ext/docling/docling-view.rkt" "../rackmac/ext/docling/model/json.rkt" "../rackmac/ext/docling/model/model.rkt" "../rackmac/ext/docling/model/sync.rkt"
         "../rackmac/ext/docling/model/format.rkt"
         "docling-gen.rkt")

(define dir (make-temporary-file "rackmac-docling-law~a" 'directory))
(void (putenv "RACKMAC_HOME" (path->string dir)))

(define (with-page s f)
  (define p (make-temporary-file "law~a.json" #f dir))
  (call-with-output-file p #:exists 'truncate (lambda (o) (write-bytes (string->bytes/utf-8 s) o)))
  (define b (open-file! p))
  (begin0 (f b) (kill-buffer! b) (delete-file p)))

(define (run-view r) (list (run-text r) (run-bold r) (run-italic r) (run-underline r) (run-strike r) (run-script r) (run-link r)))
(define (block-view b) (list (block-label b) (block-level b) (block-marker b) (block-depth b) (map run-view (block-runs b))))
(define (page-view b) (for/list ([x (editor-blocks b)] #:when (eq? (block-kind x) 'text)) (block-view x)))
(define (get s) (with-page s page-view))

;; (list 'insert bi ri offset string) (list 'delete bi ri from to), inside one run of one text block;
;; (list 'format bi from to kind): the selection [from, to) of the block's text, toggled
(define (make-edit rng view)
  (define bi (random (length view) rng))
  (define runs (list-ref (list-ref view bi) 4))
  (define ri (random (length runs) rng))
  (define t (car (list-ref runs ri)))
  (cond
    [(zero? (random 3 rng))
     (let* ([text (string-join (map car runs) " ")]
            [a (random (add1 (string-length text)) rng)]
            [z (min (string-length text) (+ a (random 14 rng)))])
       (list 'format bi a z (list-ref '(bold italic underline strike super sub) (random 6 rng))))]
    [(and (positive? (string-length t)) (zero? (random 3 rng)))
     (let* ([a (random (string-length t) rng)] [z (+ a 1 (random (- (string-length t) a) rng))])
       (list 'delete bi ri a z))]
    [else (list 'insert bi ri (random (add1 (string-length t)) rng) (random-words rng 3))]))

(define (view->runs vs) (for/list ([v vs]) (run (car v) (list-ref v 1) (list-ref v 2) (list-ref v 3) (list-ref v 4) (list-ref v 5) (list-ref v 6) #f)))

(define (edit-text t e)
  (case (car e)
    [(insert) (string-append (substring t 0 (cadddr e)) (list-ref e 4) (substring t (cadddr e)))]
    [(delete) (string-append (substring t 0 (cadddr e)) (substring t (list-ref e 4)))]))

(define (expect view e)
  (for/list ([b (in-list view)] [i (in-naturals)])
    (cond
      [(and (= i (cadr e)) (eq? (car e) 'format))
       (list-set b 4 (map run-view (toggle-format (view->runs (list-ref b 4)) (caddr e) (cadddr e) (list-ref e 4))))]
      [else (expect* b i e)])))
(define (expect* b i e)
  (let ()
    (if (= i (cadr e))
        (list-set b 4 (for/list ([r (list-ref b 4)] [k (in-naturals)])
                        (if (= k (caddr e)) (list-set r 0 (edit-text (car r) e)) r)))
        b)))

;; where the edit lands in the editor: the position of the run's text
(define (apply-edit! b e)
  (if (eq? (car e) 'format) (apply-format! b e) (apply-text-edit! b e)))
(define (apply-format! b e)
  (define paragraphs (for/list ([p (in-range (add1 (last-paragraph b)))]
                                #:when (let ([i (paragraph-info b p)]) (and i (eq? (hd-kind i) 'text))))
                       p))
  (define ps (add1 (paragraph-start b (list-ref paragraphs (cadr e)))))
  (send (pg b) set-position (+ ps (caddr e)) (+ ps (cadddr e)))
  (docling-format! b (list-ref e 4)))
(define (apply-text-edit! b e)
  (define paragraphs (for/list ([p (in-range (add1 (last-paragraph b)))]
                                #:when (let ([i (paragraph-info b p)]) (and i (eq? (hd-kind i) 'text))))
                       p))
  (define part (list-ref (paragraph-runs b (list-ref paragraphs (cadr e))) (caddr e)))
  (define start (vector-ref part 1))
  (case (car e)
    [(insert) (send (pg b) insert (list-ref e 4) (+ start (cadddr e)))]
    [(delete) (send (pg b) delete (+ start (cadddr e)) (+ start (list-ref e 4)))]))

(define (put s e) (with-page s (lambda (b) (apply-edit! b e) (bytes->string/utf-8 (send b file-bytes)))))
(define (put-undo s e) (with-page s (lambda (b) (apply-edit! b e) (send (pg b) undo) (bytes->string/utf-8 (send b file-bytes)))))

(define (untouched s s2 e)
  (define a (get s))
  (define b (get s2))
  (and (= (length a) (length b))
       (for/and ([x a] [y b] [i (in-naturals)]) (or (= i (cadr e)) (equal? x y)))
       (null? (tree-problems (string->jdoc s2)))))

(test-case "editing a random page in the editor satisfies the laws"
  (define failures
    (lens-law-failures #:seed 20261018 #:runs 80 #:steps 5
                       #:source random-docling-string #:edit make-edit
                       #:get get #:put put #:expect expect
                       #:identity (lambda (view) (list 'insert 0 0 0 ""))        ; types nothing
                       #:untouched untouched))
  (for ([f failures]) (displayln (lens-failure->string f)))
  (check-equal? failures '()))

(test-case "undoing an edit in the editor gives back the file that was opened"
  (define rng (make-pseudo-random-generator))
  (parameterize ([current-pseudo-random-generator rng]) (random-seed 99))
  (for ([_ 30])
    (define s (random-docling-string rng))
    (define e (make-edit rng (get s)))
    (unless (eq? (car e) 'format) (check-not-equal? (put s e) s "the edit changed the file"))   ; a format of no word is a no-op
    (check-equal? (put-undo s e) s (format "~s" e))))
