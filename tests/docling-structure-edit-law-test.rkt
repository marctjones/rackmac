#lang racket/base
;; The lens laws for the structural commands in the real editor (docs/DOCLING-MODE-DESIGN.md §8,
;; dl-structure): the same forest view and the same `expect` as docling-structure-law-test.rkt, but
;; `put` opens the file, puts the caret where the edit says and runs Enter, Backspace, Move Up or
;; Down or a Paragraph Type command, then saves. So the page's snips, the diff that rewrites the
;; paragraphs, the caret rules and the save half are all in the loop.
;;
;;   put-get      the file the command wrote reads as the forest the command was meant to make
;;   undo         one undo gives back the file that was opened, byte for byte
;;   soundness    the file written has a sound tree
(require "rally-window.rkt")   ; first: Rally's headless host, the app's window on it and its loop
(require "isolated-home.rkt")   ; second: before any ../rackmac module reads a setting
(require rackunit racket/file racket/class racket/list racket/string
         "../rackmac-lens/main.rkt"
         "../rackmac/editor.rkt" "../rackmac/modes.rkt" "../rackmac/ext/docling/lang-docling.rkt" "../rackmac/command.rkt"
         "docling-page-util.rkt" "../rackmac/ext/docling/docling-view.rkt"
         "../rackmac/ext/docling/model/json.rkt" "../rackmac/ext/docling/model/sync.rkt" "../rackmac/ext/docling/model/structure.rkt"
         "../rackmac/settings.rkt" "docling-gen.rkt" "docling-structure-model.rkt")

(define dir (make-temporary-file "rackmac-docling-structure-law~a" 'directory))
(void (putenv "RACKMAC_HOME" (path->string dir)))
;; Structure: every block the model has is on the page (text inside pictures too)
(setting-set! 'docling-show-labels #t)

(define (with-page s f)
  (define p (make-temporary-file "law~a.json" #f dir))
  (call-with-output-file p #:exists 'truncate (lambda (o) (write-bytes (string->bytes/utf-8 s) o)))
  (define b (open-file! p))
  (set-current-buffer! b)
  (begin0 (f b) (kill-buffer! b) (delete-file p)))

(define (text-paragraphs b)
  (for/list ([p (in-range (add1 (last-paragraph b)))]
             #:when (let ([i (paragraph-info b p)]) (and i (eq? (hd-kind i) 'text))))
    p))

(define (type-command label level)
  (define name (car (findf (lambda (t) (and (equal? (cadr t) label) (equal? (caddr t) level))) paragraph-types)))
  (string->symbol (string-append "docling-type-" (regexp-replace* #rx" " (string-downcase name) "-"))))

(define (apply-edit! b e)
  ;; the model's index is reading order over every block; captions drawn with their table or picture
  ;; are elsewhere on the page, so the paragraph is found through page-entries (reading order)
  (define p (car (list-ref (page-entries b) (cadr e))))
  (define ps (paragraph-start b p))
  (case (car e)
    [(split)
     (define parts (paragraph-runs b p))
     (send (pg b) set-position (+ (vector-ref (list-ref parts (min (caddr e) (sub1 (length parts)))) 1) (cadddr e)))
     (run-command 'docling-enter)]
    [(merge)
     (send (pg b) set-position (add1 ps))
     (when (command-enabled? (find-command 'docling-backspace)) (run-command 'docling-backspace))]
    [(move) (send (pg b) set-position (add1 ps)) (run-command (if (< (caddr e) 0) 'docling-move-up 'docling-move-down))]
    [(relabel) (send (pg b) set-position (add1 ps)) (run-command (type-command (caddr e) (cadddr e)))]
    [(text) (void)]))

(provide put)
(define (put s e) (with-page s (lambda (b) (apply-edit! b e) (bytes->string/utf-8 (send b file-bytes)))))
(define (put-undo s e) (with-page s (lambda (b) (apply-edit! b e) (send (pg b) undo) (bytes->string/utf-8 (send b file-bytes)))))

(define labels '("text" "section_header" "list_item" "title" "code" "caption" "footnote"))
(define (make-edit rng view)
  (define flat (cadr view))
  (define n (length flat))
  (define i (random n rng))
  (define label (car (list-ref flat i)))
  (define runs (list-ref (list-ref flat i) 5))
  ;; Not modelled here, tested on their own: a table or picture moves with its captions (the model moves
  ;; one block), and Enter in a code block is a line break (docling-linebreak-test.rkt)
  (define kind
    (let retry ([k (random 8 rng)] [tries 0])
      (cond [(member label '("table" "picture")) #f]
            [(and (= k 5) (equal? label "caption") (< tries 8)) (retry (random 8 rng) (add1 tries))]
            [(and (<= k 2) (equal? label "code") (< tries 8)) (retry (random 8 rng) (add1 tries))]
            [(or (and (= k 5) (equal? label "caption")) (and (<= k 2) (equal? label "code"))) 6]
            [else k])))
  (case kind
    [(#f) #f]
    [(0 1 2) (if (null? runs)
                 (list 'split i 0 0)
                 (let* ([k (random (length runs) rng)] [len (string-length (car (list-ref runs k)))])
                   (list 'split i k (random (add1 len) rng))))]
    [(3 4) (list 'merge i)]
    [(5) (list 'move i (if (zero? (random 2 rng)) -1 1))]
    [else (let ([l (list-ref labels (random (length labels) rng))])
            (list 'relabel i l (and (equal? l "section_header") (add1 (random 3 rng)))))]))

(test-case "structural commands in the editor satisfy the laws"
  (define failures
    (lens-law-failures #:seed 20261019 #:runs 120 #:steps 5
                       #:source random-docling-string #:edit make-edit
                       #:get get #:put put #:expect expect))
  (for ([f failures])
    (printf "~a at run ~a, step ~a, edit ~s: ~a\n" (lens-failure-law f) (lens-failure-run f) (lens-failure-step f) (lens-failure-edit f) (lens-failure-detail f))
    (void))
  (when (and (getenv "RACKMAC_LAW_DUMP") (pair? failures))   ; every failure, as (source edit)
    (call-with-output-file (getenv "RACKMAC_LAW_DUMP") #:exists 'truncate
      (lambda (o) (write (for/list ([f (in-list failures)]) (list (lens-failure-source f) (lens-failure-edit f))) o))))
  (check-equal? (length failures) 0))

(test-case "one undo gives back the file that was opened"
  (define rng (make-pseudo-random-generator))
  (parameterize ([current-pseudo-random-generator rng]) (random-seed 7))
  (for ([_ 60])
    (define s (random-docling-string rng))
    (define e (make-edit rng (get s)))
    (when e                                      ; #f: a table or picture was picked, which takes no random edit
      (check-equal? (put-undo s e) s (format "~s" e))
      (check-equal? (tree-problems (string->jdoc (put s e))) '() (format "~s" e)))))
