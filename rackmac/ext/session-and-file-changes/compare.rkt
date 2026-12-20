#lang racket/base
;; Compare view for a changed file (#82): the banner's Compare… button. Opens a new, read-only
;; tab that lists the document's lines against the file's, as a unified diff -- unchanged lines
;; plain, "−" for lines only in your version, "+" for lines only on disk -- with long unchanged
;; stretches folded to a line saying how many. Your document is never touched.
(require racket/class racket/list racket/string racket/file (only-in "../../buffer-caret.rkt" buffer-text)
         "../../command.rkt" "../../editor.rkt" "../../mode.rkt" "../../fileio.rkt")
(provide line-diff unified-diff comparison-text compare-with-disk!)

;; Both arguments are lists of lines. Returns a list of (cons tag line), tag 'same, 'mine (only in
;; the first list) or 'disk (only in the second). Common leading and trailing lines are peeled
;; off first, so the quadratic table only covers what actually differs; a middle too large for
;; that (over 4 million cells) is shown as all removed, then all added.
(define (line-diff mine disk)
  (define n (length mine))
  (define m (length disk))
  (define pre (let loop ([a mine] [b disk] [k 0])
                (if (and (pair? a) (pair? b) (equal? (car a) (car b))) (loop (cdr a) (cdr b) (add1 k)) k)))
  (define mine* (drop mine pre))
  (define disk* (drop disk pre))
  (define suf (let loop ([a (reverse mine*)] [b (reverse disk*)] [k 0])
                (if (and (pair? a) (pair? b) (equal? (car a) (car b))) (loop (cdr a) (cdr b) (add1 k)) k)))
  (define mid-mine (take mine* (- (length mine*) suf)))
  (define mid-disk (take disk* (- (length disk*) suf)))
  (append (for/list ([l (in-list (take mine pre))]) (cons 'same l))
          (diff-middle mid-mine mid-disk)
          (for/list ([l (in-list (drop mine (- n suf)))]) (cons 'same l))))

(define (diff-middle a b)
  (define n (length a))
  (define m (length b))
  (cond
    [(and (null? a) (null? b)) '()]
    [(> (* n m) 4000000)
     (append (for/list ([l (in-list a)]) (cons 'mine l)) (for/list ([l (in-list b)]) (cons 'disk l)))]
    [else
     (define av (list->vector a))
     (define bv (list->vector b))
     ;; lcs[i][j]: length of the longest common subsequence of a[i..] and b[j..]
     (define t (make-vector (* (add1 n) (add1 m)) 0))
     (define (ref i j) (vector-ref t (+ (* i (add1 m)) j)))
     (for* ([i (in-range (sub1 n) -1 -1)] [j (in-range (sub1 m) -1 -1)])
       (vector-set! t (+ (* i (add1 m)) j)
                    (if (equal? (vector-ref av i) (vector-ref bv j))
                        (add1 (ref (add1 i) (add1 j)))
                        (max (ref (add1 i) j) (ref i (add1 j))))))
     (let loop ([i 0] [j 0] [acc '()])
       (cond
         [(and (= i n) (= j m)) (reverse acc)]
         [(= i n) (loop i (add1 j) (cons (cons 'disk (vector-ref bv j)) acc))]
         [(= j m) (loop (add1 i) j (cons (cons 'mine (vector-ref av i)) acc))]
         [(equal? (vector-ref av i) (vector-ref bv j)) (loop (add1 i) (add1 j) (cons (cons 'same (vector-ref av i)) acc))]
         [(>= (ref (add1 i) j) (ref i (add1 j))) (loop (add1 i) j (cons (cons 'mine (vector-ref av i)) acc))]
         [else (loop i (add1 j) (cons (cons 'disk (vector-ref bv j)) acc))]))]))

;; The diff as lines of text: unchanged runs longer than 2*context are folded to their first and
;; last `context` lines around a "… N unchanged lines" marker.
(define (unified-diff mine disk #:context [context 3])
  (define d (line-diff mine disk))
  (define (fmt e) (case (car e) [(same) (string-append "  " (cdr e))]
                    [(mine) (string-append "− " (cdr e))] [else (string-append "+ " (cdr e))]))
  (let loop ([d d] [out '()])
    (cond
      [(null? d) (reverse out)]
      [(eq? (car (car d)) 'same)
       (define-values (run rest) (splitf-at d (lambda (e) (eq? (car e) 'same))))
       (define first? (null? out))
       (define last? (null? rest))
       (define len (length run))
       (define keep-head (if first? 0 context))
       (define keep-tail (if last? 0 context))
       (cond
         [(<= len (+ keep-head keep-tail 1))
          (loop rest (append (reverse (map fmt run)) out))]
         [else
          (define folded (- len keep-head keep-tail))
          (loop rest (append (reverse (append (map fmt (take run keep-head))
                                              (list (format "  … ~a unchanged line~a" folded (if (= folded 1) "" "s")))
                                              (map fmt (take-right run keep-tail))))
                             out))])]
      [else (loop (cdr d) (cons (fmt (car d)) out))])))

(define (split-lines s) (if (string=? s "") '() (string-split s "\n" #:trim? #f)))

;; The comparison as one string: a heading line, then the diff (or a note when they are equal).
(define (comparison-text name mine disk)
  (define lines (unified-diff (split-lines mine) (split-lines disk)))
  (define changed? (for/or ([l (in-list lines)]) (regexp-match? #rx"^[−+] " l)))
  (string-append
   (format "Your version of ~a (−) compared with the file on disk (+)\n\n" name)
   (if changed? (string-join lines "\n") "The two are the same.")
   "\n"))

;; Opens the comparison in a new tab and returns it; #f when the document has no file on disk.
(define (compare-with-disk! b)
  (define p (send b get-path))
  (cond
    [(not (and p (file-exists? p))) #f]
    [else
     (define-values (disk enc eol note) (decode-file (file->bytes p)))
     ;; an engine tab born holding the comparison, unmodified, the caret at the start (G2)
     (define c (new-buffer! (format "~a — Compare" (send b get-name))
                            #:text (comparison-text (send b get-name) (buffer-text b) disk)))
     (send c set-read-only! "This is a comparison, not a document. Close it when you are done.")
     (set-current-buffer! c)
     c]))

(define-command (compare-with-disk)
  #:when (lambda () (let ([b (current-buffer)]) (and (send b get-path) (file-exists? (send b get-path)) #t)))
  #:aliases ("compare with file" "show changes on disk" "compare changed file")
  #:help "Show how this document differs from the version of its file on disk, in a new tab."
  #:title "Compare with Disk"
  (unless (compare-with-disk! (current-buffer))
    (message "~a has no file on disk to compare with." (send (current-buffer) get-name))))
