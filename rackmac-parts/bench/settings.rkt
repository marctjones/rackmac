#lang racket/base
;; What the settings part takes (docs/REDESIGN.md §3.6): reading one, and changing one, with thirty set. It keeps them as text and
;; reads the text again at each change. No window. Run:
;;   racket rackmac-parts/bench/settings.rkt
(require racket/list "../../rackmac-kernel/main.rkt" "shipped.rkt")

(define names (for/list ([i (in-range 30)]) (string->symbol (format "bench.number-~a" i))))
(for ([name (in-list names)]) (register! 'setting name (make-setting-spec name exact-integer? 0 #:doc "A number.")))
(define (chain) (root-scope-chain (current-workspace) (current-registry) 'workspace))
(define (row label n work)
  (collect-garbage)
  (define times (sort (for/list ([i (in-range n)]) (define start (current-inexact-milliseconds)) (work i) (- (current-inexact-milliseconds) start)) <))
  (define (at p) (real->decimal-string (list-ref times (min (sub1 n) (inexact->exact (floor (* p n))))) 4))
  (printf "  ~a median ~a  99% ~a  slowest ~a\n" (string-append label (make-string (- 22 (string-length label)) #\space)) (at 0.5) (at 0.99) (at 1)))
(define (measure)
  (define name (list-ref names 15))
  (row "reading a setting" 3000 (lambda (_) (setting-ref name (chain))))
  (row "changing a setting" 500 (lambda (i) (call-service 'settings 'set name (add1 i) #f)))
  (unless (eqv? 500 (setting-ref name (chain))) (error 'settings "it reads ~s" (setting-ref name (chain)))))

(module+ main
  (printf "Racket ~a, ~a settings. Milliseconds.\n" (version) (length names))
  (load-shipped-parts!)
  (start-kernel!)
  (call-service 'settings 'open #f)
  (for ([round (in-range 3)])
    (printf "--- round ~a\n" (add1 round))
    (for ([name (in-list names)]) (call-service 'settings 'set name 7 #f))
    (measure))
  (printf "reports: ~s\n" (remove-duplicates (map (lambda (r) (list (report-level r) (report-subject r) (report-message r))) (recent-reports 50)))))
