#lang racket/base
;; The structure field's per-keystroke cost (TEXT-ENGINE-DESIGN §4.5, S2, #555) on the 300 KB benchmark
;; note (rackmac-markdown/tests/fixtures/notes-300k.md), on a full plain-text engine state
;; (engine-extensions 'plain-text): one character typed at the start, middle and end, the mean of N
;; keystrokes, for the state with the field on paragraphs, on Markdown, and without the field; with
;; the field's own parts (rope -> string, the provider's update) timed alone.
;;   racket tools/structure-bench.rkt [N]
(require racket/list racket/file racket/runtime-path
         "../rally/rally-text/main.rkt"
         "../rackmac/text-engine/engine-extensions.rkt"
         "../rackmac/text-engine/structure.rkt"
         (only-in "../rackmac/ext/markdown/md-structure.rkt" markdown-structure-provider)
         ;; the modules that register the rest of a plain-text state's extensions
         "../rackmac/ext/find/find-marks.rkt" "../rackmac/ext/spelling/spell-marks.rkt"
         "../rackmac/text-engine/ext-marks.rkt" "../rackmac/text-engine/layout.rkt"
         (prefix-in md: "../rackmac-markdown/main.rkt"))

(define-runtime-path note-path "../rackmac-markdown/tests/fixtures/notes-300k.md")
(define note (file->string note-path))
(define n (let ([a (current-command-line-arguments)]) (if (> (vector-length a) 0) (string->number (vector-ref a 0)) 100)))

(define (time-ms thunk)
  (collect-garbage 'minor)
  (define t0 (current-inexact-milliseconds))
  (thunk)
  (- (current-inexact-milliseconds) t0))

;; mean ms per keystroke typing n characters from pos, one transaction each
(define (typing-ms s0 pos)
  (define-values (s total)
    (for/fold ([s s0] [total 0.0]) ([i (in-range n)])
      (define tr (make-transaction s #:changes (list (list (+ pos i) (+ pos i) "x"))))
      (define s2 #f)
      (define ms (time-ms (lambda () (set! s2 (apply-transaction s tr)))))
      (values s2 (+ total ms))))
  (/ total n))

(define all (engine-extensions 'plain-text))
(define without (remq structure-extension all))
(define (state exts p)
  (define s0 (make-editor-state note #:extensions exts))
  (if (and p (memq structure-field exts)) (apply-transaction s0 (structure-provider-transaction s0 p)) s0))

(printf "300 KB note: ~a chars, ~a keystrokes per point\n" (string-length note) n)
(define positions (list (cons "start" 0) (cons "middle" (quotient (string-length note) 2)) (cons "end" (string-length note))))
(for ([cfg (list (list "without the field" without #f)
                 (list "paragraphs" all paragraph-structure-provider)
                 (list "Markdown" all markdown-structure-provider))])
  (define s0 (state (cadr cfg) (caddr cfg)))
  (typing-ms s0 0)                                       ; warm up
  (printf "~a:" (car cfg))
  (for ([p positions]) (printf "  ~a ~a ms" (car p) (real->decimal-string (typing-ms s0 (cdr p)) 2)))
  (newline))

;; the parts
(define t (string->text note))
(printf "rope -> string (text->string, 300 KB): ~a ms\n"
        (real->decimal-string (/ (for/sum ([i 20]) (time-ms (lambda () (text->string t)))) 20) 2))
;; S1's reparse and today's parser-reparse! (text% tabs), typing at the middle the same way
(define mid (quotient (string-length note) 2))
(define (chain-ms step)
  (step note 0)                                         ; warm up
  (for/fold ([s note] [total 0.0] #:result (/ total n)) ([i (in-range n)])
    (define pos (+ mid i))
    (define s2 (string-append (substring s 0 pos) "x" (substring s pos)))
    (values s2 (+ total (time-ms (lambda () (step s2 pos)))))))
(define memo (md:make-parse-memo #:extensions md:all-extensions))
(define-values (doc0 r0) (md:reparse #f "" note (md:edit 0 0 note) memo))
(define last-doc doc0)
(define last-s note)
(printf "md:reparse alone (middle, strings given): ~a ms\n"
        (real->decimal-string
         (chain-ms (lambda (s2 pos)
                     (unless (= pos 0)
                       (define-values (d r) (md:reparse last-doc last-s s2 (md:edit pos pos "x") memo))
                       (set! last-doc d) (set! last-s s2))))
         2))
(define parser (md:make-parser #:extensions md:all-extensions))
(void (md:parser-parse! parser note))
(printf "parser-reparse! (middle of the note): ~a ms\n"
        (real->decimal-string
         (chain-ms (lambda (s2 pos) (unless (= pos 0) (md:parser-reparse! parser s2 (md:edit pos pos "x"))))) 2))
;; the field's own share for Markdown: the new string, built from the old one and the edit
(printf "new string from the old one and the edit (300 KB): ~a ms\n"
        (real->decimal-string
         (/ (for/sum ([i 20]) (time-ms (lambda () (string-append (substring note 0 mid) "x" (substring note mid))))) 20) 2))
