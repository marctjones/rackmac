#lang racket/base
;; The question before code runs (rackmac #770, #904): it shows the code, and says what the code can do where it runs. The yes is for this exact text, run in this way.
(require racket/contract/base racket/list racket/string (only-in "../rally/rally/main.rkt" ask-choice) (only-in "../rackmac-kernel/main.rkt" level-now) "code-approvals.rkt" "code-runner.rkt" "shell-runner.rkt")
(provide
 (contract-out
  ;; way: 'apart, by the code runner, where it reaches nothing of the person's; 'terminal, as any program of theirs; or the folder in which a shell runs it as any program of theirs.
  ;; A yes to one is no yes to the other, and neither to the same code in another folder.
  ;; where: what the code can be read in, such as "the note". means: what it can do, in sentences. go!: is called at once when it was allowed before.
  [ask-to-run (-> (or/c 'apart 'terminal path?) string? string? #:where string? #:means string? (-> any) any)]))

(define (ask-to-run way language code #:where where #:means means go!)
  (define key (cond [(eq? way 'apart) language] [(path? way) (format "~a in the folder ~a" language (path->string way))] [else (string-append language " in a terminal")]))
  (define name (if (path? way) (shell-name language) (language-name language)))
  ;; The person can have chosen to be asked each time when a program starts (Settings). Apart from Rackmac, code starts none that reaches anything.
  (define each? (and (not (eq? way 'apart)) (eq? (or (level-now 'programs) (level-now 'all)) 'each)))
  (if (and (not each?) (code-allowed? key code))
      (go!)
      (ask-choice #f (format (if (eq? way 'terminal) "Run this ~a script in a terminal?" "Run this ~a code?") name) '("Run" "Don\u2019t Run")
                  (lambda (answer) (when (eqv? answer 0) (unless each? (allow-code! key code)) (go!)))
                  #:default 1
                  #:detail (string-append (shown code where) "\n\n" means "\n\n"
                                          (if each? "Rackmac asks each time, as Settings say." (string-append "Rackmac will not ask again for this same code" (if (path? way) " in this folder." ".")))))))

;; Every character that could hide something is written out, and of a long text it is said how much is left out.
(define (shown code where)
  (define lines (string-split code "\n" #:trim? #f))
  (define (cut l) (if (> (string-length l) 300) (string-append (substring l 0 300) (format " \u2026 (~a more characters)" (- (string-length l) 300))) l))
  (define (written c) (format "\\u{~a}" (number->string (char->integer (string-ref c 0)) 16)))
  (define visible (map (lambda (l) (regexp-replace* #px"(?!\t)(?:\\p{Cc}|\\p{Cf}|[\u2028\u2029])" (cut l) written)) lines))
  (define most 24)
  (if (> (length lines) most)
      (string-append (string-join (take visible most) "\n") (format "\n\u2026 and ~a more lines, which you can read in ~a." (- (length lines) most) where))
      (string-join visible "\n")))
