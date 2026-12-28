#lang rackmac/part
;; Runs the block of code at the caret and puts what it prints below it (rackmac #770). A note may come from anybody, so only the command run-code-block runs anything, and the command of the
;; window that it calls asks before it runs a text that the person has not allowed yet (rackmac-shell/code-apart.rkt). Opening, showing, changing or saving a note never gets here.
(require racket/list racket/string rackmac/markdown rackmac/shell rackmac/text "editing.rkt")
(provide add-code!)

(define (add-code!)
  (register! 'command 'run-code-block
             (make-command 'run-code-block run-block #:title "&Run Code Block" #:repeatable? #f #:applies in-writable-note?
                           #:help "Runs the block of Racket or Python at the caret and puts what it prints below it. Rackmac asks before it runs a code for the first time. The code cannot reach your files or the network.")
             #:scope here)
  (register! 'command 'put-code-result
             (make-command 'put-code-result put-result #:title "Put the Result of Code in the Note" #:help "Puts what a block of code printed below it." #:repeatable? #f #:applies in-writable-note?
                           #:arguments (list (make-argument 'block value-type) (make-argument 'printed string-type) (make-argument 'why string-type #:optional? #t)))
             #:scope here)
  (for ([item (in-list '((run-code-block 10) (stop-code-block 20) (forget-allowed-code 30)))])
    (register! 'menu-item (first item) (menu-item (first item) 'format 55 (second item)) #:scope here)))

(define languages '("racket" "python"))
(define (language-of b) (findf (lambda (l) (closed-block-of? b l)) languages))
(define (code-of text b)
  (string-join (for/list ([l (in-list (md:code-block-lines b))]) (string-append (make-string (third l) #\space) (string-trim (substring text (first l) (second l)) #px"[\r\n]+" #:left? #f))) "\n"))
(define (blocks-in-note ctx) (md:document-children (tree-in ctx)))

(define (run-block ctx)
  (define at (first (or (context-selection ctx) '(0 0))))
  (define b (findf (lambda (b) (and (language-of b) (<= (md:block-start b) at (md:block-end b)))) (blocks-in-note ctx)))
  (unless b (error "There is no code to run at the caret. Click in a block that starts with ```racket or ```python."))
  (define-values (language code) (values (language-of b) (code-of (whole-text ctx) b)))
  (when (string=? "" (string-trim code)) (error "The block is empty."))
  (define which (or (index-of (map md:block-start (same-ones ctx language code)) (md:block-start b)) 0))
  (run-named-command 'run-code-apart ctx language code 'put-code-result (list language code which)))

;; The blocks with this same code. Which one of them it is, is what a block is known by when its code has ended.
(define (same-ones ctx language code)
  (define text (whole-text ctx))
  (filter (lambda (b) (and (equal? language (language-of b)) (string=? code (code-of text b)))) (blocks-in-note ctx)))

;; As a block that is called `result`, in a fence that nothing in it can end: whatever was printed is only text there, never a task, a view or a heading.
(define (result-block printed why break)
  (define words (string-join (filter (lambda (s) (not (string=? s ""))) (list printed (or why (if (string=? printed "") "(nothing was printed)" "")))) "\n"))
  (define fence (make-string (add1 (apply max 2 (map string-length (regexp-match* #rx"`+" words)))) #\`))
  (string-append fence "result" break (string-replace words "\n" break) break fence))

(define (put-result ctx its printed why)
  (define-values (language code which) (apply values its))
  (define same (same-ones ctx language code))
  (if (>= which (length same))
      (tell-person! "The code ended, but its block was changed or closed, so the result was not put into the note.")
      (change! ctx (list (result-edit ctx (list-ref same which) printed why)) #:label "Run Code Block")))

;; In place of the result that is there from before, or below the block.
(define (result-edit ctx b printed why)
  (define text (whole-text ctx))
  (define break (if (regexp-match? #rx"\r\n" text) "\r\n" "\n"))
  (define new (result-block printed why break))
  (define (ends-line? from to) (regexp-match? #rx"\n$" (substring text from to)))
  (define after-it (let ([l (memf (lambda (o) (= (md:block-start o) (md:block-start b))) (blocks-in-note ctx))]) (and l (pair? (rest l)) (second l))))
  (define end (md:block-end b))
  (cond
    [(and after-it (md:code-block? after-it) (closed-block-of? after-it "result"))
     (define-values (from to) (values (md:block-start after-it) (md:block-end after-it)))
     (list from to (if (ends-line? from to) (string-append new break) new))]
    [else
     (define ended? (ends-line? (md:block-start b) end))
     (define after (substring text end (min (string-length text) (+ end 4))))
     (list end end (string-append (if ended? break (string-append break break)) new
                                  (cond [(string=? after "") break] [ended? (string-append break (if (regexp-match? #px"^[ \t]*\r?\n" after) "" break))] [else ""])))]))
