#lang racket/base
;; Examples in the reference that run when the page is built. Each is loaded as a part, by the same loader and with the same limits as a
;; person's own, so it cannot show what a part cannot do. Nothing opens: Rackmac starts on Rally's headless host, with a home of its own,
;; and what an example calls ~/ is a folder that goes when the page is built.
(require "../../rackmac-shell/tests/isolated.rkt" "../../rackmac-shell/tests/support.rkt" (only-in "../../rackmac-kernel/main.rkt" current-workspace document-record-value end-part! set-level! part-started present-text)
         (only-in "../../rackmac-kernel/part/text.rkt" document-text document? rope->string) "../../rackmac-shell/files.rkt" "../../rackmac-shell/workspace.rkt" (only-in "../../rackmac-shell/part-checks.rkt") racket/contract/base racket/file racket/list racket/match racket/string scribble/base (only-in scribble/core block?))
(provide (contract-out
          ;; The strings are the example: what stands in the part's `start`, which is given `grants`. The value of each form that is no
          ;; definition is shown. runs: a command that it registers, and which is run then in a new file with these words (in) and this
          ;; ending (file). What it has afterwards is shown as well.
          [example (->* () (#:libraries (listof symbol?) #:needs list? #:provides (listof symbol?) #:runs (or/c #f symbol?) #:in string? #:file string?)
                        #:rest (listof string?) block?)]))

(define home (build-path folder "home"))
(define started? #f)
(define (start-once!)
  (unless started?
    (set! started? #t)
    (start-shell!)
    (for ([name '(all others)]) (set-level! name 'never))      ; nobody is there to be asked
    (make-directory home)
    (display-to-file "# Garden\n\n- [ ] Water the plants\n" (build-path home "todo.md"))))

(define serial 0)
(define (example #:libraries [libraries '()] #:needs [needs '()] #:provides [provides '()] #:runs [runs #f] #:in [words ""] #:file [ending "txt"] . strings)
  (start-once!)
  (set! serial (add1 serial))
  (define pieces (forms-in (string-trim (string-append* strings))))
  (define forms (at-home (map cdr pieces)))
  (define loaded
    (load-approved!
     (apply part-folder (string->symbol (format "example-~a" serial))
            `((needs ,@(at-home needs)) (provides ,@(for/list ([s (in-list provides)]) `(service ,s))))
            `(,@(if (null? libraries) '() `((require ,@libraries)))
              (provide start)
              ;; Written by the part, since not every value crosses to others.
              (define (written . values) (for/list ([v (in-list values)] #:unless (void? v)) (format "~s" v)))
              (define (start grants)
                (define shown '())
                ,@(for/list ([f (in-list forms)])
                    (if (definition? f) f `(set! shown (cons (call-with-values (lambda () ,f) written) shown))))
                (reverse shown))))))
  (define values-written (part-started loaded))
  (define after (and runs (words-after runs words ending)))
  (end-part! loaded)
  (define-values (lines _none-left)
    (for/fold ([lines '()] [left values-written]) ([p (in-list pieces)] [f (in-list forms)])
      (define code (string-split (car p) "\n" #:trim? #f))
      (if (definition? f)
          (values (append lines code) left)
          (values (append lines code (map (lambda (v) (string-append "⇒ " (string-replace v (path->string home) "~"))) (car left))) (cdr left)))))
  (nested #:style 'code-inset
          (tabular (for/list ([l (in-list (if after (append lines (list (format "The text ~s is then ~s" words after))) lines))])
                     (list (tt l))))))

(define (definition? form)
  (match form [(cons (or 'define 'define-values 'define-command 'struct 'define-syntax-rule) _) #t] [_ #f]))

;; The forms in a string, each as it is written there and as data.
(define (forms-in written)
  (define in (open-input-string written))
  (let loop ()
    (regexp-match #px"^\\s*" in)
    (define from (file-position in))
    (define form (read in))
    (if (eof-object? form)
        '()
        (cons (cons (bytes->string/utf-8 (subbytes (string->bytes/utf-8 written) from (file-position in))) form) (loop)))))

;; The same with the folder of this page's own for the person's home.
(define (at-home v)
  (cond [(pair? v) (cons (at-home (car v)) (at-home (cdr v)))]
        [(and (string? v) (regexp-match? #rx"^~/" v)) (path->string (if (string=? v "~/") home (build-path home (substring v 2))))]
        [else v]))

(define (words-after command words ending)
  (define view (open-file! (put! (format "example-~a.~a" serial ending) words)))
  (define result (run! view command))
  (unless (eq? result 'done) (error 'example "~a gave ~s" command result))
  (define value (document-record-value (view-record (current-workspace) view)))
  (begin0 (if (document? value) (rope->string (document-text value)) (present-text value)) (close-all!)))
