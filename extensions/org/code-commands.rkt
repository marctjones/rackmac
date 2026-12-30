#lang rackmac/part
;; Runs the block of code at the caret and puts its result below it. A file may come from anybody, so only the command org-run-code runs anything, and the command of the window that it
;; calls asks before it runs a text that the person has not allowed yet. A shell's code runs with the person's rights, all other cannot reach files or the network. Opening, showing, exporting or saving a file never gets here.
(require racket/list rackmac/shell rackmac/text "languages.rkt" "running.rkt" "tables.rkt")
(provide add-code!)

;; read-org: the text of a file -> what was read. change!: changes the text, as main.rkt has it. here, org?: the scope of Org files, and whether a context is of one.
(define (add-code! read-org change! here org?)
  (define (run ctx)
    (define its (code-at (read-org (rope->string (document-text (context-value ctx)))) (first (or (context-selection ctx) '(0 0)))))
    (when (string? its) (error its))
    (run-named-command (if (shell? (first its)) 'run-shell-code 'run-code-apart) ctx (first its) (second its) 'org-put-code-result its))
  (define (put ctx its printed [why #f])
    (change! ctx (context-document ctx) "Run Code Block" "There is no such block."
             (lambda (d _place) (let ([changes (result-put d its printed why)]) (if (string? changes) (noted '() changes) changes)))))
  (register! 'command 'org-run-code
             (make-command 'org-run-code run #:title "&Run Code Block" #:repeatable? #f #:applies org?
                           #:help "Runs the block of code at the caret and puts its result below it. Rackmac asks before it runs a code for the first time. A shell\u2019s code runs with all your rights. Python, JavaScript, Ruby, Perl, R and Racket cannot reach your files or the network.")
             #:scope here)
  (register! 'command 'org-put-code-result
             (make-command 'org-put-code-result put #:title "Put the Result of Code in the File" #:help "Puts what a block of code gave below it." #:repeatable? #f #:applies org?
                           #:arguments (list (make-argument 'block value-type) (make-argument 'printed string-type) (make-argument 'why string-type #:optional? #t)))
             #:scope here)
  (for ([item (in-list '((org-run-code org-run-code 10) (org-stop-code stop-code-block 20) (org-forget-code forget-allowed-code 30)))])
    (register! 'menu-item (first item) (menu-item (second item) 'org-format 55 (third item)) #:scope here)))
