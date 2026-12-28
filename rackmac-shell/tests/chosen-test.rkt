#lang racket/base
;; What a part's own view says is chosen (chosen.rkt): Copy and menus have its words from the part, the part has its own data back, and no other part has.
(require "isolated.rkt" "support.rkt" rackunit racket/list
         "../../rackmac-kernel/main.rkt" (except-in "../entries.rkt" panel) "../panel.rkt" "../workspace.rkt")
(start-shell!)

;; Two parts with the same code. Each has a panel whose one row's value it chose, and two commands that say what they find of it.
(define (chooser id)
  (define (named what) (string->symbol (format "~a-~a" id what)))
  (load-approved!
   (part-folder id '() '(require rackmac/shell) '(provide start)
                '(struct cells (names calls))
                '(define its (cells "Tea" (make-hash)))
                '(define value (chosen-value "Row 3" (lambda () (hash-update! (cells-calls its) 'asked add1 0) (cells-names its)) its))
                '(define (found c) (tell-person! (if c (format "~a, asked ~a" (cells-names c) (hash-ref (cells-calls c) 'asked 0)) "nothing")))
                `(define (start grants)
                   (register! 'panel ',id (panel ,(symbol->string id) 'bottom (lambda (ctx) (list value))))
                   (register! 'command ',(named 'look) (make-command ',(named 'look) (lambda (ctx) (found (chosen-value-in ctx cells?))) #:title "Look" #:help "Looks."))
                   (register! 'command ',(named 'take)
                              (make-command ',(named 'take) (lambda (ctx v) (found (chosen-value-data v cells?))) #:title "Take" #:help "Takes one."
                                            #:arguments (list (make-argument 'v value-type)))))))
  (first ((panel-content (panel-named id)) (make-context (current-workspace) #:source 'menu))))
(define mine (chooser 'one))
(define theirs (chooser 'two))
(define (as-shown v) (presented v (address 'workspace '(chosen)) 1 #f))
(define (subject-of . values) (chosen-subject (map as-shown values)))
(define (said) (turns) (last (messages)))

(test-case "its words are those that the part gives when they are asked for"
  (check-true (chosen-value? mine))
  (check-equal? (present-title mine) "Row 3")
  (check-equal? (present-text mine) "Tea")
  (run! #f 'one-look #:subject (subject-of mine))
  (check-equal? (said) "Tea, asked 1" "the procedure ran as the part, once, and the part knows its own data again"))

(test-case "a part has its own data back, of what is chosen and of an argument, and not another part's"
  (run! #f 'one-look #:subject (subject-of "words" theirs mine))
  (check-regexp-match #rx"^Tea" (said) "the first that is its own")
  (run! #f 'one-look #:subject (subject-of theirs))
  (check-equal? (said) "nothing")
  (run! #f 'one-look)
  (check-equal? (said) "nothing")
  (run! #f 'one-take mine)
  (check-regexp-match #rx"^Tea" (said))
  (run! #f 'one-take (as-shown mine))
  (check-regexp-match #rx"^Tea" (said))
  (run! #f 'one-take theirs)
  (check-equal? (said) "nothing")
  (run! #f 'one-take "words")
  (check-equal? (said) "nothing"))
