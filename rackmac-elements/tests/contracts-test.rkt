#lang racket/base
;; Whom a wrong argument is blamed on (rackmac #950). What a part gives a library for its views, Rackmac's own names and those of
;; Rally's that it passes on, is refused with the name of the function, and the one to blame is the part and no module of Rackmac's.
(require "../../rackmac-shell/tests/isolated.rkt" rackunit racket/list racket/runtime-path
         (only-in "../../rally/rally/main.rkt" signal-peek signal?) (only-in "../../rally/rally/editor.rkt" text-search) (only-in "../../rally/rally/element.rkt" property)
         (only-in "../../rally/rally/private/tree/text-decoration.rkt" decoration-source-key)
         "../../rackmac-kernel/main.rkt" "../../rackmac-shell/tests/support.rkt")
(start-shell!)
(define-runtime-path here "..")

;; Every call of `calls` in one part of this name, and a procedure that makes the call with this number.
(define (caller id library needs calls)
  (part-started
   (load-approved! (part-folder id `((needs ,@needs)) `(require ,library) '(provide start)
                                `(define calls (list ,@(for/list ([c (in-list calls)]) `(lambda () ,c (void)))))
                                '(define (start grants) (lambda (n) ((list-ref calls n))))))))
(define (complaint call! n)
  (with-handlers ([exn:fail? exn-message]) (call! n) "it was taken"))

;; wrong: lists of the function's name, and the call. Each breaks a contract. The message begins with the part and the function, and
;; the blame is on the part's module, which has its name from the part's folder; one of Rackmac's has a whole path.
(define (check-blame id library needs wrong)
  (define call! (caller id library needs (map second wrong)))
  (for ([w (in-list wrong)] [n (in-naturals)])
    (define said (complaint call! n))
    (with-check-info (['call (second w)] ['said (string-info said)])
      (check-regexp-match (starting id (first w)) said)
      (check-equal? (cond [(regexp-match #rx"blaming: ([^\n]*)" said) => second] [else "nobody"]) "main.rkt" "who is blamed"))))
(define (starting id name) (regexp (string-append "^" (regexp-quote (format "~a: ~a: " id name)))))
;; The same for what is refused in words of Rackmac's own.
(define (check-refused id library needs refused)
  (define call! (caller id library needs (map second refused)))
  (for ([r (in-list refused)] [n (in-naturals)])
    (define said (complaint call! n))
    (with-check-info (['call (second r)] ['said (string-info said)])
      (check-regexp-match (starting id (first r)) said)
      (check-regexp-match (third r) said))))
(define elements '((view elements)))

(test-case "a view that is described"
  (check-blame 'wrong-views 'rackmac/views '()
               '([described-view (described-view 5 void)]
                 [described-view (described-view "Notes" (lambda (x) x))]
                 [described-view (described-view "Notes" void #:on-event (lambda () 1))]
                 [view-changed! (view-changed! 5)]
                 [key-press-type (key-press-type 5)]
                 [key-press-key (key-press-key 5)]
                 [key-press-mods (key-press-mods 5)]
                 [drag-description (drag-description #:text 5)]))
  (check-refused 'refused-views 'rackmac/views '() '([drag-description (drag-description #:files '("a")) #rx"may not drag files out"])))

(test-case "a view of elements, and what is passed on with the part's procedures handed over"
  (check-blame 'wrong-elements 'rackmac/elements elements
               '([element-view (element-view 5 void)]
                 [element-view (element-view "Notes" (lambda (x) x))]
                 [signal-set! (signal-set! 5 5)]
                 [signal-observe! (signal-observe! 5 void)]
                 [signal-observe-weakly! (signal-observe-weakly! 5 void)]
                 [while-attached! (while-attached! 5 void)]
                 [drag-data (drag-data #:text 5)]
                 [request-drag-data (request-drag-data 5 '(text) void)]
                 [read-picture (read-picture #"" #:scale 'x)]
                 ;; as a value, and not called where it stands
                 [signal-set! (apply signal-set! '(5 5))]))
  (check-refused 'refused-elements 'rackmac/elements elements
                 '([button (button 5) #rx"element\\?"]   ; Rally's elements check what they are given themselves
                   [canvas (canvas 5) #rx"for #:draw"]
                   [read-picture (read-picture "picture.png") #rx"bytes\\?"]
                   [drag-data (drag-data #:files '("a")) #rx"may not drag files out"]
                   [request-drag-data (request-drag-data #f '(files) void) #rx"is not given dropped files"]
                   [signal-observe! (signal-observe! (signal 1) (lambda () 1)) #rx"procedure-arity-includes/c 1"]
                   [set-property! (set-property! 5 'gap 1) #rx"element\\?"]
                   [set-property! (set-property! (column) "gap" 1) #rx"symbol\\?"]
                   [set-property! (set-property! (column) 'gap (signal 1)) #rx"when the element is made"])))

(test-case "the editor"
  (check-blame 'wrong-editor 'rackmac/editor elements '([text-view-dispatch! (text-view-dispatch! 5 5)] [text-view-run! (text-view-run! 5 5)]))
  (check-refused 'refused-editor 'rackmac/editor elements '([text-view (text-view 5) #rx"editor-state\\?"])))

;; The first load keeps what it compiled, and the second starts from that.
(test-case "a part that was compiled before is blamed as well"
  (define at (part-folder 'wrong-again '((needs (view elements))) '(require rackmac/elements) '(provide start)
                          '(define (start grants) (lambda () (signal-set! 5 5)))))
  (for ([_ (in-range 2)])
    (define p (load-approved! at))
    (check-exn #rx"^wrong-again: signal-set!: .*blaming: main[.]rkt" (part-started p))
    (end-part! p)))

;; racket/contract makes some definitions in the module that uses its names, which have to come before every use.
(test-case "names that are handed over and names that are passed on stand in one procedure"
  (define p (load-approved! (part-folder 'both-kinds '((needs (view elements))) '(require rackmac/elements) '(provide start)
                                         '(define (start grants)
                                            (define words (signal "a"))
                                            (lambda () (list (signal-peek words) (rect-w (rect 1 2 3 4)) (map signal-peek (map signal '(5)))))))))
  (check-equal? ((part-started p)) '("a" 3 (5)))
  (end-part! p))

;; ---- what is exported -------------------------------------------------------------------------------

;; The names that a module exports, as variables and as syntax.
(define (exports-of file)
  (parameterize ([current-namespace (make-base-empty-namespace)])
    (define path (simplify-path (build-path here file)))
    (dynamic-require path (void))
    (define-values (variables syntaxes) (module->exports path))
    (define (at-run-time groups) (append* (for/list ([g (in-list groups)] #:when (eqv? (car g) 0)) (cdr g))))
    (values (at-run-time variables) (at-run-time syntaxes))))

;; An export with no origin list is the module's own. What contract-out and provide-through export is syntax.
(test-case "nothing of Rackmac's own goes out without a contract or a check"
  (for ([file (in-list '("kinds.rkt" "views.rkt" "described-drag.rkt" "elements.rkt" "editor.rkt"))])
    (define-values (variables _syntaxes) (exports-of file))
    (check-equal? (for/list ([v (in-list variables)] #:when (null? (second v)) #:unless (regexp-match? #rx"^struct:" (symbol->string (first v)))) (first v))
                  '() file)))

(test-case "Rally's own way to drag a file does not come with its vocabulary"
  (define-values (variables syntaxes) (exports-of "views.rkt"))
  (check-equal? (for/list ([e (in-list (append variables syntaxes))] #:when (regexp-match? #rx"(^|:)drag-description$" (symbol->string (car e)))) (car e))
                '(drag-description)))

;; Rally keeps what it worked out of a text's lines by the key of what marks them. Without it a long document is laid out again for each letter typed in Find.
(test-case "what marks the matches of a search reaches Rally as it is, and one for a pattern with the part's limits"
  (define marked
    (part-started
     (load-approved! (part-folder 'marks `((needs ,@elements)) '(require rackmac/elements rackmac/editor) '(provide start)
                                  '(define (start grants)
                                     (lambda (pattern?) (text-view (make-editor-state "a cat") #:decorations (list (search-source (text-search "c.t" #:regexp? pattern?))))))))))
  (define (key pattern?)
    (define given (property (marked pattern?) 'decorations))
    (decoration-source-key (first (if (signal? given) (signal-peek given) given))))
  (check-equal? (key #f) (list* 'text 'match (text-search "c.t")))
  (check-false (key #t)))
