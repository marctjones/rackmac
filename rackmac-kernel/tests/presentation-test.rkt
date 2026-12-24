#lang racket/base
;; Every value shows as text (#914): the protocol, its fallbacks and promises, the test over the registry
;; (docs/PRESENTATIONS.md §11), presentation types, and addresses.
(require rackunit racket/contract/base racket/list racket/string racket/treelist "../main.rkt" "support.rkt")

;; ---- over the registry ----------------------------------------------------------------------------

(define (check-shown who v)
  (define text (present-text v))
  (check-equal? (presented-text->string (present-text v)) (presented-text->string text) who)
  (check-false (stand-in-text? text) who)
  (check-true (<= (string-length (present-title v)) 80) who)
  (check-false (regexp-match? #rx"\n" (present-title v)) who))

(define (check-kind k)
  (define who (format "document kind ~a" (document-kind-name k)))
  (for ([v (in-list (document-kind-examples k))])
    (check-shown who v)))

(test-case "every registered document kind"
  (for ([e (in-list (registry-entries 'document-kind))]) (check-kind (entry-value e))))

(test-case "every registered presentation type: its examples show, and its parent takes them"
  (for ([e (in-list (registry-entries 'presentation-type))]
        ;; only a service, or a person's choice of a file, can make a value of these
        #:unless (memq (entry-key e) '(document-handle file-to-read file-to-write folder-to-read folder-to-write)))
    (define t (entry-value e))
    (check-true (pair? (presentation-type-examples t)) (symbol->string (entry-key e)))
    (for ([x (in-list (presentation-type-examples t))])
      (check-shown (symbol->string (entry-key e)) x)
      (for ([parent (in-list (presentation-type-ancestors t (current-registry)))])
        (check-true (presentation-type-accepts? (entry-value (registry-lookup 'presentation-type parent)) x))))))

(test-case "a kind that cannot show itself, or loses its content, is refused"
  (struct bad (x) #:transparent #:methods gen:presentable [(define (present-text b) (error "never"))])
  (define (decode bytes #:source [_source #f]) (bad 2))
  (define (encode _v) #"x")
  (check-exn #rx"could not be shown"
             (lambda () (make-document-kind 'bad #:value/c bad? #:decode decode #:encode encode #:empty (lambda () (bad 1)) #:examples (list (bad 1)) #:doc "Bad.")))
  (check-exn #rx"value/c" (lambda () (make-document-kind 'n #:value/c number? #:decode decode #:encode encode #:empty (lambda () "a") #:examples '(1) #:doc "N")))
  (define (number round-trip)
    (make-document-kind 'lossy #:value/c number? #:decode (lambda (bytes #:source [_source #f]) 0) #:encode encode #:empty (lambda () 1) #:examples '(1) #:doc "L" #:round-trip round-trip))
  (check-exn #rx"another text" (lambda () (number 'exact)))
  (check-exn #rx"another text" (lambda () (number 'lossy))))

;; ---- the protocol ---------------------------------------------------------------------------------

(struct task (id title done? children)
  #:transparent
  #:methods gen:presentable
  [(define (present-title t) (task-title t))
   (define (present-key t) (task-id t))
   (define (present-cells t) (list (if (task-done? t) "[x]" "[ ]") (task-title t)))
   (define (present-parts t) (list->treelist (task-children t)))])
(define plan (task 1 "Move" #f (list (task 2 "Pack" #t '()) (task 3 "Call" #f (list (task 4 "Ask price" #f '()))))))

(test-case "parts and cells make the text, a line for each part, indented"
  (check-equal? (present-text (list plan)) (parts->text (list plan)))
  (check-equal? (parts->text (list plan)) "[ ]\tMove\n  [x]\tPack\n  [ ]\tCall\n    [ ]\tAsk price"))

(test-case "Racket's own data"
  (check-equal? (map present-text (list "a" 'b 3 #t #\c (string->path "/x"))) '("a" "b" "3" "#t" "c" "/x"))
  (check-equal? (present-text (hash 'b 2 'a 1)) "a\t1\nb\t2")
  (check-equal? (present-text (list "x\ny" 2)) "x y\n2")
  (check-equal? (present-text (vector 1 2)) "1\n2")
  (check-false (presentable? (box 1)))
  (check-equal? (present-title "\n  first\nsecond") "first")
  (check-equal? (string-length (present-title (make-string 200 #\a))) 80)
  (check-equal? (present-part-ref (hash 'a 1) 'a) '(a . 1))
  (check-equal? (present-part-ref (list "a" "b") "b") "b"))

(struct rude () #:methods gen:presentable [(define (present-text r) (error "no"))])
(test-case "showing never raises"
  (check-true (stand-in-text? (present-text (rude))))
  (check-equal? (stand-in-text (rude)) (present-text (rude)))
  (check-true (stand-in-text? (present-title (rude)))))

(test-case "what cannot be edited as text says so"
  (check-exn #rx"editable as text" (lambda () (text->value 5 "6"))))

;; ---- addresses ------------------------------------------------------------------------------------

(define (present-text->string v) (presented-text->string (present-text v)))
(test-case "an address finds the value as it is now"
  (define ref (open! "x"))
  (define p (present-root (current-workspace) ref))
  (check-equal? (presented-address p) (address 'workspace (list ref)))
  (insert! ref 0 "a")
  (define now (refresh-presented (current-workspace) p))
  (check-equal? (present-text->string (presented-value now)) "ax")
  (check-equal? (present-text->string (resolve-address (current-workspace) (address ref '()))) "ax")
  (close! ref)
  (check-false (refresh-presented (current-workspace) p))
  (check-false (resolve-address (current-workspace) (address ref '())))
  ;; What a surface shows and nothing stores cannot go stale.
  (define found (presented "a result" (address 'workspace '(search 3)) 0 #f))
  (check-equal? (refresh-presented (current-workspace) found) found)
  (check-equal? (present-text found) "a result"))

;; ---- types ----------------------------------------------------------------------------------------

(define-presentation-type task #:contract task? #:noun "task" #:examples (list plan) #:default 'toggle-task)
(define-presentation-type open-task #:contract (lambda (v) (and (task? v) (not (task-done? v)))) #:parent 'task #:noun "open task" #:examples (list plan))
(test-case "types: a parent takes what its child takes"
  (check-equal? (presentation-type-ancestors open-task-type (current-registry)) '(task value))
  (check-true (presentation-type-accepts? open-task-type plan))
  (check-false (presentation-type-accepts? open-task-type (task 9 "" #t '())))
  (check-exn #rx"parent does not accept" (lambda () (define-presentation-type wrong #:contract string? #:parent 'number #:noun "x" #:examples '("a")) wrong-type))
  (check-exn #rx"flat-contract" (lambda () (define-presentation-type wrong #:contract (-> any/c any/c) #:noun "x") wrong-type))
  (check-equal? ((presentation-type-read number-type) "12") 12)
  (check-false ((presentation-type-read number-type) "twelve")))

(define-presentation board #:for 'task #:title "Board" #:view (lambda (p) 'board) #:priority 5)
(define-presentation outline #:for 'task #:title "Outline" #:view (lambda (p) 'outline) #:priority 10)
(define-inline-presentation checkbox #:for 'task #:size (lambda (v ctx) (values 10 10)) #:draw void)
(test-case "richer presentations are registry data, best first"
  (define chain (root-scope-chain (current-workspace) (current-registry) 'workspace))
  (check-equal? (map presentation-name (presentations-for (presented plan (address 'workspace '(here)) 0 'task) chain)) '(outline board))
  (check-equal? (presentations-for (presented "x" (address 'workspace '(here)) 0 #f) chain) '())
  (check-true (inline-presentation-replace? checkbox))
  (check-exn #rx"no such presentation type" (lambda () (define-presentation p #:for 'nothing #:title "P" #:view 1) p)))
