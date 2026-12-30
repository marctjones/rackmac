#lang racket/base
;; What a part's program plainly needs and its manifest does not ask for (docs/REDESIGN.md §3.10), so that whoever writes a part need not write it twice. The
;; program is read as data: nothing of it runs. What the program needs in a way that only
;; shows while it runs is not found, and (full) and the taking of a name are never worked out.
(require racket/list racket/match
         "command.rkt" "grant.rkt" "libraries.rkt" "live.rkt" "part.rkt" "part-forms.rkt" (only-in "register.rkt" define-registry-kind register!) "registry.rkt")
(provide unasked-requests unasked-in declare-form-needs!)

;; Forms of the program that has the window, which register something for a part: the name of each, with the request that the part needs for it.
(define-registry-kind short-form
  #:key symbol? #:value known-request? #:access 'kernel #:doc "A form that registers something for a part, and what the part has to have been given for that.")
(define (declare-form-needs! name request) (void (register! 'short-form name request)))

(define (unasked-requests path) (unasked-in (read-part-source path)))
(define (unasked-in written)
  (define manifest (part-source-manifest written))
  (cond
    [(or (pair? (part-manifest-patches manifest)) (ordinary-part? written)) '()]
    [else
     (define forms (for*/list ([(name content) (in-hash (part-source-modules written))] [f (in-list (read-forms name content))]) (syntax->datum f)))
     (define own (append-map commands-of forms))
     (define needed (append (append-map (lambda (f) (needs-of f own)) forms) (library-requests (hash-values (part-source-modules written)))))
     (sort (remove* (requests-of manifest) (remove-duplicates (filter known-request? needed))) string<? #:key (lambda (q) (format "~s" q)))]))

;; Calls see with each list in the form, and gives all that it gave.
(define (gathered form see)
  (let walk ([v form])
    (if (pair? v) (append (if (list? v) (see v) '()) (walk (car v)) (walk (cdr v))) '())))

(define (commands-of form)
  (gathered form (lambda (v)
                   (match v
                     [(list* 'define-command (list* (? symbol? name) _) _) (list name)]
                     [(list* 'register! ''command (list 'quote (? symbol? name)) _) (list name)]
                     [_ '()]))))

(define (needs-of form own)
  ;; Having another's command run, unless any part may.
  (define (call name)
    (define e (and (not (memq name own)) (newest-entry (current-registry) 'command name)))
    (if (and e (not (command-open? (entry-value e)))) (list (name-request 'call 'command name)) '()))
  (gathered form
            (lambda (v)
              (match v
                [(or (list 'granted (list 'quote q)) (list 'hash-ref _ (list 'quote (? pair? q)) _ ...)) (if (and (known-request? q) (not (equal? q '(full)))) (list q) '())]
                [(list* 'wrap-command! (list 'quote (? symbol? name)) _) (if (memq name own) '() (list (name-request 'wrap 'command name)))]
                [(list* 'wrap-function! (list 'quote (? symbol? part)) (? string? file) (list 'quote (? symbol? name)) _)
                 (list (name-request 'wrap 'function (function-key part file name)))]
                [(list* (or 'run-named-command 'ask-for-command 'invocation-template 'menu-item 'toolbar-item) (list 'quote (? symbol? name)) _) (call name)]
                [(list* 'bind-key! _ (list 'quote (? symbol? name)) _) (call name)]
                [(list* 'register! (list 'quote (? symbol? kind)) _)
                 (define e (newest-entry (current-registry) 'kind kind))
                 (define access (and e (registry-kind-access (entry-value e))))
                 (if (known-request? access) (list access) '())]
                [(list* (? symbol? name) _ _) (let ([e (newest-entry (current-registry) 'short-form name)]) (if e (list (entry-value e)) '()))]
                [_ '()]))))
