#lang racket/base
;; The settings the person has set, as the provider of the settings service tells them (docs/REDESIGN.md §3.12). The kernel
;; keeps them as entries of the person's, so that settings are resolved like everything else. Where they are written, and how
;; they are edited, is that part's own affair.
(require racket/match
         "ambient.rkt" "data-reader.rkt" "errors.rkt" "invoker.rkt" "provide.rkt" "registry.rkt" "resolve.rkt" "scope.rkt" "service.rkt" "settings.rkt")
(provide tell-settings! told-settings)

;; lines: (list name value scope line), scope as data (settings.rkt), a later one winning over an earlier. They take the place
;; of those told before, in one step. What is wrong with a line is said once, and the line is then without effect: each value
;; has to satisfy the contract of its setting, also of the kernel's own, so no provider can move a limit out of its range.
;; Gives what is wrong.
(define (tell-settings! lines)
  (unless (eq? (current-owner) (appointed-provider 'settings))
    (raise-refused "tell-settings!: ~a does not provide the settings" (owner-id (current-owner))))
  (define new
    (for/list ([l (in-list lines)])
      (match l
        [(list (? symbol? name) (? data? value) scope (? exact-positive-integer? n)) (setting-line name value (datum->scope scope) n)]
        [_ (raise-argument-error 'tell-settings! "(list name value scope line)" l)])))
  (define before
    (registry-swap!
     (lambda (r)
       (define old (told r))
       (define lines-before (map entry->line old))
       (values (if (equal? lines-before new)
                   r
                   (for/fold ([r (if (null? old) r (registry-remove r old))]) ([l (in-list new)])
                     (define-values (next _id)
                       (registry-add r 'setting-value (setting-line-name l) (setting-line-value l) (setting-line-scope l) person-owner
                                     (srcloc 'settings (setting-line-line l) #f #f #f) #f))
                     next))
               lines-before))))
  (define r (current-registry))
  (define problems (setting-problems new r))
  (define known (setting-problems before r))
  (for ([p (in-list problems)] #:unless (member p known)) (report! (report 'error person-owner 'settings p #f)))
  problems)

;; Oldest first, which is the order of the lines.
(define (told r) (for/list ([e (in-list (reverse (owner-entries-in r person-owner)))] #:when (eq? (entry-kind e) 'setting-value)) e))
(define (entry->line e) (setting-line (entry-key e) (entry-value e) (entry-scope e) (srcloc-line (entry-site e))))
(define (told-settings) (map entry->line (told (current-registry))))
