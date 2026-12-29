#lang racket/base
;; All that Rackmac takes of Rally's door that Rally has no public names for: requests of Rackmac's own at the door, and tools of its own for a model (rackmac #1067, rally #649). Rally
;; may change these modules in any release, so they are required here and nowhere else.
;;
;; Two submodules, since the program that a model's host starts (mcp.rkt) must load no window:
;;   (submod "rally-door.rkt" application)   opens the door
;;   (submod "rally-door.rkt" server)        the Model Context Protocol, and the tools that read windows

(module application racket/base
  (require racket/contract/base
           (only-in "../rally/rally/door.rkt" door?)
           (only-in "../rally/rally/private/windows/door.rkt" open-door/table)
           (only-in "../rally/rally/private/windows/door-operations.rkt" door-operations operation operation-run))
  (provide
   (contract-out
    ;; windows: a thunk that gives those that can be read. ask: is given what a client calls itself, and a procedure for the answer: 'read, 'act or 'refuse.
    ;; requests: name -> (cons may run). may: 'read, or 'act for what only a client that was let in with 'act may ask. run: from the request to a hash for JSON,
    ;; on the client's own thread.
    [open-reading-door (-> (-> list?) #:name string? #:directory path-string? #:ask (-> string? (-> (or/c 'read 'act 'refuse) any) any)
                           #:requests (hash/c string? (cons/c (or/c 'read 'act) (-> hash? hash?)))
                           door?)]))

  ;; Rally's requests that read, and those given. Rally's own `act`, which presses buttons, is not among them: so there is no request that uses a window, whatever
  ;; a client was let in for.
  (define (open-reading-door windows #:name name #:directory directory #:ask ask #:requests requests)
    (define reading (for/hash ([op (in-list '("windows" "tree" "text" "watch"))]) (values op (hash-ref door-operations op))))
    (define table
      (for/fold ([t (hash-set reading "tree" without-actions)]) ([(name r) (in-hash requests)])
        (hash-set t name (operation (car r) 'session (lambda (_visitor request) ((cdr r) request))))))
    (open-door/table table windows #:name name #:directory directory #:ask ask))

  ;; A tree does not say what could be pressed, since it can not.
  (define without-actions
    (let ([read-tree (operation-run (hash-ref door-operations "tree"))])
      (define (plain node) (hash-set* node 'actions '() 'children (map plain (hash-ref node 'children))))
      (operation 'read 'interface
                 (lambda (visitor request)
                   (define said (read-tree visitor request))
                   (lambda () (hash-update (if (procedure? said) (said) said) 'root plain)))))))

(module server racket/base
  (require (only-in "../rally/rally/private/base/door-tools.rkt" door-tools running-program source-close!)
           (only-in "../rally/rally/private/base/mcp.rkt" serve-mcp tool tool-name tool-run))
  (provide door-tools running-program source-close! serve-mcp tool tool-name tool-run))
