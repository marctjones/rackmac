#lang racket/base
;; Time: the command loop, Stop, tasks and derived values (docs/KERNEL.md §10).
(require racket/contract/base racket/place
         "private/ambient.rkt" "private/command.rkt" "private/context.rkt" "private/key-chord.rkt" "private/kstate.rkt" "private/loop.rkt" "private/pool.rkt"
         "private/store.rkt" "private/task.rkt" "private/transaction.rkt" "private/value.rkt")

(define count/c exact-nonnegative-integer?)

(provide
 define-derived
 (contract-out
  [start-kernel! (-> void?)]
  [invoke (->* (symbol? context?) (#:arguments list? #:key (or/c #f key-chord?)) void?)]
  [run-command
   (->* (symbol? context?) (#:arguments list? #:key (or/c #f key-chord?)) (or/c 'done cancelled? 'not-applicable 'stopped))]
  [stop! (-> void?)]
  [struct run ([id count/c] [invocation invocation?] [owner owner?] [started real?] [repeatable? boolean?]) #:omit-constructor]
  [current-run-id (-> (or/c #f count/c))]
  [recent-runs (-> count/c (listof run?))]
  [last-run (-> (or/c #f run?))]
  [task? (-> any/c boolean?)]
  [task-name (-> task? symbol?)]
  [spawn-task (->* ((-> workspace? any)) (#:name symbol?) task?)]
  [schedule-after (->* (count/c (-> any)) (#:name symbol?) task?)]
  [task-commit! (-> (or/c transaction? (listof transaction?)) (or/c 'committed 'stale 'gone))]
  [task-cancel! (-> task? void?)]
  [task-done-evt (-> task? evt?)]
  [place-apply (-> (or/c module-path? path?) symbol? place-message-allowed? any/c)]
  [struct derived-spec
    ([name symbol?] [kind symbol?] [compute any/c] [field symbol?] [debounce count/c])
    #:omit-constructor]))

(define (current-run-id) (let ([r (current-run)]) (and r (active-run-id r))))
