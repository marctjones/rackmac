#lang racket/base
;; Time: the command loop, Stop and tasks (docs/KERNEL.md §10).
(require racket/contract/base racket/place
         "private/ambient.rkt" "private/awake.rkt" "private/command.rkt" "private/context.rkt" "private/key-chord.rkt" "private/loop.rkt" "private/pool.rkt"
         "private/run-log.rkt" "private/running.rkt" "private/task.rkt" "private/value.rkt")

(define count/c exact-nonnegative-integer?)

(provide
 (contract-out
  [start-kernel! (-> void?)]
  [invoke (->* (symbol? context?) (#:arguments list? #:key (or/c #f key-chord?)) void?)]
  [run-command
   (->* (symbol? context?) (#:arguments list? #:key (or/c #f key-chord?)) (or/c 'done cancelled? 'not-applicable 'stopped 'asking))]
  [run-command-evt (->* (symbol? context?) (#:arguments list? #:key (or/c #f key-chord?)) evt?)]
  [stop! (-> void?)]
  [running-programs (-> (listof (cons/c symbol? path?)))]
  [stop-programs! (-> void?)]
  [struct run ([id count/c] [invocation invocation?] [owner owner?] [started real?] [repeatable? boolean?]) #:omit-constructor]
  [current-run-id (-> (or/c #f count/c))]
  [recent-runs (-> count/c (listof run?))]
  [last-run (-> (or/c #f run?))]
  [task? (-> any/c boolean?)]
  [task-name (-> task? symbol?)]
  [spawn-task (->* ((-> workspace? any)) (#:name symbol? #:parallel? boolean?) task?)]
  [schedule-after (->* (count/c (-> any)) (#:name symbol?) task?)]
  [task-cancel! (-> task? void?)]
  [task-done-evt (-> task? evt?)]
  [awake-ms (-> real?)]
  [awake-alarm-evt (-> real? evt?)]
  [place-apply (-> (or/c module-path? path?) symbol? place-message-allowed? any/c)]))
