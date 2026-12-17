#lang racket/base
;; Checks a local model on Focus's duplicate reconciliation (docs/FOCUS-NOTES-DESIGN.md §7.2.1, §7.5).
;;
;;   racket tools/focus-eval.rkt [MODEL] [--runs N]
;;
;; Sends each invented task list in tests/focus/eval/duplicates.rktd to Ollama on 127.0.0.1:11434 and
;; compares the model's groups with the expected ones, pair by pair:
;;   false merge  two items the model joined that are different tasks (the costly error: it can hide a task)
;;   missed       two items that are the same task that the model left apart
;; MODEL defaults to qwen3.5:4b. --runs repeats the whole set (models are not deterministic).
;; Never run in CI; needs Ollama running with MODEL pulled. Standard library only.
(require racket/list racket/string racket/port racket/match racket/cmdline racket/runtime-path
         net/http-client json)

(define-runtime-path cases-file "../tests/focus/eval/duplicates.rktd")

(define model "qwen3.5:4b")
(define runs 1)
(command-line
 #:once-each
 [("--runs") n "Repeat the set N times" (set! runs (string->number n))]
 #:args ([m #f]) (when m (set! model m)))

(define system-prompt
  (string-append
   "You group duplicate to-do items. Two items are the same task only if they are the same action, "
   "on the same matter, with the same person or counterparty. Similar wording is not enough: "
   "different companies, people, documents or actions are different tasks. Use only the text given; "
   "do not assume facts that are not stated. Reply with JSON: {\"groups\": [[n, n, ...], ...]} listing "
   "only groups of two or more item numbers that are the same task. Use [] if there are none."))

(define schema
  (hasheq 'type "object"
          'properties (hasheq 'groups (hasheq 'type "array"
                                              'items (hasheq 'type "array"
                                                             'items (hasheq 'type "integer"))))
          'required '("groups")))

(define (user-prompt context items)
  (string-append
   (if (string=? context "") "" (string-append "Background: " context "\n\n"))
   "Items:\n"
   (string-join (for/list ([it items] [i (in-naturals 1)]) (format "~a. ~a" i it)) "\n")))

(define (ask context items)
  (define body
    (jsexpr->bytes
     (hasheq 'model model 'stream #f 'think #f 'format schema
             'options (hasheq 'temperature 0)
             'messages (list (hasheq 'role "system" 'content system-prompt)
                             (hasheq 'role "user" 'content (user-prompt context items))))))
  (define-values (status _headers in)
    (http-sendrecv "127.0.0.1" "/api/chat" #:port 11434 #:method "POST" #:data body
                   #:headers '("Content-Type: application/json")))
  (unless (regexp-match? #rx#"200" status)
    (error 'focus-eval "Ollama answered ~a: ~a" status (port->string in)))
  (define reply (hash-ref (hash-ref (read-json in) 'message) 'content))
  (with-handlers ([exn:fail? (λ (e) (eprintf "  unreadable reply: ~a\n" reply) '())])
    (for/list ([g (hash-ref (string->jsexpr reply) 'groups '())])
      (filter (λ (n) (and (exact-integer? n) (<= 1 n (length items)))) g))))

;; Groups -> the set of unordered pairs (as sorted two-element lists) they imply.
(define (pairs groups)
  (remove-duplicates
   (for*/list ([g groups] [a g] [b g] #:when (< a b)) (list a b))))

(define cases
  (for/list ([c (call-with-input-file cases-file read)])
    (match c [(list 'case name context items groups) (list name context items groups)])))

(define-values (total-false total-missed total-expected)
  (for*/fold ([fm 0] [ms 0] [ex 0]) ([run (in-range runs)] [c cases])
    (match-define (list name context items expected) c)
    (define got (ask context items))
    (define want (pairs expected))
    (define have (pairs got))
    (define false-merges (filter (λ (p) (not (member p want))) have))
    (define missed (filter (λ (p) (not (member p have))) want))
    (printf "~a~a: model ~s; false merges ~a, missed ~a of ~a\n"
            name (if (> runs 1) (format " (run ~a)" (add1 run)) "") got
            (length false-merges) (length missed) (length want))
    (for ([p false-merges])
      (printf "    FALSE MERGE  ~s + ~s\n" (list-ref items (sub1 (first p))) (list-ref items (sub1 (second p)))))
    (for ([p missed])
      (printf "    missed       ~s + ~s\n" (list-ref items (sub1 (first p))) (list-ref items (sub1 (second p)))))
    (values (+ fm (length false-merges)) (+ ms (length missed)) (+ ex (length want)))))

(printf "\n~a: ~a false merge~a; found ~a of ~a duplicate pairs (~a%)\n"
        model total-false (if (= total-false 1) "" "s")
        (- total-expected total-missed) total-expected
        (if (zero? total-expected) 100
            (round (* 100 (/ (- total-expected total-missed) total-expected)))))
