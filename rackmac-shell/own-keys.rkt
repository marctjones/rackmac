#lang racket/base
;; The keys that the person gave to commands (rackmac #965, #461). One setting holds them, so they are with the person's other settings, as text:
;;
;;   ((sort-lines "Mod+Shift+L") (show-markdown-source))
;;
;; A command with a line has those keys in place of the ones that it came with, and none when the line has none. The line holds where the command can
;; be used: that of a command for notes does nothing in a table. keys.rkt puts them over all other keys.
(require racket/contract/base racket/list "../rackmac-kernel/main.rkt" "settings.rkt")
(provide
 (contract-out
  [own-keys (-> any/c (listof (cons/c symbol? (listof key-chord?))))]      ; in a scope chain
  [own-keys-now (-> (listof (cons/c symbol? (listof key-chord?))))]
  [give-keys! (-> symbol? (listof key-chord?) void?)]
  [take-key! (-> symbol? key-chord? void?)]          ; from the command's line, if it has one
  [usual-keys! (->* () (symbol?) void?)]))           ; of the command, or of all

(define (key-name? v) (and (string? v) (with-handlers ([exn:fail? (lambda (_) #f)]) (key-chord v) #t)))
(void (register! 'setting 'keys.own
                 (make-setting-spec 'keys.own (listof (cons/c symbol? (listof key-name?))) '() #:doc "The keys that you gave to commands." #:scopes '(everywhere))))

(define (read-keys lines) (for/list ([l (in-list lines)]) (cons (car l) (map key-chord (cdr l)))))
(define (own-keys chain) (read-keys (setting-ref 'keys.own chain)))
(define (own-keys-now) (read-keys (setting-now 'keys.own)))

(define (written chord) (string->immutable-string (key-chord->string chord)))
(define (change! f) (let ([lines (setting-now 'keys.own)]) (set-setting! 'keys.own (f lines))))
(define ((without name) lines) (filter-not (lambda (l) (eq? (car l) name)) lines))
(define (give-keys! name chords) (change! (lambda (lines) (append ((without name) lines) (list (cons name (map written chords)))))))
(define (take-key! name chord)
  (define its (assq name (own-keys-now)))
  (when (and its (member chord (cdr its))) (give-keys! name (remove chord (cdr its)))))
(define (usual-keys! [name #f])
  (if name (change! (without name)) (reset-settings! '(keys.own))))
