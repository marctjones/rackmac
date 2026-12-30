#lang racket/base
;; Short forms for what small parts add to texts (docs/REDESIGN.md §3.10), which `(require rackmac/shell)` has. Each registers in the place of what the part had under
;; that name, so that it can be run again while the part goes on. Like entries.rkt, this requires nothing of Rally's.
(require racket/contract/base (only-in "../rackmac-kernel/registry.rkt" register-in-place!) (only-in "../rackmac-kernel/scope.rkt" everywhere scope?)
         (only-in "../rackmac-kernel/window.rkt" declare-form-needs!))
(provide
 (contract-out
  ;; change: is given the words of a text that is about to be saved, and gives those to save. For files that are plain text, such as notes and programs (before-saving.rkt).
  [before-saving! (->* (symbol? (-> string? string?)) (#:scope scope?) void?)]
  ;; Shows what the pattern finds in a text in another look (pattern-marks.rkt).
  [mark-pattern!
   (->* (symbol? (or/c regexp? string?))
        (#:color look-color/c #:background look-color/c #:weight (or/c #f 'bold 'normal) #:slant (or/c #f 'italic 'normal) #:underline (or/c #f 'line 'wavy) #:strike (or/c #f 'line)
         #:scope scope?)
        void?)]
  ;; find: is given the words, and gives where each that it found starts and ends. The rest is as in Rally's text-style.
  [struct marked-pattern
    ([find (-> string? (listof (cons/c exact-nonnegative-integer? exact-nonnegative-integer?)))] [color look-color/c] [background look-color/c] [weight any/c] [slant any/c]
     [underline any/c] [strike any/c])]))

(define look-color/c (or/c #f symbol?))      ; a role of the theme's, such as danger or accent, so that it can be read in each theme

(define (before-saving! name change #:scope [scope everywhere]) (register-in-place! 'before-saving name change #:scope scope))

(struct marked-pattern (find color background weight slant underline strike) #:transparent)
(define (mark-pattern! name pattern #:color [color #f] #:background [background #f] #:weight [weight #f] #:slant [slant #f] #:underline [underline #f] #:strike [strike #f]
                       #:scope [scope everywhere])
  (define its (if (string? pattern) (regexp (regexp-quote pattern)) pattern))
  (define (find words) (regexp-match-positions* its words))
  (register-in-place! 'marked-pattern name (marked-pattern find color background weight slant underline strike) #:scope scope))

(declare-form-needs! 'before-saving! '(documents change))
(declare-form-needs! 'mark-pattern! '(documents read))
