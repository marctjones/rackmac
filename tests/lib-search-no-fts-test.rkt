#lang racket/base
;; Search Library where libsqlite3 has no full-text search at all (some Linux builds): the index keeps each note's
;; text in its bodies table and finds words with LIKE, most occurrences first (rackmac/ext/library/index.rkt).
(void (putenv "RACKMAC_LIBRARY_NO_FTS" "all"))
(require "no-front.rkt")   ; first: GUI tests must never take keyboard focus
(require "isolated-home.rkt")   ; second: before any ../rackmac module reads a setting
(require rackunit racket/file
         "../rackmac/ext/library/index.rkt")

(define dir (make-temporary-file "rackmac-nofts~a" 'directory))
(define (note! name s) (define p (build-path dir name)) (display-to-file s p #:exists 'truncate) p)
(define idx (open-library-index 'memory))
(for ([p (list (note! "Smith.md" "# Smith matter\n\nThe retainer was signed.\n\nCall about the retainer agreement.\n")
               (note! "Jones.md" "# Jones\n\nRetainer unpaid; 100% of it.\n")
               (note! "Garden.md" "# Garden\n\nTomatoes. The retainer wall needs work.\n"))])
  (library-index-update-file! idx p))
(define (titles q #:phrase? [phrase? #f])
  (map index-hit-title (library-index-search q #:index idx #:phrase? phrase?)))

(test-case "no full-text table: the bodies table is searched"
  (check-false (library-index-fts? idx)))

(test-case "every word, any ASCII case, the most occurrences first"
  (check-equal? (titles "retainer") '("Smith matter" "Garden" "Jones") "Smith has it twice; then by title")
  (check-equal? (titles "RETAINER agreement") '("Smith matter"))
  (check-equal? (titles "retain") (titles "retainer") "a part of a word matches")
  (check-equal? (titles "zzzz") '())
  (check-equal? (titles "") '()))

(test-case "a phrase needs its words together and in order; % and _ are themselves"
  (check-equal? (titles "retainer agreement" #:phrase? #t) '("Smith matter"))
  (check-equal? (titles "agreement retainer" #:phrase? #t) '())
  (check-equal? (titles "100%") '("Jones"))
  (check-equal? (titles "1_0") '()))

(test-case "the snippet marks the first match"
  (define hit (car (library-index-search "agreement" #:index idx)))
  (check-regexp-match #rx"\\[agreement\\]" (index-hit-snippet hit)))

(test-case "a removed note is no longer found"
  (delete-file (build-path dir "Garden.md"))
  (library-index-update-file! idx (build-path dir "Garden.md"))
  (check-equal? (titles "wall") '()))

(close-library-index idx)
(delete-directory/files dir)
