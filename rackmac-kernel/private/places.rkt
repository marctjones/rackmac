#lang racket/base
;; Which file or folder a grant reaches (docs/TRUST.md §9.5). Every use of a door asks here: links are followed first, and what
;; is compared is the file itself and not its name, since one name can be spelled in several ways where capitals do not count
;; (#855). Between this and the opening of the file another program could put a link in its place; that is accepted.
(require racket/match racket/path "errors.rkt" "grant.rkt" "home.rkt")
(provide grant-place place-in below? real-place may-be-granted?)

;; The complete path, with no link in it, of the file or folder that a grant is for. It need not exist.
(define (grant-place g)
  (define p (real-place (written-path (cadr (grant-request g)))))
  (define within (grant-within g))
  (when (and within (not (inside? p (real-place within))))
    (raise-refused "~a leads out of ~a, the folder that was given" p within))
  (when (rackmacs-own? p) (raise-refused "~a is Rackmac's own, which no part is given" p))
  p)
;; p: a real place.
(define (rackmacs-own? p) (for/or ([own (in-list (never-granted))]) (inside? p (real-place own))))
(define (may-be-granted? p) (not (rackmacs-own? (real-place p))))

;; What `relative` names in the folder of a grant, as a path. relative: a string, with no way up out of the folder.
(define (place-in g relative who)
  (define name (and (string? relative) (string->immutable-string relative)))   ; a part could change it after it was looked at
  (unless (and name (path-string? name) (relative-path? name) (andmap path? (explode-path name)))
    (raise-argument-error who "the name of something in the folder" relative))
  ;; By its steps, since a request writes a path in one way only: "a//b" is "a/b", and "a/" is "a".
  (apply build-path (explode-path (build-path (written-path (cadr (grant-request g))) name))))

(define (exists? p) (or (file-exists? p) (directory-exists? p)))

;; A part of the path that does not exist yet is added to the real place of the folder above it.
(define (real-place p)
  (cond
    [(exists? p) (normalize-path p)]
    [(link-exists? p) (raise-refused "~a is a link to something that is not there" p)]
    [else
     (match-define-values (base name _) (split-path p))
     (if (and (path? base) (path? name)) (build-path (real-place base) name) p)]))

;; The same for paths as they are written.
(define (below? p folder) (inside? (real-place p) (real-place folder)))
;; Whether p is the file or folder itself, or below it. Both are real places.
(define (inside? p folder)
  (define same?
    (cond
      [(exists? folder)
       (define identity (file-or-directory-identity folder))
       (lambda (q) (and (exists? q) (= (file-or-directory-identity q) identity)))]
      [else
       (define (spelled q) (path->string (path->directory-path q)))
       (define spelling (spelled folder))
       (lambda (q) (string-ci=? (spelled q) spelling))]))
  (let up ([q p])
    (or (same? q)
        (let-values ([(base _name _dir?) (split-path q)])
          (and (path? base) (up base))))))
