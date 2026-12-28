#lang racket/base
;; Writes rackmac-shell/names/racket.rktd: what the usual libraries of Racket export, and how each name is used, from the documentation that comes with Racket.
;; Rackmac shows it while a person writes a program (rackmac #681, #683), also where no Racket is installed. Run it again for a new version of Racket, whose
;; documentation has to be installed:
;;   racket tools/racket-names.rkt
(require racket/list racket/runtime-path racket/string scribble/blueboxes scribble/xref setup/xref)
(define-runtime-path file "../rackmac-shell/names/racket.rktd")

;; The first that has a name says how it is used.
(define libraries
  '(racket/base racket/list racket/math racket/string racket/match racket/set racket/contract/base racket/contract racket/port racket/file racket/path racket/function racket/format racket/date
    racket/vector racket/sequence racket/stream racket/generator racket/hash racket/bool racket/dict racket/generic racket/class racket/promise racket/system racket/tcp racket/treelist
    racket/runtime-path racket/cmdline racket/pretty racket/symbol racket/keyword racket/bytes racket/random racket/async-channel racket/syntax racket/include racket/local racket/undefined
    syntax/parse/define json rackunit racket))

(define xref (load-collections-xref))
(define boxes (make-blueboxes-cache #t))
;; Its name is what the first line has first, so that is left out: a syntax or a procedure.
(define (use-of library name)
  (define tag (xref-binding->definition-tag xref (list library name) #f))
  (define lines (and tag (fetch-blueboxes-strs tag #:blueboxes-cache boxes)))
  (and lines (pair? (rest lines)) (string-join (map (lambda (l) (string-trim (string-replace l "\u00A0" " ") #:left? #f)) (rest lines)) "\n")))

(define exports
  (for/list ([library (in-list libraries)])
    (dynamic-require library (void))
    (define-values (variables syntaxes) (module->exports library))
    (cons library
          (sort (remove-duplicates (for*/list ([group (in-list (append variables syntaxes))] #:when (eqv? (car group) 0) [e (in-list (cdr group))]
                                               #:unless (regexp-match? #rx"^(?:struct:|#%)" (symbol->string (car e))))
                                     (car e)))
                symbol<?))))
(define uses
  (for*/fold ([found (hasheq)]) ([l (in-list exports)] [name (in-list (cdr l))] #:unless (hash-has-key? found name))
    (define its (use-of (car l) name))
    (if its (hash-set found name its) found)))

(call-with-output-file file #:exists 'truncate
  (lambda (out)
    (define (lines-of all) (for ([a (in-list all)]) (fprintf out "  ~s\n" a)))
    (fprintf out ";; Written by tools/racket-names.rkt from Racket ~a and its documentation, which is MIT or Apache-2.0 (THIRD-PARTY-NOTICES.md).\n" (version))
    (fprintf out "((exports\n") (lines-of exports) (fprintf out " )\n (uses\n")
    (lines-of (for/list ([name (in-list (sort (hash-keys uses) symbol<?))]) (list name (hash-ref uses name)))) (fprintf out " ))\n")))
(printf "~a names, ~a with a use\n" (length (remove-duplicates (append-map cdr exports) eq?)) (hash-count uses))
