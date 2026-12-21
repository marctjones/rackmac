#lang racket/base
;; Show Definition (#916 (old text-first surfaces design §5.2)): open the file a command, setting,
;; toolbar item, status segment or panel was defined in, at its line, with the definition
;; selected. It has exactly two outcomes. The file is on disk: it opens, and Rackmac's own source
;; opens read-only, with that as its reason (init.rkt and ext/*.rkt are always on disk and open as
;; ordinary documents). It is not, as in the built app, where every library is embedded in the
;; executable (rackmac/eval.rkt): "Built into Rackmac (rackmac/commands.rkt, line 479)", never an
;; error.
(require racket/class racket/path racket/string
         "definition-site.rkt" "editor.rkt" "platform.rkt" (only-in "command.rkt" command-wraps)
         (only-in "owner.rkt" extension-uses-internals?)
         (only-in "buffer-api.rkt" buffer-length buffer-substring buffer-line-count buffer-line-start
                  set-buffer-selection!))
(provide site-label show-definition! show-definition-of rackmac-source?
         command-change-labels command-changes-sentence)

;; Rackmac's own folder: this module's directory when it is a file on disk (a checkout or an
;; installation), else #f (the built app, whose modules are embedded). Not a define-runtime-path:
;; `raco distribute` copies runtime paths, and one naming the package's own root crashes it
;; (split-path given 'same).
(define app-dir
  (let ([src (variable-reference->module-source (#%variable-reference))])
    (and (path? src)
         (let-values ([(base name dir?) (split-path src)]) (and (path? base) base)))))

(define (site-path loc)
  (define s (and loc (srcloc-source loc)))
  (cond [(path? s) s] [(string? s) (string->path s)] [else #f]))

(define (under? p dir)
  (and dir (under-dir? p dir)))
(define (under-dir? p dir)
  (define (parts x) (explode-path (simplify-path (path->complete-path x))))
  (define ps (parts p)) (define ds (parts dir))
  (and (>= (length ps) (length ds)) (equal? (for/list ([x ps] [_ ds]) x) ds)))

;; Is p a file of Rackmac itself (this checkout or installation)?
(define (rackmac-source? p) (and p (under? p app-dir)))

;; "rackmac/commands.rkt, line 479", "init.rkt, line 12", "ext/deadlines.rkt": a short name for the
;; file, relative to Rackmac's own folder or the config folder, else the file name.
(define (site-label loc)
  (define p (site-path loc))
  (define name
    (cond
      [(not p) "an unknown place"]
      [(under? p app-dir)
       (path->string (build-path "rackmac" (find-relative-path (simplify-path (path->complete-path app-dir))
                                                               (simplify-path (path->complete-path p)))))]
      [(under? p (config-dir))
       (path->string (find-relative-path (simplify-path (path->complete-path (config-dir)))
                                         (simplify-path (path->complete-path p))))]
      [(file-exists? p) (path->string (file-name-from-path p))]
      [else
       ;; a built-in recorded on another machine: the part from its "rackmac" folder down
       (define parts (map path->string (explode-path p)))
       (define i (for/last ([x parts] [k (in-naturals)] #:when (string=? x "rackmac")) k))
       (if i (string-join (drop* parts i) "/") (path->string (file-name-from-path p)))]))
  (if (srcloc-line loc) (format "~a, line ~a" name (srcloc-line loc)) name))

(define (drop* xs n) (if (zero? n) xs (drop* (cdr xs) (sub1 n))))

;; Opens loc's file at its line, the definition selected; returns the document, or #f (and says
;; where it is) when the file is not on disk.
;; also: #f, or a sentence said after the definition opens, or after "Built into Rackmac (…)." in the same
;; message (Show Definition of a Command's "Also changed by …").
(define (show-definition! loc #:also [also #f])
  (define p (site-path loc))
  (cond
    [(and p (file-exists? p) (open-file! p))   ; #f: Rackmac can't open the file, and said so
     => (lambda (b) (begin0 (show-definition-in! b p loc) (when also (message "~a" also))))]
    [(and p (file-exists? p)) #f]
    [else
     (message "Built into Rackmac (~a).~a" (site-label loc) (if also (string-append " " also) ""))
     #f]))
(define (show-definition-in! b p loc)
  (set-current-buffer! b)
  (when (rackmac-source? p) (send b set-read-only! "Part of Rackmac, shown read-only."))
  ;; through the seam, so it works whichever engine the file opened in (G2); positions and lines
  ;; are clamped to the text, as text% clamped them
  (define last (buffer-length b))
  (define line (srcloc-line loc))
  (define pos (let ([q (srcloc-position loc)]) (and q (sub1 q))))
  (define span (srcloc-span loc))
  (cond
    [(and pos (< pos last) (equal? (buffer-substring pos (add1 pos) b) "("))
     (set-buffer-selection! pos (min last (+ pos (or span 0))) b)]
    [line (let ([s (buffer-line-start (max 1 (min line (buffer-line-count b))) b)]) (set-buffer-selection! s s b))]
    [else (set-buffer-selection! 0 0 b)])
  b)

;; Show Definition for kind/name: the recorded site, or a sentence saying none is known.
(define (show-definition-of kind name #:also [also #f])
  (define loc (definition-site kind name))
  (if loc
      (show-definition! loc #:also also)
      (begin (message "Rackmac does not know where ~a was defined.~a" name (if also (string-append " " also) ""))
             #f)))

;; What changed a command (wrap-command!), outermost first, in the words help uses: "Deadlines
;; (ext/deadlines.rkt, line 12)", "Rackmac (rackmac/x.rkt, line 3)" for Rackmac's own, "live code" for
;; one evaluated with no extension and no file.
(define (command-change-labels name)
  (for/list ([w (in-list (command-wraps name))])
    (define who (car w))
    (define loc (caddr w))
    (define by (cond [who who]
                     [(and loc (rackmac-source? (site-path loc))) "Rackmac"]
                     [else "live code"]))
    ;; #843: a person's extension on the internal tier says so, since an update may break the change
    (define by* (if (and who (extension-uses-internals? who)) (format "~a, which uses internals and may break on update" by) by))
    (if loc (format "~a (~a)" by* (site-label loc)) by*)))

;; Show Definition's sentence for a command something changed, or #f when nothing did.
(define (command-changes-sentence name)
  (define ls (command-change-labels name))
  (and (pair? ls)
       (format "Also changed by ~a~a; Explain a Command lists every change."
               (car ls)
               (if (null? (cdr ls)) "" (format " and ~a more" (length (cdr ls)))))))

(definition-opener show-definition!)
