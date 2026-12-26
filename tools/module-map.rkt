#lang racket/base
;; A map of the code base's modules, and questions about one binding, for people and for AI sessions
;; that would otherwise read whole files to learn which module owns what.
;;
;;   racket tools/module-map.rkt [map] [PREFIX ...]   one entry per module: layer, size, header line,
;;                                                    what it provides, what it requires, who requires it
;;   racket tools/module-map.rkt map --brief [PREFIX ...]
;;                                                    one line per module: path, layer, size, header line
;;   racket tools/module-map.rkt deps FILE            the entry for one module (same as `map FILE`)
;;   racket tools/module-map.rkt impact FILE          every module that requires FILE, directly or not
;;   racket tools/module-map.rkt who-uses NAME [PREFIX ...]
;;                                                    where NAME is defined and every use of it by import,
;;                                                    as path:line:col (check-syntax, so macro uses count)
;;   racket tools/module-map.rkt unused [PREFIX ...]  requires a module does not use (check-syntax)
;;
;; PREFIX and FILE are paths relative to the checkout ("rackmac/ui/", "rackmac/editor.rkt"). `map`,
;; `deps` and `impact` read compiled modules only and are quick (`raco make main.rkt` first); `who-uses`
;; and `unused` expand each module they look at, about a second or two a module.
;;
;; The module list, the require walker and the layer table come from tools/layers.rkt, so the map and
;; the layer lint agree on what a module is and where it sits. Nothing is written to the checkout:
;; the map goes to standard output (or `--out FILE`), so parallel sessions never conflict over it.
(require racket/list racket/string racket/file racket/port racket/path
         syntax/modcode drracket/check-syntax compiler/compilation-path
         "layers.rkt")

(provide module-entry module-exports dependents-of who-uses unused-requires)

;; ---------------------------------------------------------------------------------------------
;; Compiled modules

(define code-namespace #f)
(define code-cache (make-hash))

;; The compiled code of the module at complete path `p`, read from its .zo when current.
(define (module-code p)
  (hash-ref! code-cache p
    (lambda ()
      (unless code-namespace (set! code-namespace (make-base-namespace)))
      (parameterize ([current-namespace code-namespace]
                     [read-accept-reader #t] [read-accept-lang #t])
        (get-module-code p)))))

;; The names the module provides at phase 0 (values and syntax), sorted.
(define (module-exports p)
  (cond
    [(part-module? p) (part-exports p)]
    [else
     (define-values (vars stxs) (module-compiled-exports (module-code p)))
     (define (phase0 lst) (for*/list ([ph (in-list lst)] #:when (eqv? (car ph) 0) [e (in-list (cdr ph))]) (car e)))
     (sort (remove-duplicates (append (phase0 vars) (phase0 stxs))) symbol<?)]))

;; ---------------------------------------------------------------------------------------------
;; The graph

(define (rel p) (relative-to-root p))

;; Every module, relative path -> (list of checkout files it requires, list of libraries it requires).
(define graph-cache #f)
(define (graph)
  (unless graph-cache
    (set! graph-cache
          (for/hash ([p (in-list (source-files))])
            (define rs (module-requires p))
            (values (rel p)
                    (cons (sort (remove-duplicates (map rel (filter checkout-file? rs))) string<?)
                          (sort (remove-duplicates
                                 (for/list ([r (in-list rs)] #:unless (checkout-file? r))
                                   (if (path? r) (rel r) r)))
                                string<?))))))
  graph-cache)

(define reverse-cache #f)
(define (reverse-graph)
  (unless reverse-cache
    (define h (make-hash))
    (for* ([(from reqs) (in-hash (graph))] [to (in-list (car reqs))])
      (hash-update! h to (lambda (l) (cons from l)) '()))
    (set! reverse-cache (for/hash ([(k v) (in-hash h)]) (values k (sort v string<?)))))
  reverse-cache)

;; Every module that requires `target` (relative path), directly or through others, sorted.
(define (dependents-of target)
  (let loop ([todo (list target)] [seen (hash)])
    (cond
      [(null? todo) (sort (remove target (hash-keys seen)) string<?)]
      [else
       (define next (for/list ([d (in-list (hash-ref (reverse-graph) (car todo) '()))]
                               #:unless (hash-ref seen d #f))
                      d))
       (loop (append (cdr todo) next) (for/fold ([s seen]) ([d (in-list next)]) (hash-set s d #t)))])))

;; ---------------------------------------------------------------------------------------------
;; Entries

(define (first-sentence s)
  (define m (regexp-match #px"^(.*?[.!?])(\\s|$)" s))
  (define t (if m (cadr m) s))
  (if (> (string-length t) 200) (string-append (substring t 0 197) "...") t))

(define (line-count p) (length (file->lines p)))

;; The library list is shortened: the base languages every module takes are left out.
(define common-libs '("racket/base" "racket/private/pre-base" "#%kernel" "#%runtime" "#%core"
                      "#%paramz" "#%unsafe" "#%flfxnum" "#%extfl" "#%network" "#%place" "#%futures"
                      "#%foreign" "#%builtin" "#%boot" "#%linklet"))

(define (wrap label items [width 100])
  (if (null? items) ""
      (let loop ([items items] [line (string-append "  " label)] [out '()])
        (cond
          [(null? items) (string-join (reverse (cons line out)) "\n")]
          [else
           (define w (format "~a" (car items)))
           (if (> (+ (string-length line) 1 (string-length w)) width)
               (loop (cdr items) (string-append "      " w) (cons line out))
               (loop (cdr items) (string-append line " " w) out))]))))

;; The map entry for one module (relative path) as text.
(define (module-entry r)
  (define p (build-path repo-root r))
  (define reqs (hash-ref (graph) r (lambda () (cons '() '()))))
  (define users (hash-ref (reverse-graph) r '()))
  (define exports (with-handlers ([exn:fail? (lambda (e) '())]) (module-exports p)))
  (define header (first-sentence (header-text p)))
  (string-join
   (filter (lambda (s) (not (equal? s "")))
           (list (format "~a  [~a]  ~a lines" r (layer-of r) (line-count p))
                 (if (equal? header "") "" (string-append "  " header))
                 (wrap (format "provides (~a):" (length exports)) exports)
                 (wrap "requires:" (car reqs))
                 (wrap "libs:" (filter (lambda (l) (not (member l common-libs))) (cdr reqs)))
                 (wrap (format "used by (~a):" (length users)) users)))
   "\n"))

(define (under-prefixes? r prefixes)
  (or (null? prefixes) (for/or ([x (in-list prefixes)]) (string-prefix? r x))))

(define (modules-under prefixes)
  (for/list ([p (in-list (source-files))] #:when (under-prefixes? (rel p) prefixes)) (rel p)))

;; ---------------------------------------------------------------------------------------------
;; check-syntax questions

;; A character offset (0-based, as check-syntax gives) to "line:col" (1-based line, 0-based column).
(define (offset->line-col text)
  (define starts
    (list->vector (cons 0 (for/list ([c (in-string text)] [i (in-naturals)] #:when (char=? c #\newline)) (add1 i)))))
  (lambda (pos)
    (let loop ([lo 0] [hi (sub1 (vector-length starts))])
      (if (>= lo hi)
          (format "~a:~a" (add1 lo) (- pos (vector-ref starts lo)))
          (let ([mid (quotient (+ lo hi 1) 2)])
            (if (<= (vector-ref starts mid) pos) (loop mid hi) (loop lo (sub1 mid))))))))

(define (file-text p) (call-with-input-file p port->string))

(define (expand-info p)
  (parameterize ([current-namespace (make-base-namespace)])
    (show-content p)))

;; Where `name` (a symbol) is defined among the checkout's modules and every use of it by import in the
;; modules under `prefixes`: a list of (list kind "path:line:col"), kind 'def or 'use. Only modules that
;; require a module providing `name` are expanded.
(define (who-uses name [prefixes '()] #:progress [progress void])
  (define all (source-files))
  (define providers
    (for/list ([p (in-list all)]
               #:when (memq name (with-handlers ([exn:fail? (lambda (e) '())]) (module-exports p))))
      (rel p)))
  (define candidates
    (remove-duplicates
     (append providers
             (for*/list ([pr (in-list providers)] [u (in-list (hash-ref (reverse-graph) pr '()))]) u))))
  (define provider-paths (for/list ([pr (in-list providers)]) (simple-form-path (build-path repo-root pr))))
  (define found
    (for*/list ([r (in-list (sort candidates string<?))]
                #:when (or (member r providers) (under-prefixes? r prefixes))
                [p (in-value (build-path repo-root r))]
                [_ (in-value (progress r))]
                [text (in-value (file-text p))]
                [at (in-value (offset->line-col text))]
                [v (in-list (with-handlers ([exn:fail? (lambda (e) (eprintf "~a: ~a\n" r (exn-message e)) '())])
                              (expand-info p)))]
                [hit (in-value
                      (case (vector-ref v 0)
                        [(syncheck:add-definition-target/phase-level+space)
                         (and (member r providers) (eq? (vector-ref v 3) name)
                              (list 'def (format "~a:~a" r (at (vector-ref v 1)))))]
                        [(syncheck:add-jump-to-definition/phase-level+space)
                         (define id (vector-ref v 3))
                         (define file (vector-ref v 4))
                         (define shown (substring text (vector-ref v 1) (min (string-length text) (vector-ref v 2))))
                         (and (path? file)
                              (or (eq? id name) (equal? shown (symbol->string name)))
                              (let ([f (simple-form-path file)])
                                (or (member f provider-paths) (checkout-file? f)))
                              (list 'use (format "~a:~a" r (at (vector-ref v 1)))))]
                        [else #f]))]
                #:when hit)
      hit))
  ;; by file, then line and column as numbers
  (define (key h)
    (define m (regexp-match #rx"^(.*):([0-9]+):([0-9]+)$" (cadr h)))
    (list (cadr m) (string->number (caddr m)) (string->number (cadddr m))))
  (define (key<? a b)
    (let ([ka (key a)] [kb (key b)])
      (or (string<? (car ka) (car kb))
          (and (equal? (car ka) (car kb))
               (or (< (cadr ka) (cadr kb))
                   (and (= (cadr ka) (cadr kb)) (< (caddr ka) (caddr kb))))))))
  (values providers (sort (remove-duplicates found) key<?)))

;; The requires of module `r` (relative path) that nothing in it uses: a list of "path:line:col  text".
(define (unused-requires r)
  (define p (build-path repo-root r))
  (define text (file-text p))
  (define at (offset->line-col text))
  (remove-duplicates
   (for/list ([v (in-list (expand-info p))]
              #:when (eq? (vector-ref v 0) 'syncheck:add-unused-require))
     (format "~a:~a  ~a" r (at (vector-ref v 1)) (substring text (vector-ref v 1) (vector-ref v 2))))))

;; ---------------------------------------------------------------------------------------------
;; Command line

;; The modules whose compiled file is missing or older than the source. Each is compiled in memory on
;; every run (and its dependents' compiled files may be refused), which is what makes a run slow.
(define (stale-modules)
  (for/list ([p (in-list (source-files))]
             #:unless (or (part-module? p)
                          (let ([zo (get-compilation-bytecode-file p)])
                            (and (file-exists? zo)
                                 (>= (file-or-directory-modify-seconds zo) (file-or-directory-modify-seconds p))))))
    (rel p)))

(define (normalize-arg a)
  ;; a path given from another directory, or with ./, is made relative to the checkout
  (define full (simple-form-path (path->complete-path a)))
  (define r (rel full))
  (if (regexp-match? #rx"^[.][.]" r) a
      (if (and (directory-exists? full) (not (string-suffix? r "/"))) (string-append r "/") r)))

(define (usage)
  (eprintf "usage: racket tools/module-map.rkt [map|deps|impact|who-uses|unused] ARG ... [--out FILE]\n")
  (exit 2))

(module+ main
  (define args (vector->list (current-command-line-arguments)))
  (define-values (out-file rest0)
    (let ([m (member "--out" args)])
      (if (and m (pair? (cdr m)))
          (values (cadr m) (append (takef args (lambda (a) (not (equal? a "--out")))) (cddr m)))
          (values #f args))))
  (define rest rest0)
  (define brief? (and (member "--brief" rest) #t))
  (set! rest (remove "--brief" rest))
  (define commands '("map" "deps" "impact" "who-uses" "unused"))
  (define-values (cmd cmd-args)
    (if (and (pair? rest) (member (car rest) commands)) (values (car rest) (cdr rest)) (values "map" rest)))
  (let ([stale (stale-modules)])
    (unless (null? stale)
      (eprintf "module-map: ~a modules have no current compiled file; for speed run first: raco make ~a\n"
               (length stale)
               (if (> (length stale) 3) "rackmac-shell/main.rkt (and see docs/DEVELOPMENT.md, Tests)" (string-join stale " ")))))
  (define (run)
    (case cmd
      [("map" "deps")
       (define mods (modules-under (map normalize-arg cmd-args)))
       (when (null? mods) (eprintf "no module under ~a\n" cmd-args) (exit 1))
       (for ([r (in-list mods)] [i (in-naturals)])
         (cond
           [brief? (printf "~a  [~a]  ~a lines  ~a\n" r (layer-of r) (line-count (build-path repo-root r))
                           (first-sentence (header-text (build-path repo-root r))))]
           [else (unless (zero? i) (newline))
                 (displayln (module-entry r))]))]
      [("impact")
       (unless (= (length cmd-args) 1) (usage))
       (define r (normalize-arg (car cmd-args)))
       (define ds (dependents-of r))
       (printf "~a modules require ~a, directly or not:\n" (length ds) r)
       (for ([d (in-list ds)]) (printf "  ~a  [~a]\n" d (layer-of d)))]
      [("who-uses")
       (when (null? cmd-args) (usage))
       (define name (string->symbol (car cmd-args)))
       (define-values (providers hits)
         (who-uses name (map normalize-arg (cdr cmd-args))
                   #:progress (lambda (r) (eprintf "  expanding ~a\n" r))))
       (cond
         [(null? providers) (printf "no module of the checkout provides ~a\n" name)]
         [else
          (printf "~a is provided by: ~a\n" name (string-join providers " "))
          (for ([h (in-list hits)] #:when (eq? (car h) 'def)) (printf "  defined  ~a\n" (cadr h)))
          (define uses (filter (lambda (h) (eq? (car h) 'use)) hits))
          (printf "~a uses:\n" (length uses))
          (for ([h (in-list uses)]) (printf "  ~a\n" (cadr h)))])]
      [("unused")
       (eprintf "(a module required only for its effects, such as one that registers commands, shows here too)\n")
       (for ([r (in-list (modules-under (map normalize-arg cmd-args)))])
         (eprintf "  expanding ~a\n" r)
         (for ([u (in-list (with-handlers ([exn:fail? (lambda (e) (eprintf "~a: ~a\n" r (exn-message e)) '())])
                             (unused-requires r)))])
           (displayln u)))]
      [else (usage)]))
  (if out-file
      (with-output-to-file out-file run #:exists 'replace)
      (run)))
