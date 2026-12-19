#lang racket/base
;; Moves a feature's files into rackmac/ext/<name>/ (fast-path rule 7, the generated commit):
;;
;;   racket tools/move-feature.rkt [--root DIR] [--priority N] <name> <file>[:<dest>] ...
;;
;; <file> is relative to rackmac/ ("selection-tools.rkt", "ui/sidebar.rkt"). <dest> is relative to rackmac/ext/<name>/
;; and defaults to the file's base name, so a file drops its subfolder unless <dest> keeps one:
;;   code/colorers.rkt                    -> ext/code-languages/colorers.rkt
;;   ui/sidebar.rkt:ui/sidebar.rkt        -> ext/library/ui/sidebar.rkt   (library/sidebar.rkt takes sidebar.rkt)
;; Two files with one destination are refused.
;;
;; What it does, in order, and each step is a no-op the second time (safe to run twice; a restack reruns it):
;; 1. `git mv` each file not moved yet (a plain rename outside a git checkout, as in its test's fixture tree).
;; 2. Rewrites every module path that names a moved file, in rackmac/ (ext/ included), tests/, tools/ and main.rkt:
;;    a string literal that names a .rkt file relative to its own file (require, define-runtime-path,
;;    define-runtime-module-path-index, dynamic-require, lazy-require, (file ...), submod), and the collection form
;;    `rackmac/<old path>` (a symbol, or inside a string). A moved file's own relative paths are rewritten for its new
;;    place. Comments are left as they are. Not rewritten: a path string relative to something else
;;    (tests/platform-lint-test.rkt names modules relative to rackmac/): step 6 lists those, to fix by hand.
;; 3. Deletes app.rkt's requires of the moved files (a line that names nothing else goes).
;; 4. Writes ext/<name>/main.rkt when there is none: it requires each moved file (but main.rkt and api.rkt) and has a
;;    `load-order` submodule with --priority (default 100). An existing main.rkt is never touched.
;; 5. Deletes the compiled files that go stale: the moved files' own, rackmac/compiled/eval_rkt.* and app_rkt.* (the
;;    compiled built-in list), and tests/compiled/builtins_rkt.* (tests/builtins.rkt's).
;; 6. The old-path check: fails (exit 1) if any code still names a moved file's old path, by relative path or as
;;    rackmac/<old>; lists, without failing, path strings that end in a moved file's old path but name it relative
;;    to something other than their own file ("fix by hand").
(require racket/cmdline racket/file racket/list racket/path racket/string racket/system racket/runtime-path)

(define-runtime-path checkout "..")
(define root (make-parameter (simplify-path checkout)))
(define priority (make-parameter #f))

(define (say fmt . args) (apply printf fmt args) (newline) (flush-output))
(define (rackmac . parts) (simplify-path (apply build-path (root) "rackmac" parts)))
(define (rel-to-root p) (path->string (find-relative-path (root) p)))

;; ---- reading Racket source: code and comments apart ---------------------------------------------------------------
;; The source as a list of (kind start end): 'string (the quotes included), 'comment, or 'code.
(define (segments text)
  (define n (string-length text))
  (define out '())
  (define (emit! kind s e) (when (< s e) (set! out (cons (list kind s e) out))))
  (let loop ([i 0] [code-start 0])
    (cond
      [(>= i n) (emit! 'code code-start n)]
      [else
       (define c (string-ref text i))
       (define (next c2) (and (< (add1 i) n) (char=? (string-ref text (add1 i)) c2)))
       (cond
         [(and (char=? c #\#) (next #\\))                         ; a character: #\" #\; #\| ...
          (loop (min n (+ i 3)) code-start)]
         [(char=? c #\")
          (emit! 'code code-start i)
          (define end (let s ([j (add1 i)])
                        (cond [(>= j n) n]
                              [(char=? (string-ref text j) #\\) (s (+ j 2))]
                              [(char=? (string-ref text j) #\") (add1 j)]
                              [else (s (add1 j))])))
          (emit! 'string i end)
          (loop end end)]
         [(char=? c #\;)
          (emit! 'code code-start i)
          (define end (let s ([j i]) (if (or (>= j n) (char=? (string-ref text j) #\newline)) j (s (add1 j)))))
          (emit! 'comment i end)
          (loop end end)]
         [(and (char=? c #\#) (next #\|))
          (emit! 'code code-start i)
          (define end (let s ([j (+ i 2)] [depth 1])
                        (cond [(>= j n) n]
                              [(and (char=? (string-ref text j) #\|) (< (add1 j) n) (char=? (string-ref text (add1 j)) #\#))
                               (if (= depth 1) (+ j 2) (s (+ j 2) (sub1 depth)))]
                              [(and (char=? (string-ref text j) #\#) (< (add1 j) n) (char=? (string-ref text (add1 j)) #\|))
                               (s (+ j 2) (add1 depth))]
                              [else (s (add1 j) depth)])))
          (emit! 'comment i end)
          (loop end end)]
         [(char=? c #\|)                                         ; |a symbol|: code, but skip its insides
          (define end (let s ([j (add1 i)]) (cond [(>= j n) n] [(char=? (string-ref text j) #\|) (add1 j)] [else (s (add1 j))])))
          (loop end code-start)]
         [else (loop (add1 i) code-start)])]))
  (reverse out))

;; ---- the move ------------------------------------------------------------------------------------------------------
;; A move: (list old-complete new-complete). `moved-now`: the old paths renamed by this run.
(define (plan-moves name specs)
  (define moves
    (for/list ([spec (in-list specs)])
      (define parts (string-split spec ":"))
      (define file (car parts))
      (define dest (if (pair? (cdr parts)) (cadr parts) (path->string (file-name-from-path file))))
      (list (rackmac file) (rackmac "ext" name dest))))
  (define dups (for/list ([g (in-list (group-by cadr moves))] #:when (> (length g) 1)) (cadr (car g))))
  (unless (null? dups)
    (raise-user-error 'move-feature "two files would land on ~a: give each a <dest> (file:dest)"
                      (string-join (map rel-to-root dups) ", ")))
  moves)

(define (git-checkout?) (directory-exists? (build-path (root) ".git")) )
(define (git-mv! old new)
  (make-directory* (path-only new))
  (cond
    [(or (git-checkout?) (file-exists? (build-path (root) ".git")))     ; a worktree's .git is a file
     (unless (parameterize ([current-directory (root)])
               (system* (find-executable-path "git") "mv" (rel-to-root old) (rel-to-root new)))
       (raise-user-error 'move-feature "git mv ~a failed" (rel-to-root old)))]
    [else (rename-file-or-directory old new)]))

;; Every .rkt the rewrite reads: rackmac/ (ext/ included), tests/, tools/, main.rkt.
(define (files-to-rewrite)
  (append
   (for*/list ([d (in-list '("rackmac" "tests" "tools"))]
               #:when (directory-exists? (build-path (root) d))
               [p (in-directory (build-path (root) d)
                                (lambda (dir) (not (equal? (path->string (file-name-from-path dir)) "compiled"))))]
               #:when (regexp-match? #rx"[.]rkt$" (path->string p)))
     (simplify-path p))
   (let ([m (build-path (root) "main.rkt")]) (if (file-exists? m) (list (simplify-path m)) '()))))

;; "rackmac/selection-tools" for rackmac/selection-tools.rkt: the collection form of a module under rackmac/.
(define (collection-name p)
  (string-append "rackmac/" (regexp-replace #rx"[.]rkt$" (path->string (find-relative-path (rackmac) p)) "")))

(define (relative-string from-dir target)
  (define r (path->string (find-relative-path from-dir target)))
  (string-join (string-split r "\\") "/"))

;; Rewrites one file's text. `old-of`: this file's path before this run's renames (itself if it did not move).
(define (rewrite-text text file old-of moves moved-now)
  (define dir (path-only file))
  (define old-dir (path-only (old-of file)))
  (define (new-of p) (let ([m (assoc p moves)]) (if m (cadr m) p)))
  (define (exists-now? p) (or (file-exists? p) (directory-exists? p)))
  ;; the file a relative string names, as it is after the move, or #f
  (define (target-of s)
    (define (try base)
      (define t (simplify-path (build-path base s)))
      (cond [(assoc t moves) (cadr (assoc t moves))]          ; an old path: the file moved
            [(exists-now? t) t]
            [else #f]))
    (define first-dir (if (member (old-of file) moved-now) old-dir dir))
    (define second-dir (if (eq? first-dir dir) old-dir dir))
    (or (try first-dir) (try second-dir)))
  (define collections                                       ; ("rackmac/selection-tools" . "rackmac/ext/text-tools/selection-tools")
    (for/list ([m (in-list moves)]) (cons (collection-name (car m)) (collection-name (cadr m)))))
  (define (rewrite-collections s)
    (for/fold ([s s]) ([c (in-list collections)])
      (regexp-replace* (pregexp (string-append "(?<![-A-Za-z0-9_/.])" (regexp-quote (car c)) "(?![-A-Za-z0-9_/.])"))
                       s (regexp-replace-quote (cdr c)))))
  (define pieces
    (for/list ([seg (in-list (segments text))])
      (define-values (kind s e) (apply values seg))
      (define piece (substring text s e))
      (case kind
        [(comment) piece]
        [(code) (rewrite-collections piece)]
        [(string)
         (define inner (substring piece 1 (sub1 (string-length piece))))
         (cond
           [(and (regexp-match? #rx"^[^ \t\n\\\\\"]+[.]rkt$" inner) (not (regexp-match? #rx"^[a-z]+:" inner)))
            (define abs? (absolute-path? inner))
            (define t (if abs?
                          (let ([p (simplify-path inner)]) (cond [(assoc p moves) (cadr (assoc p moves))] [else #f]))
                          (target-of inner)))
            (define want (and t (if abs? (path->string t) (relative-string dir t))))
            (if (and want (not (equal? want inner)))
                (string-append "\"" want "\"")
                (rewrite-collections piece))]
           [else (rewrite-collections piece)])])))
  (apply string-append pieces))

;; Step 3: app.rkt's requires of moved files go (after step 2 they name ext/): each such string leaves its line, and a
;; line with no code left goes with its comment.
(define (drop-app-requires! moves)
  (define app (rackmac "app.rkt"))
  (when (file-exists? app)
    (define new-paths (map cadr moves))
    (define (moved-string? s) (member (simplify-path (build-path (rackmac) s)) new-paths))
    (define lines (file->lines app))
    (define kept
      (for*/list ([line (in-list lines)]
                  [split (in-value (regexp-match-positions #rx";" line))]
                  [code (in-value (if split (substring line 0 (caar split)) line))]
                  [comment (in-value (if split (substring line (caar split)) ""))]
                  [gone (in-value (filter moved-string? (regexp-match* #rx"\"([^\"]+[.]rkt)\"" code #:match-select cadr)))]
                  [new-code (in-value (for/fold ([c code]) ([g (in-list gone)])
                                        (regexp-replace (regexp (string-append "\"" (regexp-quote g) "\" ?")) c "")))]
                  #:unless (and (pair? gone) (regexp-match? #px"^\\s*$" new-code)))
        (if (null? gone) line (string-append new-code comment))))
    (unless (equal? kept lines)
      (display-lines-to-file kept app #:exists 'truncate)
      (say "app.rkt: its requires of the moved files deleted"))))

;; Step 4: the extension's main.rkt, only when there is none.
(define (write-main! name moves)
  (define main (rackmac "ext" name "main.rkt"))
  (cond
    [(file-exists? main) (say "ext/~a/main.rkt exists: left as it is (add any new file's require by hand)" name)]
    [else
     (define parts (for/list ([m (in-list moves)]
                              #:unless (member (path->string (file-name-from-path (cadr m))) '("main.rkt" "api.rkt")))
                     (relative-string (path-only main) (cadr m))))
     (with-output-to-file main
       (lambda ()
         (printf "#lang racket/base\n")
         (printf ";; The ~a extension (fast path): its entry module, written by tools/move-feature.rkt when it moved; edit by hand.\n" name)
         (printf ";; It requires each of its modules, so each is instantiated when the loader loads ~a.\n" name)
         (printf "(require ~a)\n" (string-join (for/list ([p (in-list parts)]) (format "~s" p)) "\n         "))
         (printf "(module load-order racket/base (provide priority) (define priority ~a))\n" (or (priority) 100))))
     (say "ext/~a/main.rkt written (load-order priority ~a)" name (or (priority) 100))]))

;; Step 5.
(define (delete-stale-compiled! moves)
  (define stale
    (append
     (for*/list ([m (in-list moves)]
                 [ext (in-list '(".zo" ".dep"))])
       (let-values ([(dir file d?) (split-path (car m))])
         (build-path dir "compiled" (string-append (regexp-replace #rx"[.]rkt$" (path->string file) "_rkt") ext))))
     (for*/list ([f (in-list '("eval_rkt" "app_rkt"))] [ext (in-list '(".zo" ".dep"))])
       (rackmac "compiled" (string-append f ext)))
     (for/list ([ext (in-list '(".zo" ".dep"))])
       (build-path (root) "tests" "compiled" (string-append "builtins_rkt" ext)))))
  (for ([p (in-list stale)] #:when (file-exists? p)) (delete-file p)))

;; Step 6: what still names an old path. Returns (values errors to-fix-by-hand), each a list of "file: text".
(define (old-path-check moves)
  (define olds (map car moves))
  (define old-rels (for/list ([o (in-list olds)]) (path->string (find-relative-path (rackmac) o))))
  (define old-collections (map collection-name olds))
  (define errors '())
  (define by-hand '())
  (for ([f (in-list (files-to-rewrite))]
        ;; the map's rows name files by their place before the move, on purpose
        #:unless (equal? (file-name-from-path f) (string->path "extension-map.rkt")))
    (define text (file->string f))
    (define dir (path-only f))
    (for ([seg (in-list (segments text))] #:unless (eq? (car seg) 'comment))
      (define piece (substring text (cadr seg) (caddr seg)))
      (for ([c (in-list old-collections)]
            #:when (regexp-match? (pregexp (string-append "(?<![-A-Za-z0-9_/.])" (regexp-quote c) "(?![-A-Za-z0-9_/.])")) piece))
        (set! errors (cons (format "~a: ~a" (rel-to-root f) c) errors)))
      (when (eq? (car seg) 'string)
        (define inner (substring piece 1 (sub1 (string-length piece))))
        (when (regexp-match? #rx"[.]rkt$" inner)
          (define t (with-handlers ([exn:fail? (lambda (e) #f)])
                      (simplify-path (if (absolute-path? inner) inner (build-path dir inner)))))
          (cond
            [(not t) (void)]
            [(member t olds) (set! errors (cons (format "~a: ~s" (rel-to-root f) inner) errors))]
            [(and (not (file-exists? t))
                  (for/or ([r (in-list old-rels)]) (or (equal? inner r) (string-suffix? inner (string-append "/" r)))))
             (set! by-hand (cons (format "~a: ~s" (rel-to-root f) inner) by-hand))])))))
  (values (reverse errors) (reverse by-hand)))

(define (move-feature! name specs)
  (unless (regexp-match? #rx"^[a-z][a-z0-9-]*$" name)
    (raise-user-error 'move-feature "~s is not an extension name (lower case, digits and -)" name))
  (define moves (plan-moves name specs))
  ;; 1. rename
  (define moved-now
    (for/list ([m (in-list moves)]
               #:when (cond
                        [(file-exists? (car m))
                         (when (file-exists? (cadr m))
                           (raise-user-error 'move-feature "both ~a and ~a exist" (rel-to-root (car m)) (rel-to-root (cadr m))))
                         #t]
                        [(file-exists? (cadr m)) #f]                    ; moved by an earlier run
                        [else (raise-user-error 'move-feature "neither ~a nor ~a exists"
                                                (rel-to-root (car m)) (rel-to-root (cadr m)))]))
      (git-mv! (car m) (cadr m))
      (car m)))
  (say "moved ~a file~a into ext/~a/ (~a already there)" (length moved-now) (if (= 1 (length moved-now)) "" "s") name
       (- (length moves) (length moved-now)))
  ;; 2. rewrite
  (define (old-of f) (let ([m (findf (lambda (m) (equal? (cadr m) f)) moves)]) (if (and m (member (car m) moved-now)) (car m) f)))
  (define changed
    (for/sum ([f (in-list (files-to-rewrite))])
      (define text (file->string f))
      (define new (rewrite-text text f old-of moves moved-now))
      (cond [(equal? new text) 0]
            [else (call-with-output-file f (lambda (o) (write-string new o)) #:exists 'truncate) 1])))
  (say "rewrote paths in ~a file~a" changed (if (= 1 changed) "" "s"))
  ;; 3-5
  (drop-app-requires! moves)
  (write-main! name moves)
  (delete-stale-compiled! moves)
  ;; 6
  (define-values (errors by-hand) (old-path-check moves))
  (for ([h (in-list by-hand)]) (say "fix by hand (a path relative to something else): ~a" h))
  (cond
    [(null? errors) (say "old-path check: no code names an old path") #t]
    [else (for ([e (in-list errors)]) (say "OLD PATH: ~a" e)) #f]))

(module+ main
  (define-values (name specs)
    (command-line
     #:once-each
     [("--root") dir "The checkout (default: this file's)" (root (simplify-path (path->complete-path dir)))]
     [("--priority") n "The load-order priority main.rkt gets (default 100)" (priority (string->number n))]
     #:args (name . files)
     (values name files)))
  (when (null? specs) (raise-user-error 'move-feature "no files named"))
  ;; Any step that raises ends the run with a non-zero status and says so, so a lane never takes a crash for success
  ;; (a pipe such as `| tail` hides the status: check the last line instead).
  (define ok? (with-handlers ([exn:fail? (lambda (e)
                                           (eprintf "move-feature: FAILED, a step raised: ~a\n" (exn-message e))
                                           (exit 2))])
                (move-feature! name specs)))
  (exit (if ok? 0 1)))

(provide move-feature! segments root)
