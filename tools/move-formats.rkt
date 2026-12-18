#lang racket/base
;; Wave 5, MOVE: file-format code leaves rackmac/text-engine/. The mechanical half of the move, kept
;; so it can run again on a newer `main` (docs/PLAN-2026-12-18-BEYOND-EMACS.md, MOVE's row), as R's
;; tools/rename-engine-languages.rkt was:
;;
;;   text-engine/docling-document.rkt  -> docling-document.rkt         (rackmac/, beside docling-view.rkt)
;;   text-engine/docling-kinds.rkt     -> docling-kinds.rkt
;;   text-engine/docling-page.rkt      -> docling-page.rkt
;;   text-engine/csv-structure.rkt     -> table/csv-structure.rkt
;;   text-engine/code-colorers.rkt     -> code/colorers.rkt
;;   text-engine/code-colors.rkt       -> code/colors.rkt
;;   text-engine/code-worker.rkt       -> code/worker.rkt
;;
;; For each file still at its old place the script
;;   1. `git mv`s it to the new place,
;;   2. rewrites the relative module paths (string literals ending in .rkt that name an existing file)
;;      of the moved file itself, so it still reaches its old neighbours (view-kinds.rkt, document.rkt,
;;      ../text-lib.rkt ...),
;;   3. rewrites every other tracked .rkt file's string that named the old place (rackmac/, ext/,
;;      tests/, tools/; api.rkt included), and the prose in comments that spells the old path out
;;      ("text-engine/docling-kinds.rkt", the three code-*.rkt names),
;;   4. deletes the old place's stale compiled/ entries.
;; A second run finds nothing at an old place and nothing to rewrite, says so, and changes nothing.
;;
;; The hand edits that go with it (the two callbacks, the layer table's `code/`, the allow-list) are in
;; MOVE's As-built note. This file and docs/ are never rewritten (docs keep their history).
;;
;;   racket tools/move-formats.rkt           do it, list what changed
;;   racket tools/move-formats.rkt --check   change nothing; list what is still to do (exit 1 if any)
(require racket/system racket/port racket/string racket/list racket/file racket/path racket/cmdline)

;; (old . new), relative to the checkout.
(define moves
  '(("rackmac/text-engine/docling-document.rkt" . "rackmac/docling-document.rkt")
    ("rackmac/text-engine/docling-kinds.rkt"    . "rackmac/docling-kinds.rkt")
    ("rackmac/text-engine/docling-page.rkt"     . "rackmac/docling-page.rkt")
    ("rackmac/text-engine/csv-structure.rkt"    . "rackmac/table/csv-structure.rkt")
    ("rackmac/text-engine/code-colorers.rkt"    . "rackmac/code/colorers.rkt")
    ("rackmac/text-engine/code-colors.rkt"      . "rackmac/code/colors.rkt")
    ("rackmac/text-engine/code-worker.rkt"      . "rackmac/code/worker.rkt")))

(define this-file "tools/move-formats.rkt")
;; The lint's own table and allow-list name the old places on purpose (the allow-list's entries are
;; deleted by hand, the table's patterns say where formats live): never rewritten.
(define left-alone (list this-file "tools/layers.rkt" "tests/layer-lint-test.rkt"))
(define check? (make-parameter #f))
(command-line #:once-each [("--check") "Change nothing; list what is still to do" (check? #t)])

(unless (or (directory-exists? ".git") (file-exists? ".git"))
  (raise-user-error 'move-formats "run it from the repository's top folder"))

(define root (simple-form-path (current-directory)))
(define (abs rel) (simplify-path (build-path root rel)))
(define (dir-of p) (let-values ([(d n x) (split-path p)]) d))
(define (rel->string p) (path->string (find-relative-path root (simplify-path p))))

;; ---------------------------------------------------------------------------------------------
;; What is where

(define old->new   ; absolute old path -> absolute new path, for every move
  (for/hash ([m (in-list moves)]) (values (abs (car m)) (abs (cdr m)))))
(define new->old (for/hash ([(o n) (in-hash old->new)]) (values n o)))

;; The files still at an old place (the ones this run moves).
(define to-move (filter (lambda (m) (file-exists? (abs (car m)))) moves))

(define (tracked-rkt-files)
  (define out (with-output-to-string (lambda () (system "git ls-files -z -- '*.rkt'"))))
  (filter (lambda (f) (and (not (string=? f "")) (not (member f left-alone)) (file-exists? f)))
          (string-split out "\0")))

;; ---------------------------------------------------------------------------------------------
;; Rewriting

;; A string literal that looks like a relative module path.
(define path-lit #px"\"([^\"\\\\\n]*[.]rkt)\"")

;; The relative path to write for `target` (absolute) from the file in directory `dir`.
(define (relative-from dir target)
  (define r (path->string (find-relative-path (simplify-path dir) target)))
  r)

;; Rewrites the module paths of one file's text. `old-dir` is where the file's strings were written
;; against (its own old place); `new-dir` where it stands now. `moved-self?`: the file is one of the
;; moved ones, so every string naming an existing file is re-pointed (the file's own neighbours stay
;; where they are, or are themselves moved: `final` gives a target's place after the move).
(define (final target)   ; the place a file will have once this run is done
  (hash-ref old->new target target))

(define (rewrite-text text old-dir new-dir)
  (regexp-replace*
   path-lit text
   (lambda (all s)
     (cond
       [(regexp-match? #rx"^(racket|rackunit|ffi|net|file|lib|planet|data|syntax|compiler|openssl|db|json|setup|scribble|pict|images|mrlib|framework)/" s) all]
       [(absolute-path? s) all]
       [else
        (define target (simplify-path (build-path old-dir s)))
        (cond
          [(or (hash-has-key? old->new target)   ; a moved file, named at its old place
               (and (not (equal? old-dir new-dir)) (file-exists? target)))   ; a neighbour of a moved file
           (define dest (final target))
           (string-append "\"" (relative-from new-dir dest) "\"")]
          [else all])]))))

;; Prose that spells an old path out. "text-engine/<name>.rkt" -> the new place relative to rackmac/;
;; the three renamed code files by their old bare name (code-colorers.rkt -> code/colorers.rkt).
(define prose-rules
  (append
   (for/list ([m (in-list moves)])
     (cons (regexp (string-append "text-engine/" (regexp-quote (path->string (file-name-from-path (car m))))))
           (path->string (find-relative-path (abs "rackmac") (abs (cdr m))))))
   (for/list ([m (in-list moves)]
              #:unless (equal? (file-name-from-path (car m)) (file-name-from-path (cdr m))))
     (cons (pregexp (string-append "(?<![A-Za-z0-9/._-])"
                                   (regexp-quote (path->string (file-name-from-path (car m))))))
           (path->string (find-relative-path (abs "rackmac") (abs (cdr m))))))))

(define (rewrite-prose text)
  (for/fold ([t text]) ([r (in-list prose-rules)])
    (regexp-replace* (car r) t (regexp-replace-quote (cdr r)))))

(define (rewrite-file rel)
  (define old (file->string rel))
  (define dir (dir-of (abs rel)))
  (define new (rewrite-prose (rewrite-text old dir dir)))
  (and (not (string=? old new)) new))

;; ---------------------------------------------------------------------------------------------
;; Run

(define moved-count 0)
(define stale 0)
(define rewritten '())

(cond
  [(check?)
   (define todo
     (append
      (for/list ([m (in-list to-move)]) (format "still at ~a" (car m)))
      (for/list ([f (in-list (tracked-rkt-files))] #:when (rewrite-file f)) (format "would rewrite ~a" f))))
   (for ([l (in-list todo)]) (displayln l))
   (printf "~a thing(s) to do\n" (length todo))
   (exit (if (null? todo) 0 1))]
  [else
   ;; 1 and 2: move each file, then re-point the moved file's own requires (against its old place)
   (for ([m (in-list to-move)])
     (define old (abs (car m))) (define new (abs (cdr m)))
     (make-directory* (dir-of new))
     (unless (system* (find-executable-path "git") "mv" (car m) (cdr m))
       (raise-user-error 'move-formats "git mv ~a ~a failed" (car m) (cdr m)))
     (define text (file->string new))
     (define text* (rewrite-text text (dir-of old) (dir-of new)))
     (unless (string=? text text*)
       (call-with-output-file new #:exists 'truncate/replace (lambda (o) (write-string text* o))))
     (set! moved-count (add1 moved-count))
     (printf "moved ~a -> ~a\n" (car m) (cdr m)))
   ;; 4: the old places' compiled entries, whenever the old source is gone (also on a checkout that got
   ;; the move by a merge, where this run moved nothing)
   (for ([m (in-list moves)] #:unless (file-exists? (abs (car m))))
     (define old (abs (car m)))
     (define base (regexp-replace #rx"[.]rkt$" (path->string (file-name-from-path old)) ""))
     (for ([ext '(".zo" ".dep")])
       (define c (build-path (dir-of old) "compiled" (string-append base "_rkt" ext)))
       (when (file-exists? c) (delete-file c) (set! stale (add1 stale)))))
   ;; 3: every other file's requires and prose. A moved file was handled above (its strings now sit
   ;; beside the new place), but its prose still gets the old path spelled out replaced.
   (for ([f (in-list (tracked-rkt-files))])
     (define result
       (if (hash-has-key? new->old (abs f))
           ;; a moved file: strings were re-pointed above; here only its prose
           (let* ([old (file->string f)] [new (rewrite-prose old)]) (and (not (string=? old new)) new))
           (rewrite-file f)))
     (when result
       (call-with-output-file f #:exists 'truncate/replace (lambda (o) (write-string result o)))
       (set! rewritten (cons f rewritten))
       (printf "rewrote ~a\n" f)))
   (unless (zero? stale) (printf "~a stale compiled file(s) removed\n" stale))
   (printf "~a file(s) moved, ~a file(s) rewritten~a\n" moved-count (length rewritten)
           (if (and (zero? moved-count) (null? rewritten) (zero? stale)) " (nothing to do)" ""))])
