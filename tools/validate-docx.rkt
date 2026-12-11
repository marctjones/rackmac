#lang racket/base
;; Checks the .docx files rackmac-docx writes against two independent implementations, with no Word needed:
;;   1. Microsoft's Open XML SDK validator (tools/docx-validate, a small .NET program): the errors an edited file has
;;      that the same file before the edit does not have.
;;   2. pandoc, as an independent reader: it must read every file, see the same comments (author and words), and agree
;;      with our tracked changes: rejecting them gives the text before the edit, and accepting a tracked edit gives the
;;      same text as making it as a plain edit.
;; The documents are the public corpus (rackmac-docx/tests/corpus) with each editing operation applied through the real
;; API: plain and tracked insert and delete, add, reply, resolve, edit and delete a comment (also while tracking), a
;; redline from Compare, and a save with no edit. A pass is evidence, not proof, that Word opens the files: Word's own
;; repair rules are not all in the schemas. See docs/RICH-DOCUMENTS-DESIGN.md §7.2 for the checks that need Word.
;;
;;     racket tools/validate-docx.rkt            run everything
;;     racket tools/validate-docx.rkt --keep DIR also keep the generated files in DIR
;; Needs `dotnet` (the .NET SDK; the first run restores the DocumentFormat.OpenXml package) and `pandoc`. Either
;; missing is reported and skipped; the exit status is 1 if any check that did run failed.
(require racket/file racket/list racket/path racket/port racket/string racket/runtime-path json
         "../rackmac-docx/main.rkt")

(define-runtime-path corpus-dir "../rackmac-docx/tests/corpus")
(define-runtime-path validator-dir "docx-validate")

(define author "Pat Lee")
(define date "2026-12-10T09:00:00Z")

;; ---- running programs --------------------------------------------------------------------------

(define (run exe . args)
  (define-values (sp out in err) (apply subprocess #f #f #f exe args))
  (close-output-port in)
  (define o (port->string out))
  (define e (port->string err))
  (close-input-port out) (close-input-port err)
  (subprocess-wait sp)
  (values (subprocess-status sp) o e))

(define dotnet (or (find-executable-path "dotnet")
                   (let ([p (build-path (find-system-path 'home-dir) ".dotnet" "dotnet")]) (and (file-exists? p) p))))
(define pandoc (find-executable-path "pandoc"))

;; ---- generating the pairs ----------------------------------------------------------------------
;; A pair is (name base-bytes edited-bytes twin): `twin` names the pair that makes the same edit untracked, or #f.

(struct pair (name base edited twin tracked?))

(define-syntax-rule (step st f arg ...) (let-values ([(s c) (f st arg ...)]) s))
(define (bytes-of st) (edit-state->bytes st))
(define (first-paragraph-id d)
  (for/first ([p (in-list (all-paragraphs (docx-body d)))]
              #:when (and (para-id p) (>= (paragraph-length p) 24)))
    (para-id p)))
(define (last-comment-id st) (comment-id (last (docx-comments (edit-state-docx st)))))
(define (first-comment-id st) (comment-id (first (docx-comments (edit-state-docx st)))))

(define (pairs-for tag file)
  (define d (open-docx file))
  (define pid (first-paragraph-id d))
  (define (name op) (format "~a-~a" tag op))
  (define s0 (make-edit-state d))
  (define t0 (set-tracking s0 (tracking-handlers author)))
  (define range (cons (cons pid 2) (cons pid 9)))
  (define b0 (bytes-of s0))
  (define plain-ins (step s0 insert-text (cons pid 4) "INSERTED "))
  (define plain-del (step s0 delete-range range))
  (define c1 (step s0 add-comment range "Is this right?" #:author author #:date date))
  (define c1t (set-tracking c1 (tracking-handlers author)))
  (define c2 (step c1 reply-to-comment (first-comment-id c1) "Yes, checked." #:author "Sam Wu" #:date date))
  (define c3 (step c2 set-comment-done (first-comment-id c2) #t))
  (define redline
    (docx->bytes (compare-docx d (open-docx (bytes-of plain-ins)) #:author author #:date date)))
  (list
   (pair (name "insert") b0 (bytes-of plain-ins) #f #f)
   (pair (name "delete") b0 (bytes-of plain-del) #f #f)
   (pair (name "insert-tracked") b0 (bytes-of (step t0 insert-text (cons pid 4) "INSERTED ")) (name "insert") #t)
   (pair (name "delete-tracked") b0 (bytes-of (step t0 delete-range range)) (name "delete") #t)
   (pair (name "comment-add") b0 (bytes-of c1) #f #f)
   (pair (name "comment-add-tracked") b0 (bytes-of (step t0 add-comment range "Is this right?" #:author author #:date date))
         (name "comment-add") #t)
   (pair (name "comment-reply") (bytes-of c1) (bytes-of c2) #f #f)
   (pair (name "comment-reply-tracked") (bytes-of c1t)
         (bytes-of (step c1t reply-to-comment (first-comment-id c1) "Yes, checked." #:author "Sam Wu" #:date date))
         (name "comment-reply") #t)
   (pair (name "comment-resolve") (bytes-of c2) (bytes-of c3) #f #f)
   (pair (name "comment-reopen") (bytes-of c3) (bytes-of (step c3 set-comment-done (first-comment-id c3) #f)) #f #f)
   (pair (name "comment-edit") (bytes-of c3) (bytes-of (step c3 edit-comment (first-comment-id c3) "Is this right? Please confirm.")) #f #f)
   (pair (name "comment-delete-reply") (bytes-of c3) (bytes-of (step c3 delete-comment (last-comment-id c3))) #f #f)
   (pair (name "comment-delete-thread") (bytes-of c3) (bytes-of (step c3 delete-comment (first-comment-id c3))) #f #f)
   (pair (name "compare-redline") b0 redline #f #f)))

(define (all-pairs)
  (append
   (for/list ([f (in-list (sort (directory-list corpus-dir #:build? #t) path<?))]
              #:when (regexp-match? #rx"[.]docx$" (path->string f)))
     (pair (format "~a-saved-unedited" (path->string (path-replace-extension (file-name-from-path f) #"")))
           (file->bytes f) (docx->bytes (open-docx f)) #f #f))
   (pairs-for "memo" (build-path corpus-dir "pandoc-memo.docx"))
   (pairs-for "contract" (build-path corpus-dir "pandoc-contract.docx"))))

;; ---- pandoc ------------------------------------------------------------------------------------

(define label-rx #px"^[(\\[]?[0-9a-z]{1,3}[.)\\]]$|^[-•*]$")   ; list labels: pandoc writes them, the text does not
;; pandoc marks strikethrough with ~~, writes super- and subscripts as Unicode (x² for x2) and footnote marks as [1]:
;; none of these is a difference
(define (tokens s)
  (filter (lambda (w) (not (regexp-match? label-rx w)))
          (string-split (string-normalize-nfkd (string-downcase (regexp-replace* #px"\\[[0-9]+\\]" (string-replace s "~~" "") ""))))))

(define (pandoc-text path mode)   ; -s keeps the document title, which our paragraphs include
  (define-values (status out err) (run pandoc "-f" "docx" (format "--track-changes=~a" mode) "-s" "-t" "plain" "--wrap=none" path))
  (if (zero? status) (tokens out) (error 'pandoc "~a (~a): ~a" path mode (string-trim err))))

(define (inline-text xs)
  (apply string-append
         (for/list ([x (in-list xs)])
           (case (and (hash? x) (hash-ref x 't #f))
             [("Str") (hash-ref x 'c)]
             [("Space" "SoftBreak" "LineBreak") " "]
             [else (cond [(and (hash? x) (list? (hash-ref x 'c #f))) (inline-text* (hash-ref x 'c))]
                         [else ""])]))))
(define (inline-text* v)   ; any nested pandoc JSON: collect the words
  (cond [(hash? v) (inline-text (list v))]
        [(list? v) (string-append* (map (lambda (e) (if (list? e) (inline-text* e) (inline-text (list e)))) v))]
        [else ""]))

;; (author . words) for each comment pandoc sees
(define (pandoc-comments path)
  (define-values (status out err) (run pandoc "-f" "docx" "--track-changes=all" "-t" "json" path))
  (unless (zero? status) (error 'pandoc "~a: ~a" path (string-trim err)))
  (define found '())
  (let walk ([v (string->jsexpr out)])
    (cond
      [(and (hash? v) (equal? (hash-ref v 't #f) "Span"))
       (define c (hash-ref v 'c))
       (define attr (first c))
       (when (member "comment-start" (second attr))
         (define kv (for/hash ([p (in-list (third attr))]) (values (first p) (second p))))
         (set! found (cons (cons (hash-ref kv "author" "") (string-join (tokens (inline-text* (second c))))) found)))
       (walk (hash-ref v 'c))]
      [(hash? v) (for ([(k x) (in-hash v)]) (walk x))]
      [(list? v) (for-each walk v)]
      [else (void)]))
  (sort found string<? #:key (lambda (p) (string-append (car p) "|" (cdr p)))))

(define (our-comments bytes)
  (sort (for/list ([c (in-list (docx-comments (open-docx bytes)))])
          (cons (comment-author c) (string-join (tokens (comment-text c)))))
        string<? #:key (lambda (p) (string-append (car p) "|" (cdr p)))))

(define (subsequence? small big)
  (let loop ([s small] [b big])
    (cond [(null? s) #t] [(null? b) #f] [(equal? (car s) (car b)) (loop (cdr s) (cdr b))] [else (loop s (cdr b))])))

(define (first-difference a b)
  (define n (for/first ([x (in-list a)] [y (in-list b)] [i (in-naturals)] #:when (not (equal? x y))) i))
  (define i (or n (min (length a) (length b))))
  (format "first difference at word ~a: ~s vs ~s" i (take (drop a (min i (length a))) (min 4 (max 0 (- (length a) i))))
          (take (drop b (min i (length b))) (min 4 (max 0 (- (length b) i))))))

;; ---- main ----------------------------------------------------------------------------------------

(define keep-dir
  (let ([a (current-command-line-arguments)])
    (and (= (vector-length a) 2) (equal? (vector-ref a 0) "--keep") (string->path (vector-ref a 1)))))

(define failures 0)
(define (fail! fmt . args) (set! failures (add1 failures)) (printf "  FAIL ~a\n" (apply format fmt args)))

(define dll
  (and dotnet
       (let-values ([(status out err) (run dotnet "build" "-nologo" "-v" "q" "-c" "Release" (path->string (build-path validator-dir "DocxValidate.csproj")))])
         (cond [(zero? status) (build-path validator-dir "bin" "Release" "net10.0" "DocxValidate.dll")]
               [else (printf "dotnet build failed, skipping the Open XML SDK checks:\n~a~a\n" out err) #f]))))
(unless dotnet (printf "dotnet not found: skipping the Open XML SDK validator checks.\n"))
(unless pandoc (printf "pandoc not found: skipping the pandoc checks.\n"))

(define dir (or keep-dir (make-temporary-file "rackmac-validate~a" 'directory)))
(make-directory* dir)
(define pairs (all-pairs))
(define tracked-text (make-hash))   ; pair name -> pandoc text of its edited file, accepted

(printf "~a pairs, in ~a\n" (length pairs) dir)
(for ([p (in-list pairs)])
  (define base (build-path dir (string-append (pair-name p) ".base.docx")))
  (define edited (build-path dir (string-append (pair-name p) ".docx")))
  (display-to-file (pair-base p) base #:exists 'truncate)
  (display-to-file (pair-edited p) edited #:exists 'truncate)
  (printf "~a\n" (pair-name p))
  (when dll
    (define-values (status out err) (run dotnet (path->string dll) "--diff" (path->string base) (path->string edited)))
    (cond [(zero? status) (printf "  ok   Open XML SDK: no errors the edit added\n")]
          [else (fail! "Open XML SDK: errors the edit added:\n~a~a" (string-join (map (lambda (l) (string-append "       " l)) (string-split out "\n")) "\n") err)]))
  (when pandoc
    (with-handlers ([exn:fail? (lambda (e) (fail! "pandoc: ~a" (exn-message e)))])
      (define acc (pandoc-text edited "accept"))
      (hash-set! tracked-text (pair-name p) acc)
      (define problems '())
      (define (problem! fmt . a) (set! problems (cons (apply format fmt a) problems)))
      ;; our accepted text is in what pandoc shows when it accepts everything
      (define ours (let ([d (open-docx (pair-edited p))])
                     (tokens (string-join (map para-text (all-paragraphs (accept-all (docx-body d)))) "\n"))))
      (unless (subsequence? ours acc) (problem! "accepted text differs from ours: ~a" (first-difference ours acc)))
      ;; rejecting our tracked changes gives the text before the edit, as pandoc reads it
      (when (pair-tracked? p)
        (define rej (pandoc-text edited "reject"))
        (define before (pandoc-text base "accept"))
        (unless (equal? rej before) (problem! "rejecting the tracked change does not restore the original: ~a" (first-difference rej before))))
      ;; the same edit tracked and untracked read alike once accepted
      (when (pair-twin p)
        (define twin (hash-ref tracked-text (pair-twin p) #f))
        (when (and twin (not (equal? twin acc)))
          (problem! "accepting the tracked edit differs from the plain edit ~a: ~a" (pair-twin p) (first-difference acc twin))))
      ;; the same comments, by author and words
      (let ([mine (our-comments (pair-edited p))] [theirs (pandoc-comments edited)])
        (unless (equal? mine theirs) (problem! "comments differ: ours ~s, pandoc ~s" mine theirs)))
      (if (null? problems)
          (printf "  ok   pandoc: reads it; accept, reject and comments agree\n")
          (for ([x (in-list (reverse problems))]) (fail! "pandoc: ~a" x))))))

(unless keep-dir (delete-directory/files dir))
(printf "\n~a\n" (if (zero? failures) "all checks passed" (format "~a check(s) failed" failures)))
(exit (if (zero? failures) 0 1))
