#lang racket/base
;; A part as it is written (docs/REDESIGN.md §3.3): its manifest and its modules, read as data, compiled, and kept compiled.
;; Nothing of the part runs here. A part has no phase-1 code, so compiling it runs only its language's macros.
(require racket/file racket/list racket/match racket/path
         "data-reader.rkt" "definitions.rkt" "grant.rkt" "home.rkt" "libraries.rkt" (only-in "line-marks.rkt" mark-lines) "../part/identity.rkt" (only-in "../part/language.rkt") (only-in "../part/kernel.rkt"))
(provide (struct-out part-manifest) (struct-out exn:fail:rackmac:part) parse-part-manifest requests-of request?
         (struct-out part-source) read-part-source written-line
         part-libraries names-for-parts every-name-for-parts file-that-defines part-namespace compile-part compile-module declare-part! start-of kept-part keep-part! read-form compile-tried
         ordinary-part? ordinary-namespace start-of-ordinary)

;; ---- the manifest ---------------------------------------------------------------------------------

;; provides: services, as (service <name>). needs: requests (grant.rkt), as data. Nothing is granted here. main: the name of a module of the part.
;; copy-of: for the person's copy of a shipped part, whose id it has: the hash of the content it was copied from. Else #f.
;; changes: for one that is the shipped part but for some definitions: each as (file name hash), with the hash of the shipped definition that the person's is in place of. Else #f.
(struct part-manifest (id provides needs compartment main copy-of changes) #:transparent)
;; field: the manifest's field that is wrong, or 'file.
(struct exn:fail:rackmac:part exn:fail (field))
(define (bad field fmt . args)
  (raise (exn:fail:rackmac:part (format "part.rktd: ~a: ~a" field (apply format fmt args)) (current-continuation-marks) field)))

;; All that the part asks to be given. A copy asks to take the place of the part whose id it has.
(define (requests-of m)
  (append (if (part-manifest-copy-of m) (list (stand-in-request (part-manifest-id m))) '())
          (map provided->request (part-manifest-provides m)) (part-manifest-needs m)))

;; An owner goes by its part's id, and these are taken.
(define (part-id? v) (and (symbol? v) (not (memq v '(kernel person))) (regexp-match? #px"^[a-z0-9][a-z0-9-]*$" (symbol->string v))))
(define (module-name? v) (and (string? v) (regexp-match? #px"^[A-Za-z0-9][A-Za-z0-9_-]*[.]rkt$" v)))
;; Such as (documents titles) or (call (command open-document)).
(define (request? v) (known-request? v))

(define (parse-part-manifest datum)
  (define fields
    (match datum
      [(list 'part 1 (cons (? symbol? names) values) ...) (map cons names values)]
      [(list 'part (? exact-integer? version) _ ...) (bad 'file "it is written for version ~a, and this Rackmac reads version 1" version)]
      [_ (bad 'file "it is not (part 1 (field value ...) ...)")]))
  (for ([f (in-list fields)])
    (unless (memq (car f) '(id provides needs compartment main copy-of)) (bad (car f) "there is no such field")))
  (define twice (check-duplicates (map car fields)))
  (when twice (bad twice "it is given twice"))
  (define (one name ok? expected default)
    (match (assq name fields)
      [#f (default)]
      [(list _ (? ok? v)) v]
      [(cons _ vs) (bad name "expected ~a, got ~s" expected vs)]))
  (define (all-of name ok? what)
    (define all (cdr (or (assq name fields) '(none))))
    (for ([q (in-list all)] #:unless (ok? q)) (bad name "~s is not ~a" q what))
    all)
  (part-manifest (one 'id part-id? "small letters, digits and hyphens" (lambda () (bad 'id "it is missing")))
                 (all-of 'provides provided->request "a service, such as (service picker)")
                 (all-of 'needs request? "something that Rackmac can give a part")
                 (one 'compartment (lambda (v) (memq v '(language place process))) "language, place or process" (lambda () 'language))
                 (one 'main module-name? "the name of a file of the part, such as main.rkt" (lambda () "main.rkt"))
                 (one 'copy-of (lambda (v) (and (string? v) (regexp-match? #px"^[0-9a-f]{64}$" v))) "the SHA-256 of a part of Rackmac's own" (lambda () #f))
                 #f))

;; A manifest that has changes has no other field but its id, since the rest is the shipped part's. -> (cons id changes), or #f for another manifest.
(define (changes-in datum)
  (match datum
    [(list 'part 1 fields ...)
     #:when (and (andmap pair? fields) (assq 'changes fields))
     (define changes (cdr (assq 'changes fields)))
     (define id (match (assq 'id fields) [(list _ (? part-id? id)) id] [_ (bad 'id "it is missing")]))
     (unless (= 2 (length fields)) (bad 'changes "beside it stands only the id: the rest is as in Rackmac's own part"))
     (for ([c (in-list changes)])
       (match c
         [(list (? module-name?) (? symbol?) (? string?)) (void)]
         [_ (bad 'changes "~s is not (file name hash)" c)]))
     (cons id changes)]
    [_ #f]))

;; ---- its source -----------------------------------------------------------------------------------

;; modules: file name -> bytes. hash: SHA-256 of the manifest and the modules, in hex; approvals are for this content.
(struct part-source (manifest modules hash))

(define largest-module (* 1024 1024))
;; The size is asked first: read-bytes makes room for all it is allowed, and a megabyte for each small file costs collections.
(define (read-file path)
  (define size (file-size path))
  (when (> size largest-module) (bad 'file "~a is larger than ~a bytes" path largest-module))
  (define content (call-with-input-file path (lambda (in) (read-bytes size in))))
  (if (eof-object? content) #"" content))

;; path: a part's folder, or one module, which needs no manifest: it is a part named after its file that asks for nothing.
;; A part's modules are the .rkt files in its folder itself, not in folders below it.
(define (read-part-source path)
  (define-values (manifest-bytes manifest modules)
    (cond
      [(directory-exists? path)
       (define written (read-file (build-path path "part.rktd")))
       (define datum (with-handlers ([exn:fail? (lambda (e) (bad 'file "it cannot be read: ~a" (exn-message e)))])
                       (read-data (open-input-bytes written))))
       (define modules
         (for*/hash ([f (in-list (directory-list path))] [name (in-value (path->string f))] #:when (module-name? name))
           (values name (read-file (build-path path f)))))
       (define changed (changes-in datum))
       (cond [changed (define-values (manifest patched) (shipped-with-changes (car changed) (cdr changed) modules))
                      (values written manifest patched)]
             [else (values written (parse-part-manifest datum) modules)])]
      [else
       (define name (path->string (file-name-from-path path)))
       (unless (module-name? name) (bad 'file "~a is not a name for a part's module" name))
       (define id (string->symbol (string-downcase (path->string (path-replace-extension name #"")))))
       (values #"" (parse-part-manifest `(part 1 (id ,id) (main ,name))) (hash name (read-file path)))]))
  (unless (hash-has-key? modules (part-manifest-main manifest))
    (bad 'main "the part has no file ~a" (part-manifest-main manifest)))
  (part-source manifest modules (content-hash (cons (cons "part.rktd" manifest-bytes) (sort (hash->list modules) string<? #:key car)))))

;; The shipped part as it is now, with the person's definitions in place of its own. When a shipped one is no longer what the person changed, that is said, and nothing is
;; put together.
(define (shipped-with-changes id changes modules)
  (define h (current-home))
  (define folder (and h (build-path (home-shipped h) (symbol->string id))))
  (unless (and folder (directory-exists? folder)) (bad 'id "Rackmac has no part of its own that is named ~a" id))
  (define shipped (read-part-source folder))
  (define originals (part-source-modules shipped))
  (define patched
    (for/fold ([all originals]) ([its (in-list (group-by car changes))])
      (define file (caar its))
      (define (missing name) (bad 'changes "~a is not defined in both ~a and Rackmac's own part" name file))
      (define original (hash-ref originals file (lambda () (bad 'changes "Rackmac's part ~a has no file ~a any more" id file))))
      (define defined (module-definitions original))
      (for ([c (in-list its)])
        (define d (or (findf (lambda (d) (eq? (cadr c) (module-definition-name d))) defined) (missing (cadr c))))
        (unless (equal? (module-definition-hash d) (caddr c))
          (bad 'changes "Rackmac's own ~a in ~a is another than the one you changed. Choose Change This Definition there again, to see both" (cadr c) file)))
      (hash-set all file (with-definitions original (hash-ref modules file (lambda () (bad 'changes "your file ~a is missing" file))) (map cadr its) missing))))
  (values (struct-copy part-manifest (part-source-manifest shipped) [copy-of (part-source-hash shipped)] [changes changes]) patched))

;; A line of a module of the part's as it runs -> that line in the file as the person wrote it, or #f. They differ for a part that is the shipped one but for some definitions:
;; there only the lines of the person's own definitions are in the person's file.
(define (written-line path file line)
  (cond
    [(not (directory-exists? path)) line]
    [else
     (define source (read-part-source path))
     (define manifest (part-source-manifest source))
     (define runs (hash-ref (part-source-modules source) file #f))
     (cond
       [(not (part-manifest-changes manifest)) line]
       [(not (and runs (file-exists? (build-path path file)))) #f]
       [else
        (define own (read-file (build-path path file)))
        (define (line-at content position) (add1 (for/sum ([b (in-bytes content 0 position)]) (if (eqv? b 10) 1 0))))
        (define (holds? d) (<= (line-at runs (module-definition-from d)) line (line-at runs (module-definition-to d))))
        (define d (findf holds? (module-definitions runs)))
        (define its (and d (findf (lambda (o) (and (eq? (module-definition-name o) (module-definition-name d)) (equal? (module-definition-text o) (module-definition-text d))))
                                  (module-definitions own))))
        (and its (+ (line-at own (module-definition-from its)) (- line (line-at runs (module-definition-from d)))))])]))

;; Each piece goes in with its name and its length, so no two different parts read alike.
(define (content-hash files)
  (define out (open-output-bytes))
  (for ([f (in-list files)])
    (fprintf out "~s ~a\n" (car f) (bytes-length (cdr f)))
    (write-bytes (cdr f) out))
  (hex (sha256-bytes (get-output-bytes out))))
(define (hex bytes)
  (apply string-append (for/list ([b (in-bytes bytes)]) (string-append (if (< b 16) "0" "") (number->string b 16)))))

;; ---- compiling ------------------------------------------------------------------------------------

(define (own-module file)
  (resolved-module-path-name
   (module-path-index-resolve (module-path-index-join file (variable-reference->module-path-index (#%variable-reference))))))
(define language-name (own-module "../part/language.rkt"))
(define ours (variable-reference->empty-namespace (#%variable-reference)))

;; An empty namespace that has the part language, and the libraries it lists, from the running kernel: no part loads a
;; copy of its own. libraries: those the window's program offers it (part-libraries).
(define (part-namespace libraries)
  (define fresh (parameterize ([current-namespace ours]) (make-empty-namespace)))
  (namespace-attach-module ours language-name fresh)
  (attach-libraries! libraries fresh)
  fresh)
;; What this part may require of what the window's program offers, given these requests.
(define (part-libraries source requests) (offered-for (hash-values (part-source-modules source)) requests))

;; Library -> the names that a part can write once it requires that, without Racket's own. The language's stand under rackmac/part.
(define (names-for-parts)
  (define rackets
    (parameterize ([current-namespace ours])
      (for*/hasheq ([m (in-list '(racket/base racket/list racket/match racket/set))] [n (in-list (exported (resolved-module-path-name (resolve-library m))))])
        (values n #t))))
  (for/hasheq ([(library names) (in-hash (every-name-for-parts))])
    (values library (filter (lambda (n) (not (hash-ref rackets n #f))) names))))
;; The same with Racket's own.
(define (every-name-for-parts)
  (define kernels
    (parameterize ([current-namespace ours])
      (for/hasheq ([(name file) (in-hash kernels-libraries)]) (values name (exported (own-module file))))))
  (define (written? n) (not (or (eq? n '#%module-begin) (regexp-match? #rx"^struct:" (symbol->string n)))))
  (for*/hasheq ([all (in-list (list kernels (offered-names)))] [(library names) (in-hash all)])
    (values library (sort (filter written? names) symbol<?))))
(define kernels-libraries
  (hasheq 'rackmac/part "../part/language.rkt" 'rackmac/text "../part/text.rkt" 'rackmac/undo "../part/undo.rkt" 'rackmac/documents "../part/documents.rkt" 'rackmac/data "../part/data.rkt"))
;; Where the name of a library is defined, as (cons file name), since it can have another name there; or #f for one that is in no file. The library is one
;; that parts may require, or one of Racket's, which is loaded to be asked, though not run.
(define (file-that-defines library name)
  (cond [(hash-ref kernels-libraries library #f) => (lambda (file) (parameterize ([current-namespace ours]) (defined-in (own-module file) name)))]
        [(offered? library) (offered-file library name)]
        [else
         (with-handlers ([exn:fail? (lambda (_) #f)])
           (parameterize ([current-namespace ours])
             (dynamic-require library (void))
             (defined-in (resolved-module-path-name (resolve-library library)) name)))]))
(define (resolve-library m) ((current-module-name-resolver) m #f #f #t))

;; The forms after the first line, which must name the language. Every reader extension is off, so nothing of the file runs
;; while it is read (#851).
(define (read-forms name content)
  (define in (open-input-bytes content))
  (port-count-lines! in)
  (unless (equal? (read-line in 'any) "#lang rackmac/part")
    (error 'part "~a does not begin with the line #lang rackmac/part" name))
  (for/list ([form (in-port (lambda (in) (read-form name in)) in)]) form))
(define (read-form name in)
  (parameterize ([read-accept-reader #f] [read-accept-lang #f] [read-accept-compiled #f] [read-accept-graph #f]
                 [read-accept-infix-dot #f] [read-case-sensitive #t] [current-readtable #f])
    (read-syntax name in)))

;; The part's own modules that the forms require by name.
(define (own-requires forms)
  (for*/list ([form (in-list forms)]
              [parts (in-value (syntax->list form))]
              #:when (and parts (pair? parts) (eq? (syntax-e (car parts)) 'require))
              [spec (in-list (cdr parts))]
              #:when (string? (syntax-e spec)))
    (syntax-e spec)))

;; Declares each module in the namespace as it goes, since one that requires it is compiled against it. Gives the compiled
;; forms, each after those it requires. lines?: whether an error while it runs is to name its line (line-marks.rkt), which takes some time.
(define (compile-part source namespace #:lines? [lines? #f])
  (define modules (part-source-modules source))
  (define (add name above done)
    (cond
      [(assoc name done) done]
      [(member name above) (error 'part "~a requires itself, by way of ~a" name (car above))]
      [(not (hash-has-key? modules name)) (error 'part "~a requires ~a, which the part does not have" (car above) name)]
      [else
       (define forms (read-forms name (hash-ref modules name)))
       (define before (for/fold ([done done]) ([r (in-list (own-requires forms))]) (add r (cons name above) done)))
       (define form (compile-module name forms namespace #:lines? lines?))
       (declare-part! (list form) namespace)
       (cons (cons name form) before)]))
  (reverse (map cdr (add (part-manifest-main (part-source-manifest source)) '() '()))))

;; Under a weaker code inspector, so source that names an unsafe or protected operation is refused. The libraries the
;; expander loads for its macros are loaded under the kernel's own: Racket refuses them otherwise. language: only the tests
;; name another, to see what holds when the part language has a hole.
(define (compile-module name forms namespace #:lines? [lines? #f] #:language [language `(file ,(path->string language-name))])
  (define strong (current-code-inspector))
  (parameterize ([current-namespace namespace] [current-code-inspector (make-inspector strong)] [current-load/use-compiled (loading-under strong)])
    (define its (datum->syntax #f (list* #'module (string->symbol name) language forms)))
    (define plain (compile its))
    ;; What is expanded under the weaker inspector cannot be changed. So the same source, which has passed, is expanded again.
    (if lines? (parameterize ([current-code-inspector strong]) (compile (mark-lines (expand its) name name))) plain)))

;; An expression or a definition that is tried in a module of a part that is loaded (trying.rkt). It can name what the part language and that module have,
;; as the part's own code can. It is compiled under the kernel's own inspector, since what a contract lifts out of an expression becomes a
;; variable of the module that a weaker one may not name; it runs under the part's.
(define (compile-tried form namespace)
  (parameterize ([current-namespace namespace]) (compile (namespace-syntax-introduce form))))
(define (loading-under strong)
  (define load (current-load/use-compiled))
  (lambda (path expected) (parameterize ([current-code-inspector strong]) (load path expected))))

;; Declaring runs nothing of the part. It is done under the kernel's inspector: ordinary macros, such as `for`, expand to
;; unsafe operations, and what the source itself may name was checked when it was compiled.
(define (declare-part! forms namespace)
  (parameterize ([current-namespace namespace])
    (for ([form (in-list forms)]) (eval form))))

;; Runs the part's modules: only for a thunk that runs as the part.
(define (start-of source)
  (define main (string->symbol (part-manifest-main (part-source-manifest source))))
  (check-start main (dynamic-require `(quote ,main) 'start (lambda () #f))))
(define (check-start main start)
  (unless (and (procedure? start) (procedure-arity-includes? start 1))
    (error 'part "~a must provide start, a function of one argument, its grants" main))
  start)

;; ---- a part in ordinary Racket -------------------------------------------------------------------

;; With the grant (full) a part may be written in any language, and require any module. It is read, expanded and run as itself,
;; and is not kept compiled.
(define (ordinary-part? source)
  (define main (hash-ref (part-source-modules source) (part-manifest-main (part-source-manifest source))))
  (not (regexp-match? #rx#"^#lang rackmac/part[ \t\r]*(\n|$)" main)))

;; It has the running kernel's racket/base, and what a part can name of the kernel as 'rackmac/kernel. Another library is loaded
;; for this part alone, unless it came with one of these.
(define (ordinary-namespace libraries)
  (define fresh (part-namespace libraries))
  (namespace-attach-module ours kernel-name fresh)
  (parameterize ([current-namespace fresh]) (eval (kernel-alias)))
  fresh)
(define kernel-name (own-module "../part/kernel.rkt"))
(define (kernel-alias) (parameterize ([current-namespace ours]) (alias-module 'rackmac/kernel kernel-name)))

;; Runs the part's modules, which go by their files' names so that they find each other and others as any module does: only for a
;; thunk that runs as the part. What is run is what was read and approved, and not what the files, or compiled ones beside them,
;; say by now. path: the part's, as for read-part-source.
(define (start-of-ordinary source path #:lines? [lines? #f])
  (define modules (part-source-modules source))
  (define main (part-manifest-main (part-source-manifest source)))
  (define folder (if (directory-exists? path) (path->directory-path path) (path-only path)))
  (define load (current-load/use-compiled))
  (define (load-module file expected)
    (define-values (base name _dir?) (split-path file))
    (define in-part? (and (path? base) (equal? (path->directory-path base) folder)))
    (cond
      [(not in-part?) (load file expected)]
      [(and (pair? expected) (not (car expected))) (void)]   ; asks only for a submodule that is compiled already
      [else
       (define content (hash-ref modules (path->string name) (lambda () (error 'part "~a is not a module of the part" file))))
       (define in (open-input-bytes content))
       (port-count-lines! in)
       (define form
         (parameterize ([read-accept-reader #t] [read-accept-lang #t] [read-accept-compiled #f] [current-load-relative-directory folder])
           (read-syntax file in)))
       (define pieces (and (syntax? form) (syntax->list form)))
       (unless (and pieces (> (length pieces) 2) (eq? (syntax-e (car pieces)) 'module)) (error 'part "~a is not a module" file))
       (parameterize ([current-load-relative-directory folder])
         (define its (datum->syntax #f (cons #'module (cdr pieces)) form))
         (eval (if lines? (mark-lines (expand its) file (path->string name)) its)))]))
  (parameterize ([current-load/use-compiled load-module])
    (check-start main (dynamic-require (build-path folder main) 'start (lambda () #f)))))

;; ---- keeping compiled parts -----------------------------------------------------------------------

;; One file for each part, with the key on its first line. A kept form is trusted as the kernel's own code is, so the folder
;; must be one that no part can write. The language's path is in the key because it is in the compiled form, and so
;; are the libraries the part was given: without one of them the form would load a copy of it.
(define (key-of source libraries lines?)
  (string->bytes/utf-8
   (hex (sha256-bytes (string->bytes/utf-8 (format "~s" (list (part-source-hash source) lines? language-identity (path->string language-name) (library-identities libraries)
                                                              (version) (system-type 'vm) (system-library-subpath #f))))))))
;; A copy of a shipped part and that part are both loaded at a start, so each has its file.
(define (kept-file folder source)
  (define m (part-source-manifest source))
  (build-path folder (format "~a~a.zo" (part-manifest-id m) (if (part-manifest-copy-of m) ".copy" ""))))

;; The compiled forms kept for this very source, or #f.
(define (kept-part folder source libraries #:lines? [lines? #f])
  (define file (kept-file folder source))
  (with-handlers ([exn:fail? (lambda (_) #f)])   ; missing, or damaged: it is compiled again
    (call-with-input-file file
      (lambda (in)
        (and (equal? (read-bytes-line in) (key-of source libraries lines?))
             (parameterize ([read-accept-compiled #t]) (for/list ([form (in-port read in)]) form)))))))

;; Written beside its place and moved there, so that nobody reads half of one.
(define (keep-part! folder source libraries forms #:lines? [lines? #f])
  (define file (kept-file folder source))
  (define fresh (path-add-extension file (string->bytes/utf-8 (format ".~a" (current-inexact-milliseconds))) #"."))
  (make-directory* folder)   ; the first start on a machine has none yet
  (call-with-output-file fresh
    (lambda (out)
      (write-bytes (key-of source libraries lines?) out)
      (newline out)
      (for ([form (in-list forms)]) (write form out))))
  (rename-file-or-directory fresh file #t))
