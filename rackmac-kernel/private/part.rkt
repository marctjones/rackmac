#lang racket/base
;; A part as it is written (docs/REDESIGN.md §3.3): its manifest and its modules, read as data, compiled, and kept compiled.
;; Nothing of the part runs here. A part has no phase-1 code, so compiling it runs only its language's macros.
(require racket/file racket/list racket/match racket/path
         "data-reader.rkt" "grant.rkt" "home.rkt" "libraries.rkt" (only-in "line-begin.rkt" module-begin-with-lines tried-with-lines) (only-in "line-marks.rkt" mark-lines) "live.rkt" "part-forms.rkt" "space.rkt" "../part/identity.rkt" (only-in "../part/language.rkt") (only-in "../part/kernel.rkt"))
(provide (struct-out part-manifest) (struct-out exn:fail:rackmac:part) parse-part-manifest requests-of request?
         (struct-out part-source) read-part-source content->hash (struct-out patch) patches-of module-definitions
         part-libraries names-for-parts every-name-for-parts file-that-defines part-space shared-space compile-part compile-module declare-part! start-of kept-part keep-part! compile-tried
         ordinary-part? ordinary-space start-of-ordinary)

;; ---- the manifest ---------------------------------------------------------------------------------

;; provides: services, as (service <name>). needs: requests (grant.rkt), as data. Nothing is granted here. main: the name of a module of the part.
;; copy-of: for the person's copy of a shipped part, whose id it has: the hash of the content it was copied from. Else #f.
;; patches: when the person changed single definitions of the shipped part with that id, and has no other files of it; else none.
(struct part-manifest (id provides needs compartment main copy-of patches) #:transparent)
;; One definition of a shipped part that the person changed (docs/REDESIGN.md §3.10). file: the one that has theirs. module and name: which one it
;; takes the place of. replaces: the hash of what Rackmac's own said then.
(struct patch (file module name replaces) #:transparent)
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
    (unless (memq (car f) '(id provides needs compartment main copy-of patches)) (bad (car f) "there is no such field")))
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
  (define patches
    (for/list ([p (in-list (all-of 'patches patch-datum? "a changed definition, such as (\"main-pasted.rkt\" \"main.rkt\" pasted \"<hash>\")"))]) (apply patch p)))
  (when (pair? patches)
    (for ([name (in-list '(provides needs compartment main copy-of))] #:when (assq name fields))
      (bad name "a part of Rackmac's own with changed definitions has this from Rackmac's own")))
  (part-manifest (one 'id part-id? "small letters, digits and hyphens" (lambda () (bad 'id "it is missing")))
                 (all-of 'provides provided->request "a service, such as (service picker)")
                 (all-of 'needs request? "something that Rackmac can give a part")
                 (one 'compartment (lambda (v) (memq v '(language place process))) "language, place or process" (lambda () 'language))
                 (one 'main module-name? "the name of a file of the part, such as main.rkt" (lambda () "main.rkt"))
                 (one 'copy-of hash? "the SHA-256 of a part of Rackmac's own" (lambda () #f))
                 patches))
(define (hash? v) (and (string? v) (regexp-match? #px"^[0-9a-f]{64}$" v)))
(define (patch-datum? v) (match v [(list (? module-name?) (? module-name?) (? symbol?) (? hash?)) #t] [_ #f]))

;; ---- its source -----------------------------------------------------------------------------------

;; modules: file name -> bytes. hash: SHA-256 of the manifest and the modules, in hex; approvals are for this content.
;; new: of a shipped part with changed definitions, module -> name -> (cons file bytes); its modules are then the shipped ones as they are now. on: the hash
;; of those, or #f. files: ((name sha-256) ...) of what is in the person's folder, by name: whether something else than Rackmac changed one is told by it.
(struct part-source (manifest modules hash new on files))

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
       (define-values (written manifest) (read-manifest path))
       (values written
               manifest
               (for*/hash ([f (in-list (directory-list path))] [name (in-value (path->string f))] #:when (module-name? name))
                 (values name (read-file (build-path path f)))))]
      [else
       (define name (path->string (file-name-from-path path)))
       (unless (module-name? name) (bad 'file "~a is not a name for a part's module" name))
       (define id (string->symbol (string-downcase (path->string (path-replace-extension name #"")))))
       (values #"" (parse-part-manifest `(part 1 (id ,id) (main ,name))) (hash name (read-file path)))]))
  (define its-hash (content-hash (cons (cons "part.rktd" manifest-bytes) (sort (hash->list modules) string<? #:key car))))
  (define files (for/list ([f (in-list (sort (cons (cons "part.rktd" manifest-bytes) (hash->list modules)) string<? #:key car))]) (list (car f) (content->hash (cdr f)))))
  (cond
    [(pair? (part-manifest-patches manifest)) (patched manifest modules its-hash files)]
    [(hash-has-key? modules (part-manifest-main manifest)) (part-source manifest modules its-hash #hash() #f files)]
    [else (bad 'main "the part has no file ~a" (part-manifest-main manifest))]))
(define (read-manifest folder)
  (define written (read-file (build-path folder "part.rktd")))
  (define datum (with-handlers ([exn:fail? (lambda (e) (bad 'file "it cannot be read: ~a" (exn-message e)))])
                  (read-data (open-input-bytes written))))
  (values written (parse-part-manifest datum)))

;; ---- changed definitions --------------------------------------------------------------------------

;; Of the shipped part as it is now, with the person's definitions in place of its own: a copy of it, which takes its place. What the person allowed is
;; their files, and what the part asks for: so an update of the shipped part reaches this one, and is asked about only when it asks for more.
;; When it changed one of these definitions too, none is put in its place: the person has to see both.
(define (patched manifest files files-hash hashes)
  (define id (part-manifest-id manifest))
  (define folder (shipped-part-folder id))
  (unless folder (bad 'patches "~a is not a part of Rackmac's own" id))
  (define shipped (read-part-source folder))
  (when (ordinary-part? shipped) (bad 'patches "~a is not written in the language of parts" id))
  (define modules (part-source-modules shipped))
  (define new
    (for/fold ([new (hash)]) ([p (in-list (part-manifest-patches manifest))])
      (define-values (file module name) (values (patch-file p) (patch-module p) (patch-name p)))
      (define content (hash-ref files file (lambda () (bad 'patches "there is no file ~a" file))))
      (define now (definition-now modules p))
      (unless (equal? (and now (part-definition-hash now)) (patch-replaces p))
        (raise (exn:fail:rackmac:part (format (if now "Rackmac's own ~a, in ~a, has changed since you changed it. Rackmac's own is used until you have chosen one." "Rackmac's own part has no ~a in ~a any more, which you changed. Rackmac's own is used.") name module)
                                      (current-continuation-marks) 'patches)))
      (unless (memq name (map form-name (read-forms file content))) (error 'part "~a does not define ~a" file name))
      (when (hash-has-key? (hash-ref new module #hasheq()) name) (bad 'patches "~a is changed twice" name))
      (hash-update new module (lambda (its) (hash-set its name (cons file content))) (hasheq))))
  (define its (part-source-manifest shipped))
  (define whole (struct-copy part-manifest its [copy-of (part-source-hash shipped)] [patches (part-manifest-patches manifest)]))
  (part-source whole modules (content-hash (list (cons "patches" (string->bytes/utf-8 files-hash)) (cons "requests" (string->bytes/utf-8 (format "~s" (requests-of whole))))))
               new (part-source-hash shipped) hashes))
(define (content->hash content) (hex (sha256-bytes content)))
(define (shipped-part-folder id)
  (define h (current-home))
  (define folder (and h (build-path (home-shipped h) (symbol->string id))))
  (and folder (directory-exists? folder) folder))
(define (definition-now modules p)
  (define content (hash-ref modules (patch-module p) #f))
  (and content (findf (lambda (d) (eq? (part-definition-name d) (patch-name p))) (definitions-in-module (patch-module p) content))))

;; For the list of parts: the shipped part whose definitions a folder changes, and each with what Rackmac's own says now, a part-definition or #f. No
;; matter whether it can be loaded. #f for any other folder.
(define (patches-of folder)
  (define-values (_written manifest) (read-manifest folder))
  (define patches (part-manifest-patches manifest))
  (and (pair? patches)
       (let* ([shipped (shipped-part-folder (part-manifest-id manifest))]
              [modules (if shipped (part-source-modules (read-part-source shipped)) (hash))])
         (cons (part-manifest-id manifest) (for/list ([p (in-list patches)]) (cons p (definition-now modules p)))))))
;; The definitions in one module of a part.
(define (module-definitions file) (definitions-in-module (path->string (file-name-from-path file)) (read-file file)))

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

;; An empty space that has the part language, and the libraries it lists, from the running kernel: no part loads a
;; copy of its own. libraries: those the window's program offers it (part-libraries).
(define (part-space libraries) (space-with libraries kernels-modules))
;; own: name -> file, the kernel's modules that it can name.
(define (space-with libraries own)
  (define fresh (parameterize ([current-namespace ours]) (make-empty-namespace)))
  (define given (attach-libraries! libraries fresh))
  (for ([file (in-hash-values own)]) (namespace-attach-module ours (own-module file) fresh))
  (make-space fresh (for/fold ([names given]) ([(name file) (in-hash own)]) (hash-set names name (own-module file)))))
;; For a part of Rackmac's own that is compiled already: the running program's own namespace. A namespace for each part takes long to fill and much memory,
;; most of it for the macros of all that is attached, which only compiling needs (docs/OPTIMIZATION.md). The part names what it could name in one of its own, since the space
;; says what a name stands for. What its modules' variables hold is charged to the kernel then, and not to the part's limit. A module stays declared for as long as
;; the program runs, so this is for the first load of each part only: gives #f for a later one, and when a library is another program's.
(define (shared-space source libraries)
  (define manifest (part-source-manifest source))
  (define files (library-files libraries))
  (define (its-name file) (string->symbol (format "~a/~a" (part-manifest-id manifest) file)))
  (define (declared? name) (parameterize ([current-namespace ours]) (module-declared? name #f)))
  (and (andmap declared? (hash-values files))
       (not (declared? `(quote ,(its-name (part-manifest-main manifest)))))
       (make-space ours (for/fold ([names (for/fold ([names files]) ([(name file) (in-hash kernels-modules)]) (hash-set names name (own-module file)))])
                                  ([file (in-hash-keys (part-source-modules source))])
                          (hash-set names (string->symbol file) `(quote ,(its-name file)))))))
;; What this part may require of what the window's program offers, given these requests.
(define (part-libraries source requests)
  (offered-for (append (hash-values (part-source-modules source)) (for*/list ([its (in-hash-values (part-source-new source))] [new (in-hash-values its)]) (cdr new)))
               requests))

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
;; With what stands in the place of Racket's own (part/language.rkt).
(define kernels-modules (hash-set* kernels-libraries 'rackmac/match "../part/match.rkt" 'rackmac/set "../part/set.rkt"))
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

;; The part's own modules that the forms require by name.
(define (own-requires forms)
  (for*/list ([form (in-list forms)]
              [parts (in-value (syntax->list form))]
              #:when (and parts (pair? parts) (eq? (syntax-e (car parts)) 'require))
              [spec (in-list (cdr parts))]
              #:when (string? (syntax-e spec)))
    (syntax-e spec)))

;; Declares each module in the namespace as it goes, since one that requires it is compiled against it. Gives the compiled
;; forms, each after those it requires. live?: whether it is a part that is being written: its definitions can be changed while it runs (live.rkt), and an error
;; while it runs names its line (line-marks.rkt). Both take some time.
(define (compile-part source space #:live? [live? #f])
  (define modules (part-source-modules source))
  (define main (part-manifest-main (part-source-manifest source)))
  (define (add name above done)
    (cond
      [(assoc name done) done]
      [(member name above) (error 'part "~a requires itself, by way of ~a" name (car above))]
      [(not (hash-has-key? modules name)) (error 'part "~a requires ~a, which the part does not have" (car above) name)]
      [else
       (define new (for/hasheq ([(its-name file+content) (in-hash (hash-ref (part-source-new source) name (hasheq)))])
                     (values its-name (read-forms (car file+content) (cdr file+content)))))
       (define forms (replace-definitions (read-forms name (hash-ref modules name)) new))
       (define before (for/fold ([done done]) ([r (in-list (own-requires forms))]) (add r (cons name above) done)))
       (define form (compile-module name (if (equal? name main) (with-start forms) forms) space #:live? live?))
       (declare-part! (list form) space)
       (cons (cons name form) before)]))
  (reverse (map cdr (add main '() '()))))
;; A part's main module gives its start when it defines one, whether it says so or not.
(define (with-start forms)
  (if (memq 'start (map form-name forms)) (append forms (list (datum->syntax #f '(provide start)))) forms))

;; Under a weaker code inspector, so source that names an unsafe or protected operation is refused. The libraries the
;; expander loads for its macros are loaded under the kernel's own: Racket refuses them otherwise. language: only the tests
;; name another, to see what holds when the part language has a hole; it has to require line-begin.rkt too.
(define (compile-module name forms space #:live? [live? #f] #:language [language ''rackmac/part])
  (define strong (current-code-inspector))
  (define body (if live? (list (cons #'module-begin-with-lines (for/list ([f (in-list forms)]) (live-form name f)))) forms))
  (parameterize ([compile-enforce-module-constants (not live?)]
                 [current-code-inspector (make-inspector strong)] [current-load/use-compiled (loading-under strong)])
    (in-space space (lambda () (compile (datum->syntax #f (list* #'module (string->symbol name) language body)))))))

;; An expression or a definition that is tried in a module of a part that is loaded (trying.rkt). It can name what the part language and that module have,
;; as the part's own code can. It is compiled under the kernel's own inspector, since what a contract lifts out of an expression becomes a
;; variable of the module that a weaker one may not name; it runs under the part's.
(define (compile-tried form namespace)
  (parameterize ([current-namespace namespace] [compile-enforce-module-constants #f])
    (define its (namespace-syntax-introduce form))
    (compile (if (string? (syntax-source form)) (datum->syntax #f (list #'tried-with-lines its)) its))))
(define (loading-under strong)
  (define load (current-load/use-compiled))
  (lambda (path expected) (parameterize ([current-code-inspector strong]) (load path expected))))

;; Declaring runs nothing of the part. It is done under the kernel's inspector: ordinary macros, such as `for`, expand to
;; unsafe operations, and what the source itself may name was checked when it was compiled.
(define (declare-part! forms space)
  (in-space space (lambda ()
                    (for ([form (in-list forms)])
                      (parameterize ([current-module-declare-name (name-in space (module-compiled-name form))]) (eval form))))))

;; Runs the part's modules: only for a thunk that runs as the part.
(define (start-of source)
  (define main (string->symbol (part-manifest-main (part-source-manifest source))))
  (check-start main (run-for-start `(quote ,main))))
;; Its start, or #f. Asked for a name that a module does not have, Racket does not run the module.
(define (run-for-start module)
  (dynamic-require module #f)
  (dynamic-require module 'start (lambda () #f)))
;; One that has none has done all when its modules have run.
(define (check-start main start)
  (cond [(not start) void]
        [(and (procedure? start) (procedure-arity-includes? start 1)) start]
        [else (error 'part "~a: start must be a function of one argument, its grants" main)]))

;; ---- a part in ordinary Racket -------------------------------------------------------------------

;; With the grant (full) a part may be written in any language, and require any module. It is read, expanded and run as itself,
;; and is not kept compiled.
(define (ordinary-part? source)
  (define main (hash-ref (part-source-modules source) (part-manifest-main (part-source-manifest source))))
  (not (regexp-match? #rx#"^#lang rackmac/part[ \t\r]*(\n|$)" main)))

;; It has the running kernel's racket/base, and what a part can name of the kernel as 'rackmac/kernel. Another library is loaded
;; for this part alone, unless it came with one of these.
(define (ordinary-space libraries)
  (space-with libraries (hash-set kernels-modules 'rackmac/kernel "../part/kernel.rkt")))

;; Runs the part's modules, which go by their files' names so that they find each other and others as any module does: only for a
;; thunk that runs as the part. What is run is what was read and approved, and not what the files, or compiled ones beside them,
;; say by now. path: the part's, as for read-part-source.
(define (start-of-ordinary source path #:live? [live? #f])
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
         (eval (if live? (mark-lines (expand its) (lambda (source) (and (equal? source file) (path->string name)))) its)))]))
  (parameterize ([current-load/use-compiled load-module] [compile-enforce-module-constants (not live?)])
    (check-start main (run-for-start (build-path folder main)))))

;; ---- keeping compiled parts -----------------------------------------------------------------------

;; One file for each part, with the key on its first line. A kept form is trusted as the kernel's own code is, so the folder
;; must be one that no part can write. The libraries the part was given are in the key, since the form has their names. The form of a shipped part is
;; good wherever Rackmac is put; one that can be changed names the modules that make it so by their paths, which is why that is in the key.
(define (key-of source libraries live?)
  (string->bytes/utf-8
   (hex (sha256-bytes (string->bytes/utf-8 (format "~s" (list (part-source-hash source) (part-source-on source) (and live? (path->string language-name)) language-identity (library-identities libraries)
                                                              (version) (system-type 'vm) (system-library-subpath #f))))))))
;; A copy of a shipped part and that part are both loaded at a start, and a shipped part can be loaded so that it can be changed, so each has its file.
(define (kept-file folder source live?)
  (define m (part-source-manifest source))
  (build-path folder (format "~a~a.zo" (part-manifest-id m) (cond [(part-manifest-copy-of m) ".copy"] [live? ".live"] [else ""]))))

;; The compiled forms kept for this very source, or #f.
(define (kept-part folder source libraries #:live? [live? #f])
  (define file (kept-file folder source live?))
  (with-handlers ([exn:fail? (lambda (_) #f)])   ; missing, or damaged: it is compiled again
    (call-with-input-file file
      (lambda (in)
        (and (equal? (read-bytes-line in) (key-of source libraries live?))
             (parameterize ([read-accept-compiled #t]) (for/list ([form (in-port read in)]) form)))))))

;; Written beside its place and moved there, so that nobody reads half of one.
(define (keep-part! folder source libraries forms #:live? [live? #f])
  (define file (kept-file folder source live?))
  (define fresh (path-add-extension file (string->bytes/utf-8 (format ".~a" (current-inexact-milliseconds))) #"."))
  (make-directory* folder)   ; the first start on a machine has none yet
  (call-with-output-file fresh
    (lambda (out)
      (write-bytes (key-of source libraries live?) out)
      (newline out)
      (for ([form (in-list forms)]) (write form out))))
  (rename-file-or-directory fresh file #t))
