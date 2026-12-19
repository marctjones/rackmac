#lang racket/base
;; The startup smoke test (#286). With RACKMAC_SMOKE=1 the app starts exactly as usual -- file
;; arguments opened, the main window built, init.rkt and ext/*.rkt loaded -- but instead of
;; showing the window it checks what a double-clicked Rackmac.app needs at runtime, prints one
;; line per check and exits 0 (all passed) or 1. The window is never shown. This is how the
;; built app bundle is verified headless (tools/build-mac-app.rkt --smoke, CI), including on a
;; PATH without Racket or pandoc.
;;
;; Run it with a throwaway RACKMAC_HOME: the Getting Started check writes that note into the
;; Library (the first Library folder, else RACKMAC_HOME) exactly as the Get Started button does.
(require racket/class racket/list racket/string racket/file
         "command.rkt" "editor.rkt" "eval.rkt" "owner.rkt" "pandoc.rkt" "platform.rkt"
         "markdown-lib.rkt" (only-in "buffer-caret.rkt" buffer-text) (only-in "pasteboard.rkt" current-pasteboard-reader) (only-in "buffer-api.rkt" insert-text) (only-in "document-view.rkt" buffer-document)
         (only-in "panel.rkt" find-panel panel-view view-rows) (only-in "panels.rkt" panel-shown?))
(provide smoke-requested? smoke-checks run-smoke!)

(define (smoke-requested?) (and (getenv "RACKMAC_SMOKE") #t))

;; Each check is (list name ok? detail).

;; init.rkt was loaded, and the commands it defined landed in THIS app's registry: they are
;; counted through the running core's current-extension, so a second copy of rackmac/api (the
;; failure an embedded app risks) would count none.
(define (check-init)
  (define init (init-file-path))
  (define ext (findf (lambda (e) (equal? (extension-path e) init)) (loaded-extensions)))
  (define n (if ext (hash-ref (extension-counts ext) 'command 0) 0))
  (cond [(not (file-exists? init)) (list "init" #f (format "no init file at ~a" init))]
        [(not ext) (list "init" #f (format "~a did not load: ~a" init (last-activity)))]
        [(zero? n) (list "init" #f "init.rkt loaded but registered no command in the running app")]
        [else (list "init" #t (format "~a loaded, ~a command~a registered" init n (if (= n 1) "" "s")))]))

;; Every ext/*.rkt loaded too (these may register only hooks or keys, so no command count).
(define (check-extensions)
  (define dir (build-path (config-dir) "ext"))
  (define files (if (directory-exists? dir)
                    (filter (lambda (p) (regexp-match? #rx"[.]rkt$" (path->string p)))
                            (directory-list dir #:build? #t))
                    '()))
  (define loaded (map extension-path (loaded-extensions)))
  (define failed (filter (lambda (f) (not (member f loaded))) files))
  (cond [(pair? failed) (list "extensions" #f (format "~a did not load: ~a" (car failed) (last-activity)))]
        [else (list "extensions" #t (format "~a ext/ file~a loaded" (length files)
                                            (if (= 1 (length files)) "" "s")))]))

;; Why the file failed: load-extension! logs "<file> failed: <error>", possibly over many lines.
(define (last-activity)
  (define text (buffer-text (messages-buffer)))   ; Activity is an engine page (G2)
  (define starts (regexp-match-positions* #rx"(?m:^[^\n]* failed: )" text))
  (string-join (string-split (if (null? starts) text (substring text (car (last starts)))) "\n")
               " | "))

;; The built-in extensions (rackmac/ext: Matters, Tags) loaded, registered something, and did so
;; in THIS app: Matters' Show Matters is in the running command registry and runs (it opens the
;; Matters panel), and Tags' panel is in the running panel registry and lists its rows. A built-in
;; given a second copy of rackmac/api would pass the first test and fail these. Then a reload
;; (load-init!) must load each again: an instance kept from before would run nothing and register
;; nothing. Inside Rackmac.app the
;; built-ins are embedded modules, not files, so this is where a bundle that cannot load them
;; shows (PLATFORM-DESIGN §9.2 M9).
(define (builtin name)
  (findf (lambda (e) (equal? (extension-name e) name)) (loaded-extensions)))
(define (registered e) (if e (for/sum ([n (in-hash-values (extension-counts e))]) n) 0))
(define (check-builtins)
  (define names (let ([w (builtins-wanted)])
                  (filter (lambda (n) (not (or (and (pair? w) (member n (cdr w)))
                                               (assoc n (left-out-builtin-extensions)))))   ; F5: dependents go too
                          (builtin-extension-names))))
  (define (unloaded) (filter (lambda (n) (zero? (registered (builtin n)))) names))
  (with-handlers ([exn:fail? (lambda (e) (list "builtins" #f (exn-message e)))])
    (define missing (unloaded))
    (cond
      [(pair? missing) (list "builtins" #f (format "~a did not load: ~a" (car missing) (last-activity)))]
      [(and (builtin "matters") (not (find-command 'show-matters))) (list "builtins" #f "Show Matters is not in the app's commands")]
      [(and (builtin "tags") (not (find-panel 'tags))) (list "builtins" #f "the Tags panel is not in the app's panels")]
      [(not (and (builtin "matters") (builtin "tags")))       ; F5, one left out: each wanted one loaded, nothing more
       (list "builtins" #t (format "loaded: ~a (RACKMAC_BUILTINS=~a)" (string-join (map extension-name (loaded-extensions)) ", ")
                                   (getenv "RACKMAC_BUILTINS")))]
      [else
       (define counts (string-join (for/list ([n names]) (format "~a (~a registered)" n (registered (builtin n)))) ", "))
       (run-command 'show-matters)
       (define shown? (panel-shown? 'matters))
       (when shown? (run-command 'hide-matters))
       (define rows ((view-rows (panel-view (find-panel 'tags)))))
       (for ([n (in-list names)]) (reload-extension! n))   ; a real reload of each (#407), not load-init!
       (define again (unloaded))
       (cond
         [(not shown?) (list "builtins" #f "Show Matters ran but the Matters panel is not shown")]
         [(not (list? rows)) (list "builtins" #f "the Tags panel's rows are not a list")]
         [(pair? again) (list "builtins" #f (format "after a reload ~a registered nothing: ~a" (car again) (last-activity)))]
         [(not (find-command 'show-matters)) (list "builtins" #f "after a reload Show Matters is gone")]
         [else (list "builtins" #t (format "~a; Show Matters ran, Tags listed ~a row~a, a reload loaded both again"
                                           counts (length rows) (if (= 1 (length rows)) "" "s")))])])))

;; The API boundary holds here as in a checkout: an extension that requires a private core module
;; is refused, with the checkout's message. Inside Rackmac.app there are no core files to compare
;; with, only embedded module names (eval.rkt). Run last: the refusal is logged as a failure,
;; and last-activity reports the newest one.
;; Rule 1 (fast-path §2): every core module is public except the private list; app.rkt is on it.
(define boundary-message "extensions may not require app.rkt: it is private to the app")
(define (check-boundary)
  (define dir (make-temporary-directory "rackmac-boundary~a"))
  (define file (build-path dir "smoke-boundary.rkt"))
  (display-to-file "#lang racket/base\n(require rackmac/app)\n" file)
  (define ext (load-extension! file))
  (define why (last-activity))
  (delete-directory/files dir #:must-exist? #f)
  (cond [ext (list "boundary" #f "an extension requiring rackmac/app loaded")]
        [(regexp-match? (regexp-quote boundary-message) why)
         (list "boundary" #t "an extension requiring rackmac/app is refused")]
        [else (list "boundary" #f (format "refused for another reason: ~a" why))]))

;; Rule 2, one instance (fast-path §2): a person's extension requires core modules that are not doors, by collection
;; path; what it gets is the app's own instance. pasteboard.rkt is outside the four doors' closure, so it is attached
;; on first use (eval.rkt's extension-resolver) and not with the doors; command.rkt is a registry the extension
;; writes and the app reads back. Inside Rackmac.app the names are embedded ones, a different path through eval.rkt.
(define (check-instances)
  (define dir (make-temporary-directory "rackmac-instances~a"))
  (define file (build-path dir "smoke-instances.rkt"))
  (display-to-file (string-append "#lang racket/base\n(require rackmac/pasteboard rackmac/command)\n"
                                  "(provide reader)\n(define reader current-pasteboard-reader)\n"
                                  "(define-command (smoke-instance-probe) #:menu #f (void))\n")
                   file)
  (define ext (load-extension! file))
  (define result
    (cond [(not ext) (list "instances" #f (format "the probe did not load: ~a" (last-activity)))]
          [(not (eq? (extension-ref ext 'reader) current-pasteboard-reader))
           (list "instances" #f "the extension got a second instance of pasteboard.rkt")]
          [(not (find-command 'smoke-instance-probe))
           (list "instances" #f "a command the extension registered through command.rkt is not in the app's")]
          [else (list "instances" #t "pasteboard.rkt and command.rkt are the app's own instances in an extension")]))
  (when ext (unload-extension! ext))
  (delete-directory/files dir #:must-exist? #f)
  result)

;; Every folder built-in (rackmac/ext/<name>/, several modules) loaded and registered something: inside Rackmac.app
;; its modules are embedded ones, reached by eval.rkt's import walk (GATE's risk 1, proved with a drawn two-module
;; probe; text-tools is the first real one).
(define (check-folder-builtin)
  (define folders (filter (lambda (n) (let ([e (builtin n)])
                                        (and e (regexp-match? #rx"main[.]rkt$" (path->string (extension-path e))))))
                          (builtin-extension-names)))
  (define bad (filter (lambda (n) (zero? (registered (builtin n)))) folders))
  (cond [(pair? bad) (list "folder-builtin" #f (format "~a did not load: ~a" (car bad) (last-activity)))]
        [else (list "folder-builtin" #t (format "~a folder built-in~a loaded~a" (length folders)
                                                (if (= 1 (length folders)) "" "s")
                                                (if (null? folders) "" (string-append ": " (string-join folders ", ")))))]))

;; THROWAWAY (GATE part 2, step 1): rule 4's success path with ext/rule4-a (api.rkt, not imported by its main.rkt)
;; and ext/rule4-b (requires it). Deleted with the pair.
(define (check-rule4)
  (define w (builtins-wanted))
  (define (names l) (map extension-name l))
  (with-handlers ([exn:fail? (lambda (e) (list "rule4" #f (exn-message e)))])
    (cond
      [(and (pair? w) (member "rule4-a" (cdr w)))
       (cond [(builtin "rule4-b") (list "rule4" #f "rule4-b loaded with rule4-a left out")]
             [(assoc "rule4-b" (failed-builtin-extensions)) (list "rule4" #f "rule4-b recorded as failed, not left out")]
             [else (list "rule4" #t "rule4-a left out, and rule4-b with it (not recorded as failed)")])]
      [(not (and (builtin "rule4-a") (builtin "rule4-b")))
       (list "rule4" #f (format "the pair did not load: ~a" (last-activity)))]
      [else
       (define a (builtin "rule4-a"))
       (define deps (names (extension-dependents a)))
       (define a-commands (hash-ref (extension-counts a) 'command 0))
       (define token (extension-ref "rule4-b" 'token))
       (define again (names (reload-extension! "rule4-a")))
       (define token2 (extension-ref "rule4-b" 'token))
       (unload-extension/dependents! (builtin "rule4-a"))
       (define alone (load-builtin-extensions! #:only '("rule4-b")))
       (define refusal (assoc "rule4-b" (failed-builtin-extensions)))
       (define back (names (load-builtin-extensions! #:only '("rule4-a" "rule4-b"))))
       (cond
         [(not (equal? deps '("rule4-b"))) (list "rule4" #f (format "rule4-a's dependents: ~s" deps))]
         [(not (= a-commands 2)) (list "rule4" #f (format "rule4-a registered ~a commands, not 2 (api.rkt's is its)" a-commands))]
         [(not (equal? again '("rule4-a" "rule4-b"))) (list "rule4" #f (format "reload-extension! gave ~s" again))]
         [(eq? token token2) (list "rule4" #f "after the reload rule4-b still holds the old api.rkt instance")]
         [(pair? alone) (list "rule4" #f "rule4-b loaded without rule4-a")]
         [(not (and refusal (regexp-match? #rx"needs the extension rule4-a" (cadr refusal))))
          (list "rule4" #f (format "rule4-b alone was not refused for rule4-a: ~s" refusal))]
         [(not (equal? back '("rule4-a" "rule4-b"))) (list "rule4" #f (format "loading the pair again gave ~s" back))]
         [else (list "rule4" #t "rule4-b loaded on rule4-a's api.rkt (a's instance), was refused alone, came back with a reload of rule4-a")])])))

;; pandoc by absolute path (a double-clicked app has no shell PATH).
(define (check-pandoc)
  (define s (pandoc-status))
  (case (car s)
    [(ok) (list "pandoc" (absolute-path? (cadr s))
                (format "~a (version ~a)" (cadr s) (string-join (map number->string (caddr s)) ".")))]
    [(too-old) (list "pandoc" #f (format "~a is too old" (cadr s)))]
    [else (list "pandoc" #f "not found")]))

;; The Markdown library is present and parses.
(define (check-markdown)
  (define ok? (with-handlers ([exn:fail? (lambda (e) #f)])
                (define d (parse-document "# Heading\n\nSome *text*.\n"))
                (and (= 2 (length (document-blocks d))) (pair? (style-runs d)))))
  (list "markdown" (and ok? #t) (if ok? "rackmac-markdown parsed a note" "rackmac-markdown failed to parse")))

;; The bundled Getting Started note opens (its text lives in the app, not in a file beside it).
(define (check-getting-started)
  (with-handlers ([exn:fail? (lambda (e) (list "getting-started" #f (exn-message e)))])
    (run-command 'open-getting-started)
    (define b (current-buffer))
    (define ok? (string-prefix? (buffer-text b) "# Getting Started with Rackmac"))
    (list "getting-started" ok? (format "~a" (send b get-path)))))

;; Every file named on the command line is open.
(define (check-files files)
  (define missing (for/list ([f (in-list files)]
                             #:unless (find-buffer-by-path (simplify-path (path->complete-path f))))
                    f))
  (list "files" (null? missing)
        (if (null? missing) (format "~a opened" (length files)) (format "not open: ~a" missing))))

;; The window was built and is still hidden.
(define (check-window frame)
  (define hidden? (not (send frame is-shown?)))
  (list "window" hidden? (if hidden? "built, not shown" "shown")))

;; F4, the core alone (fast-path §1): with RACKMAC_BUILTINS=none a .txt opens and text is inserted, undone and saved
;; through the buffer API, running no command (the commands move to ext/base/). Run in every mode.
(define (check-core-alone)
  (define dir (make-temporary-directory "rackmac-core~a"))
  (define file (build-path dir "core.txt"))
  (display-to-file "one\n" file)
  (with-handlers ([exn:fail? (lambda (e) (delete-directory/files dir #:must-exist? #f)
                               (list "core-alone" #f (exn-message e)))])
    (define b (open-file! file))
    (define doc (or (buffer-document b) b))
    (insert-text "two " b)
    (define inserted (buffer-text b))
    (send doc undo)
    (define undone (buffer-text b))
    (insert-text "three " b)
    (send b save-to! file)
    (define saved (file->string file))
    (delete-directory/files dir #:must-exist? #f)
    (define ok? (and (regexp-match? #rx"two" inserted) (not (regexp-match? #rx"two" undone))
                     (regexp-match? #rx"three" saved) (regexp-match? #rx"one" saved)))
    (list "core-alone" ok?
          (if ok? "a .txt opened, took an insert, an undo and a save through the buffer API"
              (format "inserted ~s, undone ~s, saved ~s" inserted undone saved)))))

;; What each RACKMAC_BUILTINS mode checks: "none" skips everything a built-in or a command provides (F4).
(define (smoke-checks frame files)
  (define none? (eq? (builtins-wanted) 'none))
  (append
   (list (check-window frame) (check-files files) (check-init) (check-extensions)
         (check-pandoc) (check-markdown))
   (if none? '() (list (check-getting-started) (check-builtins) (check-folder-builtin) (check-rule4)))
   (list (check-core-alone) (check-instances) (check-boundary))))

;; Prints the report to `out` and returns #t when every check passed.
(define (run-smoke! frame files [out (current-output-port)])
  (define results (smoke-checks frame files))
  (for ([r (in-list results)])
    (fprintf out "smoke: ~a ~a ~a\n" (first r) (if (second r) "ok" "FAIL") (third r)))
  (define ok? (andmap second results))
  (fprintf out "~a\n" (if ok? "ok" "FAIL"))
  (flush-output out)
  ok?)
