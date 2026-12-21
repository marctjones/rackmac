#lang racket/base
;; The startup smoke test (#286). With RACKMAC_SMOKE=1 the app starts exactly as usual -- file
;; arguments opened, the main window built, init.rkt and ext/*.rkt loaded -- but instead of
;; showing the window it checks what a double-clicked Rackmac.app needs at runtime, prints one
;; line per check and exits 0 (all passed) or 1. The window is never shown. This is how the
;; built app bundle is verified headless (tools/build-mac-app.rkt --smoke, CI), including on a
;; PATH without Racket or pandoc.
;;
;; Run it with a throwaway RACKMAC_HOME: Library's Getting Started check writes that note into the
;; Library (the first Library folder, else RACKMAC_HOME) exactly as the Get Started button does. Each feature's own
;; check is registered by the feature (smoke-registry.rkt; hardening item 11) and runs after the core's.
(require racket/class racket/list racket/string racket/file ffi/unsafe
         "command.rkt" "editor.rkt" "eval.rkt" "owner.rkt" "smoke-registry.rkt" "platform.rkt" (only-in "mode.rkt" mode-for-path) (only-in "ui/context-menu.rkt" build-popup-menu editor-menu-groups) (only-in "ui/controls/popup-pool.rkt" popup-closed!)
         (only-in "hook.rkt" failed-launch-handlers launch-points-passed)
         (only-in "buffer-caret.rkt" buffer-text) (only-in "pasteboard.rkt" current-pasteboard-reader) (only-in "buffer-api.rkt" insert-text) (only-in "document-view.rkt" buffer-document))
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
(define (wanted-builtin-names)                           ; RACKMAC_BUILTINS's choice, less their dependents
  (define w (builtins-wanted))
  (if (eq? w 'none)
      '()
      (filter (lambda (n) (not (or (and (pair? w) (member n (cdr w)))
                                   (assoc n (left-out-builtin-extensions)))))   ; F5: dependents go too
              (builtin-extension-names))))
(define (check-builtins)
  (define names (wanted-builtin-names))
  (define (unloaded) (filter (lambda (n) (zero? (registered (builtin n)))) names))
  (with-handlers ([exn:fail? (lambda (e) (list "builtins" #f (exn-message e)))])
    (define missing (unloaded))
    (cond
      [(pair? missing) (list "builtins" #f (format "~a did not load: ~a" (car missing) (last-activity)))]
      [(pair? (builtins-wanted))                                ; F5, some left out: each wanted one loaded, nothing more
       (list "builtins" #t (format "loaded: ~a (RACKMAC_BUILTINS=~a)" (string-join (map extension-name (loaded-extensions)) ", ")
                                   (getenv "RACKMAC_BUILTINS")))]
      [else
       ;; Each feature's own working check is its smoke-registry check (Matters', Tags', ...; hardening item 11)
       (define counts (string-join (for/list ([n names]) (format "~a (~a registered)" n (registered (builtin n)))) ", "))
       (for ([n (in-list names)]) (reload-extension! n))   ; a real reload of each (#407), not load-init!
       (define again (unloaded))
       (if (pair? again)
           (list "builtins" #f (format "after a reload ~a registered nothing: ~a" (car again) (last-activity)))
           (list "builtins" #t (format "~a; a reload loaded each again" counts)))])))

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

;; Rule 2, one instance (fast-path §2): a built-in requires core modules that are not doors (the internal tier, rule 1),
;; by collection path; what it gets is the app's own instance. The probe loads as a built-in would (#:builtin? #t): a
;; third-party extension is refused these (check-tiers). pasteboard.rkt is outside the four doors' closure, so it is attached
;; on first use (eval.rkt's extension-resolver) and not with the doors; command.rkt is a registry the extension
;; writes and the app reads back. Inside Rackmac.app the names are embedded ones, a different path through eval.rkt.
(define (check-instances)
  (define dir (make-temporary-directory "rackmac-instances~a"))
  (define file (build-path dir "smoke-instances.rkt"))
  (display-to-file (string-append "#lang racket/base\n(require rackmac/pasteboard rackmac/command)\n"
                                  "(provide reader)\n(define reader current-pasteboard-reader)\n"
                                  "(define-command (smoke-instance-probe) #:menu #f (void))\n")
                   file)
  (define ext (load-extension! file #:builtin? #t))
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

;; Rule 1's tiers (A6, decisions §15): a third-party extension that requires an internal core module is refused, and
;; the refusal names the module. Run with the boundary check, last: the refusal is logged as a failure.
(define tiers-message "a third-party extension may not require rackmac/pasteboard")
(define (check-tiers)
  (define dir (make-temporary-directory "rackmac-tiers~a"))
  (define file (build-path dir "smoke-tiers.rkt"))
  (display-to-file "#lang racket/base\n(require rackmac/pasteboard)\n" file)
  (define ext (load-extension! file))
  (define why (last-activity))
  (when ext (unload-extension! ext))
  (delete-directory/files dir #:must-exist? #f)
  (cond [ext (list "tiers" #f "a third-party extension requiring rackmac/pasteboard loaded")]
        [(regexp-match? (regexp-quote tiers-message) why)
         (list "tiers" #t "a third-party extension requiring an internal module is refused")]
        [else (list "tiers" #f (format "refused for another reason: ~a" why))]))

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

;; The checks features registered (smoke-registry.rkt): smoke.rkt is private, so a feature that has something a
;; bundled app needs at runtime adds its check there. Export's pandoc.rkt adds "pandoc" (by absolute path: a
;; double-clicked app has no shell PATH). When Export is wanted and its check is missing, that fails: a bundle
;; where Export did not load must not pass with one line fewer. With export left out (RACKMAC_BUILTINS=-export,
;; or none), no pandoc line is expected.
(define (check-registered)
  (define want-export? (and (member "export" (wanted-builtin-names)) #t))
  (append (run-registered-smoke-checks)
          (if (and want-export? (not (smoke-check-registered? "pandoc")))
              (list (list "pandoc" #f "no pandoc check registered: the export extension did not load"))
              '())))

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

;; Windows handles stay flat (#286's smoke, run in CI's windows job). Windows gives a process at most 10,000 USER and
;; 10,000 GDI handles; racket/gui never frees a native menu it removes, so a bar rebuilt per change once leaked until a
;; reload of every built-in crashed the app. The bar is now updated in place (frame.rkt, menu-model.rkt). Counted after
;; startup, after the reload of each built-in (check-builtins), and around 100 tab switches, each with its right-click
;; menu (popups are used again, #725): the switches must add none, and the reload only a few. Elsewhere there is no such limit and no line is printed.
(define (gui-handle-counts)                  ; (cons gdi user), or #f off Windows
  (and (eq? (system-type) 'windows)
       (let ([process ((get-ffi-obj "GetCurrentProcess" (ffi-lib "kernel32") (_fun -> _pointer)))]
             [resources (get-ffi-obj "GetGuiResources" (ffi-lib "user32") (_fun _pointer _uint32 -> _uint32))])
         (cons (resources process 0) (resources process 1)))))
(define switch-slack 8)      ; a cache or two may fill on the first switches; a leak grows with every one
(define reload-slack 100)    ; the old leak added thousands
(define (check-handles at-start after-reload)
  ;; tabs of different kinds, so the menus and the toolbar change with each switch: whatever Language opens a .md
  ;; (none with the built-ins left out), and plain text
  (define kinds (remove-duplicates (filter values (list (mode-for-path "handles.md") 'text-mode))))
  (define tabs (for/list ([k (in-list kinds)] [i (in-naturals)])
                 (new-buffer! (format "handles-~a" i) #:mode k)))
  (define (switch!)                          ; each tab, and its right-click menu built and closed as the GUI does
    (for ([b (in-list tabs)])
      (set-current-buffer! b)
      (popup-closed! (build-popup-menu (editor-menu-groups (send b get-mode))))))
  (switch!)                                  ; warm up
  (define before (gui-handle-counts))
  (for ([_ (in-range 100)]) (switch!))
  (define after (gui-handle-counts))
  (for ([b (in-list tabs)]) (kill-buffer! b))
  (define (grew a b) (cons (- (car b) (car a)) (- (cdr b) (cdr a))))
  (define switches (grew before after))
  (define reload (grew at-start after-reload))
  (define ok? (and (<= (car switches) switch-slack) (<= (cdr switches) switch-slack)
                   (<= (car reload) reload-slack) (<= (cdr reload) reload-slack)))
  (list "handles" ok?
        (format "GDI/USER after startup ~a/~a, after the reload ~a/~a, 100 tab switches added ~a/~a"
                (car at-start) (cdr at-start) (car after-reload) (cdr after-reload) (car switches) (cdr switches))))

;; What each RACKMAC_BUILTINS mode checks: "none" skips everything a built-in or a command provides (F4).
;; No launch function raised: not at launch, and not in the re-runs the built-ins' reload above makes (hook.rkt runs a
;; reloaded extension's functions for the points already passed). A launch function that raises fails the smoke as a
;; built-in that did not load does. Run last, so every reload's re-runs are in.
(define (check-launch-handlers)
  (define failed (failed-launch-handlers))
  (if (null? failed)
      (list "launch-handlers" #t (format "none raised (points passed: ~a)"
                                        (string-join (map symbol->string (launch-points-passed)) ", ")))
      (list "launch-handlers" #f (string-join (for/list ([f (in-list failed)]) (format "~a on ~a: ~a" (first f) (second f) (third f)))
                                              "; "))))

(define (smoke-checks frame files)
  (define none? (eq? (builtins-wanted) 'none))
  (define at-start (gui-handle-counts))
  (define first-checks (list (check-window frame) (check-files files) (check-init) (check-extensions)))
  (define builtin-checks (if none? '() (list (check-builtins) (check-folder-builtin))))
  (define after-reload (gui-handle-counts))
  (append
   first-checks
   builtin-checks
   (if at-start (list (check-handles at-start after-reload)) '())
   (check-registered)
   (list (check-core-alone) (check-instances) (check-tiers) (check-boundary) (check-launch-handlers))))

;; Prints the report to `out` and returns #t when every check passed.
(define (run-smoke! frame files [out (current-output-port)])
  (define results (smoke-checks frame files))
  (for ([r (in-list results)])
    (fprintf out "smoke: ~a ~a ~a\n" (first r) (if (second r) "ok" "FAIL") (third r)))
  (define ok? (andmap second results))
  (fprintf out "~a\n" (if ok? "ok" "FAIL"))
  (flush-output out)
  ok?)
