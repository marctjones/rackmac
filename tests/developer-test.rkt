#lang racket/base
;; Developer Tools (rackmac/ext/developer.rkt): off by default, New Extension writes a file that loads and
;; works, and saving an extension file reloads it. Loaded through the loader (rule 6: no extension module
;; is required here); the config folder is isolated-home's throwaway one.
(require "no-front.rkt")   ; first: GUI tests must never take keyboard focus
(require "isolated-home.rkt")   ; second: before any ../rackmac module reads a setting
(require rackunit racket/file racket/list racket/runtime-path racket/string
         "with-builtin-extensions.rkt"
         "../rackmac/command.rkt" "../rackmac/editor.rkt"
         (only-in "../rackmac/api.rkt" buffer-path set-buffer-text!)
         (only-in "../rackmac/settings.rkt" setting-set! setting-ref))

(define-runtime-path dev-file "../rackmac/ext/developer.rkt")
;; `#lang rackmac` in the new file resolves from this checkout, installed or not (as ext-loader-test does).
(define-runtime-path root "..")
(current-library-collection-paths (cons root (current-library-collection-paths)))
(define ext-dir (build-path isolated-home "ext"))

(define (usable? name) (command-enabled? (find-command name)))

(with-builtin-extensions '(base developer)
  (define (dev name) (extension-ref 'developer name))

  (test-case "names become file names"
    (check-equal? ((dev 'extension-slug) "Word Count Goal!") "word-count-goal")
    (check-equal? ((dev 'extension-slug) "  Matter Clock  ") "matter-clock")
    (check-false ((dev 'extension-slug) "!!!")))

  (test-case "off by default: the Develop commands are not usable, Turn On is"
    (check-false (setting-ref 'developer-tools))
    (check-false (usable? 'new-extension))
    (check-false (usable? 'develop-reload-extensions))
    (check-true (usable? 'turn-on-developer-tools)))

  (test-case "Turn On makes them usable; Turn Off hides them again"
    (run-command 'turn-on-developer-tools)
    (check-true (usable? 'new-extension))
    (check-false (usable? 'turn-on-developer-tools))
    (run-command 'turn-off-developer-tools)
    (check-false (usable? 'new-extension))
    (run-command 'turn-on-developer-tools))

  (test-case "New Extension writes a working extension, loads it and opens it"
    (call-with-answers '("Matter Clock") (lambda () (run-command 'new-extension)))
    (define p (build-path ext-dir "matter-clock.rkt"))
    (check-true (file-exists? p))
    (check-true (string-prefix? (file->string p) "#lang rackmac\n"))
    (check-not-false (find-command 'matter-clock-say-hello) "the example command is registered")
    (check-equal? (setting-ref 'matter-clock-greeting) "Hello from Matter Clock")
    (check-equal? (path->string (buffer-path (current-buffer))) (path->string p)))

  (test-case "a name with no letters makes nothing"
    (define before (directory-list ext-dir))
    (call-with-answers '("!!!") (lambda () (run-command 'new-extension)))
    (check-equal? (directory-list ext-dir) before))

  (test-case "saving the extension file reloads it: an edit is live at once"
    (define b (current-buffer))
    (define old (buffer-string b))
    (define new (string-replace old "Say Hello\"" "Say Hi\""))
    (check-not-equal? new old)
    (set-buffer-text! new b)
    (run-command 'save)
    (check-equal? (command-title (find-command 'matter-clock-say-hello)) "Matter Clock: Say Hi"))

  (test-case "with reload on save off, saving leaves the old registrations"
    (setting-set! 'reload-extensions-on-save #f)
    (define b (current-buffer))
    (set-buffer-text! (string-replace (buffer-string b) "Say Hi\"" "Say Hey\"") b)
    (run-command 'save)
    (check-equal? (command-title (find-command 'matter-clock-say-hello)) "Matter Clock: Say Hi")
    (setting-set! 'reload-extensions-on-save #t))

  (test-case "only the loader's own files count as extension files"
    (define is? (dev 'extension-file?))
    (check-true (is? (build-path ext-dir "matter-clock.rkt")))
    (check-true (is? (build-path isolated-home "init.rkt")))
    (check-false (is? (build-path isolated-home "settings.rkt")))
    (check-false (is? (build-path ext-dir "notes.md")))
    (check-false (is? (build-path (find-system-path 'temp-dir) "other.rkt")))
    (check-false (is? #f))))

(test-case "it reads only the public API (rackmac/api, loader-info, platform)"
  (define forms (call-with-input-file dev-file
                  (lambda (in) (parameterize ([read-accept-reader #t]) (read in)))))
  (define specs (append* (for/list ([f (in-list (cdr (cadddr forms)))] #:when (and (pair? f) (eq? (car f) 'require)))
                           (cdr f))))
  (define (spec-ok? s)
    (cond [(string? s) (equal? s "../api.rkt")]
          [(and (pair? s) (eq? (car s) 'only-in)) (and (member (cadr s) '("../loader-info.rkt" "../platform.rkt")) #t)]
          [(symbol? s) (regexp-match? #rx"^racket/" (symbol->string s))]
          [else #f]))
  (check-true (pair? specs))
  (for ([s specs]) (check-true (spec-ok? s) (format "~s" s))))
