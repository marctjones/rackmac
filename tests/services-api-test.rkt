#lang racket/base
;; rackmac/services-api (SERVICES; PLAN-2026-12-18-BEYOND-EMACS.md §10): the app's shared services, public.
;;  1. Every name of the brief's list is exported, and nothing else; no name is in rackmac/api, markdown-api or
;;     text-api too (a module requiring them all compiles).
;;  2. An extension loaded through eval.rkt calls `mac?` and `find-buffer-by-path` from this module alone, and gets
;;     the APP's tabs (one instance).
;;  3. The contracts refuse a wrong argument; the services work as the source modules do.
;;  4. The layer table calls the module public.
;; The sorting of its exports (contract / struct name / value) is tests/api-contract-lint-test.rkt's.
(require "no-front.rkt")   ; first: GUI tests must never take keyboard focus
(require "isolated-home.rkt")
(require rackunit racket/class racket/file racket/list racket/string racket/runtime-path
         "../rackmac/command.rkt" "../rackmac/eval.rkt" "../rackmac/editor.rkt" "../rackmac/frame.rkt"
         "../rackmac/hook.rkt"
         (only-in "../rackmac/buffer-api.rkt" insert-text)
         (only-in (submod "../rackmac/eval.rkt" for-tests) core-name)
         (prefix-in s: "../rackmac/services-api.rkt")
         (only-in "../rackmac/lang-plain-text.rkt" unregister-engine-language!)
         (only-in "../rackmac/owner.rkt" extension-counts)
         (only-in "../rackmac/recovery.rkt" backup-restorer-registered?)
         (only-in "../tools/layers.rkt" public-module?))

(define-runtime-path root "..")
(current-library-collection-paths (cons root (current-library-collection-paths)))

;; ---- 1. the list ----------------------------------------------------------------------------------------------------
(define api-file (build-path root "rackmac" "services-api.rkt"))
(define (exports-of file)
  (let-values ([(vars stxs) (parameterize ([current-namespace (make-base-namespace)]) (module-declared? file #t) (module->exports file))])
    (for*/list ([l (in-list (list vars stxs))] [ph (in-list l)] [e (in-list (cdr ph))]) (car e))))
(define listed
  '(mac? windows? config-dir current-platform report-error! run-command/safe
    mode-chain mode-name mode-display-name find-mode mode-for-path
    decode-file decode-text encode-text safe-write-bytes!
    find-buffer-by-path no-document-open? current-document visible-buffers messages-buffer? placeholder-buffer?
    document-open? editable-document? markdown-note? docx-document? table-document?
    reload-buffer! buffer-text large-file-threshold store-ref store-set!
    make-extension unload-extension! current-extension register-undo!
    register-engine-language! register-backup-restorer! engine-mode-name?))
;; the predicates and accessors an extension needs to use what those return
(define extra '(mode? extension? extension-name))
;; taken from rackmac/markdown-api, which exports them already
(define from-markdown-api '(edit apply-edits map-position))

(test-case "every name on the list is exported, and nothing else"
  (define exported (exports-of api-file))
  (check-equal? (sort (remove* (append listed extra) exported) symbol<?) '())
  (check-equal? (remove* exported (append listed extra)) '())
  (for ([n (in-list from-markdown-api)])
    (check-false (memq n exported) (format "~a stays in markdown-api, not twice" n))))

(test-case "services-api clashes with no other public module (markdown-api and text-api share names with each other, not with it)"
  (define (path-of . p) (path->string (apply build-path root p)))
  (for ([other (in-list '("api.rkt" "markdown-api.rkt" "text-api.rkt"))])
    (check-not-exn
     (lambda ()
       (parameterize ([current-namespace (make-base-namespace)])
         (expand `(module clash-check racket/base
                    (require racket/list racket/string racket/class
                             (file ,(path-of "rackmac" other)) (file ,(path-of "rackmac" "services-api.rkt"))))))))))

;; ---- 2. an extension uses the module alone ----------------------------------------------------------------------------
(define dir (make-temporary-file "rackmac-services~a" 'directory))
(void (putenv "RACKMAC_HOME" (path->string dir)))
(define (write! path . lines) (make-parent-directory* path) (display-to-file (string-append* lines) path #:exists 'truncate))
(define (clean!)
  (when (file-exists? (build-path dir "init.rkt")) (delete-file (build-path dir "init.rkt"))))
(define last-echo #f)
(add-hook! 'echo (lambda (s) (set! last-echo s)))
(define (reload!) (set! last-echo #f) (load-init!) last-echo)
(define f (make-main-frame))

(test-case "an extension calls mac? and find-buffer-by-path from rackmac/services-api alone, and finds the app's tab"
  (define file (build-path dir "probe-note.txt"))
  (display-to-file "hello" file #:exists 'truncate)
  (define b (open-file! file))
  (clean!)
  (write! (build-path dir "init.rkt")
          "#lang rackmac\n(require rackmac/services-api)\n"
          "(define-command (svc-probe) #:title \"Probe\"\n"
          "  (message \"svc mac=~a found=~a none=~a mode=~a\" (mac?)\n"
          "           (and (find-buffer-by-path (string->path " (format "~s" (path->string (send b get-path))) ")) #t)\n"
          "           (find-buffer-by-path \"/no/such/file\")\n"
          "           (mode-display-name 'markdown-mode)))\n")
  (check-regexp-match #rx"Loaded 1" (reload!))
  (run-command 'svc-probe)
  (check-regexp-match (pregexp (format "svc mac=~a found=#t none=#f mode=Markdown" (if (s:mac?) "#t" "#f")))
                      (buffer-string (messages-buffer)) "the extension saw the app's own tabs")
  (clean!) (void (reload!))
  (kill-buffer! b))

;; ---- 3. contracts and behavior ------------------------------------------------------------------------------------------
(test-case "the contracts refuse a wrong argument; the services work"
  (check-exn exn:fail:contract? (lambda () (s:mode-display-name "markdown-mode")))
  (check-exn exn:fail:contract? (lambda () (s:decode-file "not bytes")))
  (check-exn exn:fail:contract? (lambda () (s:buffer-text 'not-a-buffer)))
  (check-exn exn:fail:contract? (lambda () (s:make-extension)))
  (check-eq? (s:mac?) (eq? (s:current-platform) 'mac))
  (check-true (path? (s:config-dir)))
  (define-values (text enc eol note) (s:decode-file #"a\r\nb"))
  (check-equal? (list text eol) '("a\nb" "\r\n"))
  (check-equal? (s:encode-text "a\nb" 'utf-8 "\r\n") #"a\r\nb")
  (check-true (s:mode? (car (s:mode-chain 'markdown-mode))))
  (check-equal? (s:mode-name (s:find-mode 'markdown-mode)) 'markdown-mode)
  (check-false (s:find-mode 'no-such-mode))
  (check-equal? (s:mode-chain #f) '())
  (check-true (exact-integer? (s:large-file-threshold)))
  (define store (build-path dir "store.rktd"))
  (s:store-set! store 'k 42)
  (check-equal? (s:store-ref store 'k 0) 42)
  (check-equal? (s:store-ref store 'missing 'dflt) 'dflt)
  (define out (build-path dir "safe.bin"))
  (s:safe-write-bytes! out #"xyz")
  (check-equal? (file->bytes out) #"xyz")
  (define b (new-buffer! "svc-note.txt"))
  (insert-text "abcdef" b)
  (check-equal? (s:buffer-text b) "abcdef")
  (check-equal? (s:buffer-text b 1 3) "bc")
  (check-true (and (memq b (s:visible-buffers)) #t) "a shown tab is listed")
  (check-false (s:messages-buffer? b))
  (check-true (s:messages-buffer? (messages-buffer)))
  (check-false (s:no-document-open?))
  (check-true (s:document-open?))
  (check-false (s:markdown-note? b))
  (check-false (s:docx-document? b))
  (check-false (s:table-document? b))
  (check-exn exn:fail:contract? (lambda () (s:markdown-note? "no")))
  (define e (s:make-extension 'probe))
  (check-true (s:extension? e))
  (check-eq? (s:extension-name e) 'probe)
  (define undone 0)
  (parameterize ([s:current-extension e]) (s:register-undo! 'thing (lambda () (set! undone (add1 undone)))))
  (s:unload-extension! e)
  (check-equal? undone 1 "the undo registered under the extension ran on unload")
  (check-exn exn:fail:contract? (lambda () (s:unload-extension! 'not-an-extension)))
  (kill-buffer! b))

;; ---- 3b. Languages (ENGINE-LANGUAGE-lite) ---------------------------------------------------------------------------
(test-case "an extension registers a Language and a backup restorer; unload removes both; the app's own stay"
  (define e (s:make-extension 'lang-probe))
  (check-true (s:engine-mode-name? 'text-mode))
  (check-false (s:engine-mode-name? 'probe-lang-mode))
  (define (restore b text enc eol caret) (void))
  (parameterize ([s:current-extension e])
    (s:register-engine-language! 'probe-lang-mode #:kind 'markdown #:entered (lambda (b) (void)))
    (s:register-backup-restorer! 'probe-lang-mode restore))
  (check-true (s:engine-mode-name? 'probe-lang-mode))
  (check-true (and (hash-ref (extension-counts e) 'engine-language #f) (hash-ref (extension-counts e) 'backup-restorer #f) #t))
  (s:unload-extension! e)
  (check-false (s:engine-mode-name? 'probe-lang-mode) "the Language went with the extension")
  (check-false (backup-restorer-registered? 'probe-lang-mode) "the restorer went with the extension")
  ;; outside a load nothing is recorded (the app's own Languages are never undone), and text-mode stays regardless
  (s:register-engine-language! 'probe-builtin-mode)
  (check-true (s:engine-mode-name? 'probe-builtin-mode))
  (unregister-engine-language! 'text-mode)
  (check-true (s:engine-mode-name? 'text-mode))
  (unregister-engine-language! 'probe-builtin-mode)
  (check-exn exn:fail:contract? (lambda () (s:register-engine-language! "no")))
  (check-exn exn:fail:contract? (lambda () (s:register-backup-restorer! 'x 5))))

;; ---- 4. layers -----------------------------------------------------------------------------------------------------
(test-case "the layer table calls the module public"
  (check-true (public-module? "rackmac/services-api.rkt"))
  (check-equal? (core-name (build-path root "rackmac" "services-api.rkt")) "services-api.rkt"))
