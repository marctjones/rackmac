#lang racket/base
;; Tags as a built-in extension (rackmac/ext/tags.rkt; docs/PLATFORM-DESIGN.md §3, G3) in the Library
;; sidebar's section host (library/sidebar.rkt, G2's smallest host): it reads only the public API;
;; loaded after the sidebar exists, its section appears between Folders and the Outline, shows the
;; empty state, refreshes on its own hook, collapses with its state saved under 'tags, opens a note on
;; Return, and sits between Folders and the Outline. Headless, on Rally's host. Every built-in is a plain module here (rule 6); unloading and reloading Tags
;; is tests/tags-ext-loader-test.rkt's.
(require "headless-host.rkt")   ; first: the Library's sidebar is Rally elements; no racket/gui
(require "isolated-home.rkt")
(require rackunit racket/class racket/file racket/list racket/runtime-path
         "library-sidebar-harness.rkt"
         "../rackmac/settings.rkt" "../rackmac/editor.rkt"
         "../rackmac/hook.rkt" "../rackmac/panel.rkt" "../rackmac/ext/library/index.rkt"
         "../rackmac/ext/library/sidebar.rkt" "../rackmac/ext/library/rows.rkt")

(define-runtime-path tags-file "../rackmac/ext/tags.rkt")

(test-case "it reads only the public API"
  (define forms (call-with-input-file tags-file
                  (lambda (in) (parameterize ([read-accept-reader #t]) (read in)))))
  (define specs (append* (for/list ([f (in-list (cdr (cadddr forms)))] #:when (and (pair? f) (eq? (car f) 'require)))
                           (cdr f))))
  (define (spec-ok? s)
    (cond [(string? s) (and (member s '("../api.rkt" "library/api.rkt")) #t)]   ; rackmac/api, the Library's door (ext/library/api.rkt)
          [(symbol? s) (regexp-match? #rx"^racket/" (symbol->string s))]
          [(and (pair? s) (eq? (car s) 'only-in)) (spec-ok? (cadr s))]
          [else #f]))
  (check-true (pair? specs))
  (for ([s specs]) (check-true (spec-ok? s) (format "~s" s))))

(define dir (make-temporary-file "tags-ext-~a" 'directory))
(define (path-of rel) (path->string (simplify-path (build-path dir rel))))
(define (write! rel s) (display-to-file s (build-path dir rel) #:exists 'truncate) (path-of rel))
(setting-set! 'library-folders (list (path->string dir)))
(setting-set! 'library-collapsed-sections '())
(setting-set! 'show-library #t)
(enable-library-index! #:file 'memory)
(check-true (library-index-wait!))

;; The sidebar first, as the app builds it before load-init!: the section arrives through 'panels-changed.
(void (test-sidebar))
(define (labels) (list-labels 'tags))

(test-case "before the extension loads there is no Tags section"
  (check-equal? (shown-list-names) '("Recent" "Folders" "Outline" "Linked From")))

;; Every built-in as a plain module, here, after the sidebar (rule 6: Library's modules are required above, so the
;; built-ins are too, never through the loader, which would make a second Library). Tags registers its section now.
(define-runtime-path builtins "builtins.rkt")
(dynamic-require builtins #f)

(test-case "loaded into a sidebar that exists, the section appears between Folders and the Outline"
  (check-equal? (shown-list-names) '("Recent" "Folders" "Tags" "Outline" "Linked From")))

(test-case "an empty Library shows the empty state, which cannot be chosen"
  (check-equal? (labels) '("No tags yet."))
  (define before (current-buffer))
  (activate-row! 'tags (lambda (l) (equal? l "No tags yet.")))
  (check-eq? (current-buffer) before "choosing the empty state opens nothing"))

(define memo (write! "Memo.md" "# Memo\n\nAbout #Billing.\n"))
(define plan (write! "Plan.md" "---\ntags: [billing, client]\n---\n# Plan\n"))

(test-case "it refreshes on its own hook: 'library-index-changed after the index has the notes"
  (for ([n (list memo plan)]) (library-index-update-file! (current-library-index) n))
  (check-equal? (labels) '("No tags yet.") "not before the hook runs")
  (run-hook 'library-index-changed (list memo plan))
  (check-equal? (map string-foldcase (labels)) '("#billing  2" "#client  1")))

(test-case "a click (or Return) on a tag opens its note through the panel's default action"
  (activate-row! 'tags (lambda (l) (regexp-match? #rx"client" l)))
  (check-equal? (path->string (send (current-buffer) get-path)) plan))

(test-case "it collapses like the built-in sections, its state saved under its name"
  (press-named! "Tags section")
  (check-not-false (memq 'tags (setting-ref 'library-collapsed-sections)))
  (check-equal? (shown-list-names) '("Recent" "Folders" "Outline" "Linked From") "a collapsed list is hidden")
  (press-named! "Tags section")
  (check-false (memq 'tags (setting-ref 'library-collapsed-sections))))

(test-case "Search Library's tag: still reads the same tags (core)"
  (check-equal? (map index-note-path (library-index-notes-with-tag "billing")) (list memo plan)))

(disable-library-index!)
