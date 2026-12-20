#lang racket/base
;; Tags as a built-in extension (rackmac/ext/tags.rkt; docs/PLATFORM-DESIGN.md §3, G3) in the Library
;; sidebar's section host (library/sidebar.rkt, G2's smallest host): it reads only the public API;
;; loaded after the sidebar exists, its section appears between Folders and the Outline, shows the
;; empty state, refreshes on its own hook, collapses with its state saved under 'tags, opens a note on
;; Return, sits in Tab order, and goes, hooks and all, when the extension unloads. Headless.
(require "no-front.rkt")   ; first: GUI tests must never take keyboard focus
(require "isolated-home.rkt")
(require rackunit racket/class racket/file racket/list racket/runtime-path racket/gui/base
         "../rackmac/eval.rkt" "../rackmac/settings.rkt" "../rackmac/frame.rkt" "../rackmac/editor.rkt"
         "../rackmac/hook.rkt" "../rackmac/panel.rkt" "../rackmac/ext/library/index.rkt"
         "../rackmac/ext/library/sidebar.rkt" "../rackmac/ext/library/ui/outline.rkt")

(define-runtime-path tags-file "../rackmac/ext/tags.rkt")

(test-case "it reads only the public API"
  (define forms (call-with-input-file tags-file
                  (lambda (in) (parameterize ([read-accept-reader #t]) (read in)))))
  (define specs (append* (for/list ([f (in-list (cdr (cadddr forms)))] #:when (and (pair? f) (eq? (car f) 'require)))
                           (cdr f))))
  (define (spec-ok? s)
    (cond [(string? s) (and (member s '("../api.rkt" "../library/api.rkt")) #t)]   ; rackmac/api, the Library's door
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

;; The window first, as the app builds it before load-init!: the section arrives through 'panels-changed.
(define f (make-main-frame))
(define p (main-sidebar))
(define (labels) (map outline-row-label (send (send p get-tags-list) all-rows)))

(test-case "before the extension loads there is no Tags section"
  (check-false (send p get-tags-list))
  (check-eq? (send p next-focus (send p get-folders-list) #f) (send p get-outline-list)))

(void (load-builtin-extensions!))

(test-case "loaded into a sidebar that exists, the section appears between Folders and the Outline"
  (check-equal? (send p hosted-section-names) '(tags))
  (define tags (send p get-tags-list))
  (check-true (is-a? tags outline-list%))
  (check-eq? (send p next-focus (send p get-folders-list) #f) tags)
  (check-eq? (send p next-focus tags #f) (send p get-outline-list))
  (check-eq? (send p next-focus (send p get-outline-list) #t) tags))

(test-case "an empty Library shows the empty state, which cannot be chosen"
  (check-equal? (labels) '("No tags yet."))
  (check-false (outline-row-selectable? (car (send (send p get-tags-list) all-rows)))))

(define memo (write! "Memo.md" "# Memo\n\nAbout #Billing.\n"))
(define plan (write! "Plan.md" "---\ntags: [billing, client]\n---\n# Plan\n"))

(test-case "it refreshes on its own hook: 'library-index-changed after the index has the notes"
  (for ([n (list memo plan)]) (library-index-update-file! (current-library-index) n))
  (check-equal? (labels) '("No tags yet.") "not before the hook runs")
  (run-hook 'library-index-changed (list memo plan))
  (check-equal? (map string-foldcase (labels)) '("#billing  2" "#client  1")))

(test-case "Return on a tag opens its note through the panel's default action"
  (define tags (send p get-tags-list))
  (define client (findf (lambda (r) (regexp-match? #rx"client" (outline-row-label r))) (send tags all-rows)))
  (send tags select-quietly! client)
  (send p on-subwindow-char tags (new key-event% [key-code #\return]))
  (check-equal? (path->string (send (current-buffer) get-path)) plan))

(test-case "it collapses like the built-in sections, its state saved under its name"
  (send p toggle-section! 'tags)
  (check-not-false (memq 'tags (setting-ref 'library-collapsed-sections)))
  (check-eq? (send p next-focus (send p get-folders-list) #f) (send p get-outline-list) "a collapsed list is skipped")
  (send p toggle-section! 'tags)
  (check-false (memq 'tags (setting-ref 'library-collapsed-sections))))

(test-case "unloading the extension takes the section, its panel and its hook away; reloading brings one back"
  (define column-size (length (send (send (send p get-tags-list) get-parent) get-children)))
  (define column (send (send p get-tags-list) get-parent))
  (unload-all-extensions!)
  (check-false (find-panel 'tags))
  (check-equal? (send p hosted-section-names) '())
  (check-false (send p get-tags-list))
  (check-equal? (length (send column get-children)) (- column-size 2) "the header and the list are deleted")
  (check-not-exn (lambda () (run-hook 'library-index-changed (list memo))))
  (load-init!)
  (check-equal? (send p hosted-section-names) '(tags))
  (check-equal? (length (send column get-children)) column-size)
  (check-equal? (map string-foldcase (labels)) '("#billing  2" "#client  1")))

(test-case "Search Library's tag: still reads the same tags (core)"
  (check-equal? (map index-note-path (library-index-notes-with-tag "billing")) (list memo plan)))

(disable-library-index!)
