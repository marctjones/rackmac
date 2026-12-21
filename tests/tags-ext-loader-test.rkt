#lang racket/base
;; Tags through the loader (split from tests/tags-ext-test.rkt at Library's move): Library and Tags loaded as the app
;; loads them, the sidebar built, then Tags alone unloaded (its section, its panel and its hook go; Library stays) and
;; loaded again (the section comes back into the same sidebar). Headless, on Rally's host.
;; Loader only (rule 6): no Library or Tags module is required here; the sidebar is reached through the window's
;; side-panel slot (rackmac/sidebar-slot.rkt) and its elements, by name.
(require "headless-host.rkt")   ; first: the sidebar is Rally elements; no racket/gui
(require "isolated-home.rkt")   ; second: before any ../rackmac module reads a setting
(require rackunit racket/list
         (only-in "../rackmac/eval.rkt" load-builtin-extensions! unload-all-extensions! loaded-extensions)
         (only-in "../rackmac/owner.rkt" extension-name unload-extension! extension-loaded?)
         (only-in "../rackmac/settings.rkt" setting-set!)
         (only-in "../rackmac/sidebar-slot.rkt" sidebar-pane)
         (only-in "../rackmac/hook.rkt" run-hook)
         (only-in "../rackmac/panel.rkt" find-panel)
         (only-in "../rally/element.rkt" property element-children)
         (only-in "../rally/elements/list-view.rkt" list-view?))

(define (named n) (findf (lambda (e) (equal? (extension-name e) n)) (loaded-extensions)))

(void (load-builtin-extensions! #:only '("library")))
(setting-set! 'library-collapsed-sections '())
(setting-set! 'show-library #t)
(define pane (sidebar-pane))     ; built now, as the window builds it before the other extensions load
(void (load-builtin-extensions! #:only '("tags")))

(define (elements e) (cons e (append* (map elements (element-children e)))))
(define (lists) (for/list ([e (in-list (elements pane))] #:when (list-view? e)) (property e 'name)))
(define (headers) (for/list ([e (in-list (elements pane))]
                             #:when (let ([n (property e 'name)]) (and (string? n) (regexp-match? #rx" section$" n))))
                    (property e 'name)))

(test-case "unloading Tags takes its section, its panel and its hook away, and Library stays; reloading brings one back"
  (check-not-false (member "Tags" (lists)))
  (check-not-false (member "Tags section" (headers)))
  (unload-extension! (named "tags"))
  (check-false (find-panel 'tags))
  (check-false (member "Tags" (lists)) "the list is gone")
  (check-false (member "Tags section" (headers)) "and its header")
  (check-not-exn (lambda () (run-hook 'library-index-changed '())))
  (check-true (extension-loaded? (named "library")) "Library is still loaded")
  (void (load-builtin-extensions! #:only '("tags")))
  (check-equal? (filter (lambda (n) (equal? n "Tags")) (lists)) '("Tags") "one section again"))

(unload-all-extensions!)
