#lang racket/base
;; Tags through the loader (split from tests/tags-ext-test.rkt at Library's move): Library and Tags loaded as the app
;; loads them, the window built, then Tags alone unloaded (its section, its panel and its hook go; Library stays) and
;; loaded again (the section comes back into the same sidebar). Headless.
;; Loader only (rule 6): no Library or Tags module is required here; the sidebar is reached through the frame and send.
(require "no-front.rkt")   ; first: GUI tests must never take keyboard focus
(require "isolated-home.rkt")   ; second: before any ../rackmac module reads a setting
(require rackunit racket/class racket/list
         (only-in "../rackmac/eval.rkt" load-builtin-extensions! unload-all-extensions! loaded-extensions)
         (only-in "../rackmac/owner.rkt" extension-name unload-extension! extension-loaded?)
         (only-in "../rackmac/settings.rkt" setting-set!)
         (only-in "../rackmac/frame.rkt" make-main-frame main-sidebar)
         (only-in "../rackmac/hook.rkt" run-hook)
         (only-in "../rackmac/panel.rkt" find-panel))

(define (named n) (findf (lambda (e) (equal? (extension-name e) n)) (loaded-extensions)))

(void (load-builtin-extensions! #:only '("library")))
(setting-set! 'library-collapsed-sections '())
(setting-set! 'show-library #t)
(define f (make-main-frame))
(define p (main-sidebar))
(void (load-builtin-extensions! #:only '("tags")))

(test-case "unloading Tags takes its section, its panel and its hook away, and Library stays; reloading brings one back"
  (check-equal? (send p hosted-section-names) '(tags))
  (define column (send (send p get-tags-list) get-parent))
  (define column-size (length (send column get-children)))
  (unload-extension! (named "tags"))
  (check-false (find-panel 'tags))
  (check-equal? (send p hosted-section-names) '())
  (check-false (send p get-tags-list))
  (check-equal? (length (send column get-children)) (- column-size 2) "the header and the list are deleted")
  (check-not-exn (lambda () (run-hook 'library-index-changed '())))
  (check-true (extension-loaded? (named "library")) "Library is still loaded")
  (void (load-builtin-extensions! #:only '("tags")))
  (check-equal? (send p hosted-section-names) '(tags))
  (check-equal? (length (send column get-children)) column-size))

(unload-all-extensions!)
