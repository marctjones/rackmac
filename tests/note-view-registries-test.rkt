#lang racket/base
;; ENGINE-CUT commit 6: Markdown's cross edges go through core registries, so Markdown works with the Library
;; left out and Templates switches a note's view without requiring Markdown.
;;   - text-engine/link-openers.rkt: the openers md-links-open.rkt asks first (the Library's wiki opener joins);
;;   - text-engine/note-view.rkt: set-buffer-note-view! (a setter per mode), "view for this path" (the Library's
;;     recents answers), and the 'note-view-changed hook.
(require "isolated-home.rkt")   ; first: before any ../rackmac module reads a setting
(require rackunit racket/class racket/list racket/path racket/runtime-path
         "../rackmac/owner.rkt"
         "../rackmac/text-engine/link-openers.rkt"
         "../rackmac/text-engine/note-view.rkt"
         (only-in "../tools/layers.rkt" module-requires checkout-file? relative-to-root))

(define-runtime-path root "..")

;; ---- the closure: md-view.rkt, md-links-open.rkt, templates.rkt -----------------------------------------
(define (closure start)
  (define seen (make-hash))
  (let loop ([p (simple-form-path (build-path root start))])
    (unless (hash-ref seen p #f)
      (hash-set! seen p #t)
      (for ([r (in-list (module-requires p))] #:when (checkout-file? r)) (loop r))))
  (map relative-to-root (hash-keys seen)))

(test-case "Markdown's view and link modules require nothing of the Library"
  (for ([m (in-list '("rackmac/ext/markdown/md-view.rkt" "rackmac/ext/markdown/md-links-open.rkt" "rackmac/ext/markdown/md-view-commands.rkt"))])
    (define lib (filter (lambda (f) (regexp-match? #rx"^rackmac/(ext/)?library/" f)) (closure m)))
    (check-equal? lib '() (format "~a reaches ~a" m lib))))

(test-case "Templates and the status bar's defaults require no Markdown view module"
  (for ([m (in-list '("rackmac/ext/templates/templates.rkt" "rackmac/ext/base/status-defaults.rkt"))])
    (define reqs (map relative-to-root (filter checkout-file? (module-requires (build-path root m)))))
    (check-false (member "rackmac/ext/markdown/md-view.rkt" reqs) m)
    (check-false (member "rackmac/ext/markdown/md-view-commands.rkt" reqs) m)))

;; ---- link openers ----------------------------------------------------------------------------------------
(test-case "openers are asked by priority; none answering leaves the link to md-links-open.rkt"
  (define asked '())
  (define e (make-extension 'test-openers))
  (parameterize ([current-extension e])
    (register-link-opener! 'low (lambda (b t) (set! asked (cons 'low asked)) (equal? t "low")) #:priority -5)
    (register-link-opener! 'high (lambda (b t) (set! asked (cons 'high asked)) (equal? t "high")) #:priority 5))
  (check-true (open-link-by-openers #f "high"))
  (check-equal? asked '(high))
  (set! asked '())
  (check-true (open-link-by-openers #f "low"))
  (check-equal? asked '(low high) "the higher one was asked first")
  (check-false (open-link-by-openers #f "https://example.com") "nobody opened it")
  (unload-extension! e)
  (check-false (memq 'low (link-opener-names)) "unloading the extension removes its openers")
  (check-false (memq 'high (link-opener-names))))

(test-case "registering a name again replaces it; the undo puts the old one back"
  (register-link-opener! 'kept (lambda (b t) (equal? t "a")))
  (define e (make-extension 'test-replace))
  (parameterize ([current-extension e]) (register-link-opener! 'kept (lambda (b t) (equal? t "b"))))
  (check-true (open-link-by-openers #f "b"))
  (check-false (open-link-by-openers #f "a"))
  (unload-extension! e)
  (check-true (open-link-by-openers #f "a"))
  (unregister-link-opener! 'kept)
  (check-false (open-link-by-openers #f "a")))

;; ---- a tab's view ---------------------------------------------------------------------------------------
(define fake-tab%
  (class object% (init-field mode) (define/public (get-mode) mode) (super-new)))

(test-case "set-buffer-note-view! goes through the mode's setter, and does nothing for a mode with none"
  (define plain (new fake-tab% [mode 'test-plain-mode]))
  (check-false (set-buffer-note-view! plain 'formatted) "no setter: nothing happens")
  (define seen #f)
  (define e (make-extension 'test-setter))
  (parameterize ([current-extension e])
    (register-note-view-setter! 'test-note-mode (lambda (b v) (set! seen v))))
  (check-true (set-buffer-note-view! (new fake-tab% [mode 'test-note-mode]) 'source))
  (check-eq? seen 'source)
  (check-exn exn:fail:contract? (lambda () (set-buffer-note-view! plain 'raw)))
  (unload-extension! e)
  (check-false (set-buffer-note-view! (new fake-tab% [mode 'test-note-mode]) 'source)))

(test-case "view for this path: asks and tells the registered memory; only views come back"
  (define kept (make-hash))
  (define e (make-extension 'test-memory))
  (parameterize ([current-extension e])
    (register-note-view-memory! #:ref (lambda (p) (hash-ref kept p #f))
                                #:set (lambda (p v) (hash-set! kept p v))))
  (remember-note-view! "/x/a.md" 'source)
  (check-eq? (remembered-note-view "/x/a.md") 'source)
  (check-false (remembered-note-view "/x/b.md"))
  (hash-set! kept "/x/c.md" 'nonsense)
  (check-false (remembered-note-view "/x/c.md") "not a view: not answered")
  (unload-extension! e)
  ;; with the memory gone: the one before it, or none (this test loads no Library)
  (check-false (remembered-note-view "/x/a.md")))

;; ---- a status segment placed #:after another (Markdown's view segment after the Language) ----------------
(require "../rackmac/status.rkt")
(test-case "#:after places a segment right after its anchor, whichever loaded first"
  (define e (make-extension 'test-segments))
  (define (names) (filter (lambda (n) (memq n '(t-a t-b t-c t-x))) (map status-segment-name (status-segments))))
  (parameterize ([current-extension e])
    (add-status-segment! 't-x (lambda () "x") #:after 't-a)      ; its anchor is not there yet: last
    (check-equal? (names) '(t-x))
    (add-status-segment! 't-a (lambda () "a"))
    (add-status-segment! 't-b (lambda () "b"))
    (check-equal? (names) '(t-a t-x t-b))
    (add-status-segment! 't-c (lambda () "c") #:after 't-b)
    (check-equal? (names) '(t-a t-x t-b t-c)))
  (unload-extension! e)
  (check-equal? (names) '()))

;; ---- Markdown's kind views (md-engine-view.rkt) -----------------------------------------------------------
(require (only-in "../rackmac/text-engine/document.rkt" make-engine-state)
         (only-in "../rackmac/ext/markdown/md-engine-view.rkt")
         (only-in "../rally/rally-text/main.rkt" editor-state-selection editor-state-text text->string))
(test-case "Markdown's deriver asked of a state without its fields (they went while a pane kept it) does not raise"
  (define kv (kind-views-ref 'markdown))
  (check-not-false kv "md-engine-view.rkt registers 'markdown")
  (define plain (make-engine-state "plain text"))
  (define derived ((kind-views-deriver kv) 'source))
  (check-not-exn (lambda () (derived plain (editor-state-selection plain))))
  (check-false ((kind-views-visible-text kv) plain 0 5) "plain text: what shows is the text"))
