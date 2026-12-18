#lang racket/base
;; Headings as a Language capability (rackmac/headings.rkt; docs/TEXT-FIRST-SURFACES-DESIGN.md §8):
;; Markdown's headings are its structure's outline (no provider of its own, S4 #561) and still
;; drive the Outline; another Language's provider
;; is found through its chain, its own refresh hook rebuilds the Outline through
;; 'headings-changed, a Language change refreshes it, and an extension's provider unloads.
(require "no-front.rkt")   ; first: GUI tests must never take keyboard focus
(require "isolated-home.rkt")
(require rackunit racket/class racket/list
         "../rackmac/headings.rkt" "../rackmac/library/outline.rkt" "../rackmac/library/sidebar.rkt"
         "../rackmac/ui/outline.rkt" "../rackmac/editor.rkt" "../rackmac/frame.rkt"
         "../rackmac/hook.rkt" "../rackmac/mode.rkt" "../rackmac/owner.rkt"
         (only-in "../rackmac/buffer-api.rkt" insert-text buffer-length buffer-substring replace-range!)
         (only-in "../rackmac/lang-plain-text.rkt" plain-text-engine-mode-name)
         (only-in "../rackmac/lang-markdown-engine.rkt")
         (only-in "../rackmac/settings.rkt" setting-set!))


(define f (make-main-frame))     ; hidden: show is never called
(define (outline) (send (main-sidebar) get-outline-list))
(define (labels) (map outline-row-label (send (outline) all-rows)))

(register-mode! 'outline-parent-mode #:parent plain-text-engine-mode-name #:label "Structured")
(register-mode! 'outline-child-mode #:parent 'outline-parent-mode #:label "Structured Child")

;; A provider that reads lines starting with "== " as level-1 headings: enough to stand for a
;; Language whose headings come from somewhere other than the Markdown parse.
(define (equals-headings b)
  (define text (buffer-substring 0 (buffer-length b) b))   ; a provider is given the tab: read it through the seam
  (for/list ([m (in-list (regexp-match-positions* #rx"(?m:^== ([^\n]*))" text #:match-select values))])
    (doc-heading 1 (car (car m)) (cdr (car m)) (substring text (car (cadr m)) (cdr (cadr m))))))

(test-case "no Language has a provider until one registers it; Markdown reads its structure"
  (check-false (headings-provider-for 'markdown-mode))
  (check-false (headings-provider-for plain-text-engine-mode-name))
  (check-false (headings-provider-for #f)))

(test-case "the Outline still shows a Markdown note's headings"
  (define b (new-buffer! "md" #:mode 'markdown-mode))
  (insert-text "# Title\n\n## Part\n" b)
  (set-current-buffer! b)
  (send (main-sidebar) refresh-outline!)
  (check-equal? (labels) '("Title" "Part")))

(test-case "another Language's provider, found through its chain, refreshed by its own hook"
  (define ext (make-extension "structured"))
  (parameterize ([current-extension ext])
    (register-headings-provider! 'outline-parent-mode equals-headings #:refresh-on 'structured-reparsed))
  (check-eq? (headings-provider-for 'outline-child-mode) equals-headings "a child inherits its parent's")
  (define b (new-buffer! "s" #:mode 'outline-child-mode #:text "== One\nbody\n== Two\n"))
  (set-current-buffer! b)
  (check-equal? (labels) '("One" "Two") "switching to it shows its headings")
  (replace-range! (buffer-length b) (buffer-length b) "== Three\n" b)
  (check-equal? (labels) '("One" "Two") "nothing has said the headings changed yet")
  (define seen '())
  (define (note! d) (set! seen (cons d seen)))
  (add-hook! 'headings-changed note!)
  (run-hook 'structured-reparsed b)
  (remove-hook! 'headings-changed note!)
  (check-equal? seen (list b) "the provider's hook is relayed as 'headings-changed")
  (check-equal? (labels) '("One" "Two" "Three"))
  (check-equal? (doc-heading-start (car (buffer-headings b))) 0)
  (unload-extension! ext)
  (check-false (headings-provider-for 'outline-child-mode) "it unloads with its extension")
  (run-hook 'structured-reparsed b)
  (send (main-sidebar) refresh-outline!)
  (check-equal? (labels) (list empty-outline-text)))

(test-case "changing a document's Language refreshes the Outline"
  (define b (new-buffer! "switch" #:mode 'markdown-mode))
  (insert-text "# Heading\n" b)
  (set-current-buffer! b)
  (send (main-sidebar) refresh-outline!)
  (check-equal? (labels) '("Heading"))
  (send b set-mode! plain-text-engine-mode-name)
  (check-equal? (labels) (list empty-outline-text) "plain text has no headings provider"))
