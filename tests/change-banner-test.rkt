#lang racket/base
;; The non-modal banner (#80) and the marked tab (#81) in the real, hidden main window: it shows
;; for the current document's pending question, its buttons do what they say, and a clean
;; document is simply reloaded with no banner at all.
(require "no-front.rkt")   ; first: GUI tests must never take keyboard focus
(require (only-in "../rackmac/lang-engines.rkt"))   ; the engine Languages, so a file opens in the engine
(require rackunit racket/class racket/gui/base racket/file
         "../rackmac/frame.rkt" "../rackmac/commands.rkt" "../rackmac/editor.rkt" "../rackmac/hook.rkt"
         "../rackmac/external-change.rkt"
         (only-in "../rackmac/ui/controls/main.rkt" focus-order)
         (only-in "../rackmac/buffer-api.rkt" replace-range!))   ; engine or text%, as the file opens (G2)

(define dir (make-temporary-file "rackmac-banner~a" 'directory))
(void (putenv "RACKMAC_HOME" (path->string (build-path dir "config"))))
(define f (make-main-frame))
(enable-external-change-detection!)
(define banner (main-change-banner))

(define (shown?) (and (memq banner (send f get-children)) #t))
(define n 0)
(define (open-fresh! text)
  (set! n (add1 n))
  (define p (build-path dir (format "doc~a.txt" n)))
  (display-to-file text p #:exists 'truncate)
  (define b (open-file! p))
  (set-current-buffer! b)
  (values p b))
(define (rewrite! p text)
  (display-to-file text p #:exists 'truncate)
  (file-or-directory-modify-seconds p (+ (current-seconds) (* 5 n))))

(test-case "no banner for an unchanged document"
  (define-values (p b) (open-fresh! "calm"))
  (run-hook 'window-activated)
  (check-false (shown?)))

(test-case "a clean document reloads with no banner"
  (define-values (p b) (open-fresh! "calm"))
  (rewrite! p "calmer words")
  (run-hook 'window-activated)
  (check-false (shown?))
  (check-equal? (buffer-string b) "calmer words"))

(test-case "a dirty document shows the banner with Reload, Keep Mine and Compare…"
  (define-values (p b) (open-fresh! "mine"))
  (replace-range! 4 4 "!" b)
  (rewrite! p "theirs, and longer")
  (run-hook 'window-activated)
  (check-true (shown?))
  (check-equal? (send banner current-labels) '("Reload" "Keep Mine" "Compare…"))
  (check-regexp-match #rx"changed by another program" (send banner current-text))
  (check-equal? (buffer-string b) "mine!" "nothing happens until a button is pressed")
  (check-equal? (focus-order banner) '() "its buttons take no focus: a click leaves it in the document")
  (send banner do-action! 'keep-mine)
  (check-false (shown?))
  (check-equal? (buffer-string b) "mine!"))

(test-case "Reload on the banner takes the file's text and the banner goes away"
  (define-values (p b) (open-fresh! "mine"))
  (replace-range! 4 4 "!" b)
  (rewrite! p "theirs, and longer")
  (run-hook 'window-activated)
  (check-true (shown?))
  (send banner do-action! 'reload)
  (check-false (shown?))
  (check-equal? (buffer-string b) "theirs, and longer"))

(test-case "the banner follows the tab: it shows only for the document that has a question"
  (define-values (p1 b1) (open-fresh! "one"))
  (replace-range! 3 3 "!" b1)
  (rewrite! p1 "one changed")
  (run-hook 'window-activated)
  (check-true (shown?))
  (define-values (p2 b2) (open-fresh! "two"))
  (check-false (shown?) "another tab, no question")
  (set-current-buffer! b1)
  (check-true (shown?)))

(test-case "a deleted file marks its tab and the banner offers Save"
  (define-values (p b) (open-fresh! "keep this"))
  (delete-file p)
  (run-hook 'window-activated)
  (check-true (shown?))
  (check-equal? (buffer-disk-note b) "deleted")
  (check-equal? (send banner current-labels) '("Save" "Save As…" "Dismiss"))
  (check-true (for/or ([i (in-range (send (main-tabs) get-number))])
                (regexp-match? #rx"doc[0-9]+.txt \\(deleted\\)" (send (main-tabs) get-item-label i)))
              "the tab says so")
  (send banner do-action! 'save)
  (check-true (file-exists? p) "Save wrote it back")
  (check-false (shown?)))

(test-case "a renamed file: Follow Rename re-points the tab"
  (define-values (p b) (open-fresh! "moving"))
  (define q (build-path dir "elsewhere.txt"))
  (rename-file-or-directory p q)
  (run-hook 'window-activated)
  (check-true (shown?))
  (check-equal? (send banner current-labels) '("Follow Rename" "Save Here Again" "Dismiss"))
  (send banner do-action! 'follow-rename)
  (check-false (shown?))
  (check-equal? (send b get-path) q))
