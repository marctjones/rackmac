#lang racket/base
;; A file changed, deleted or renamed behind an open document's back (#79, #80, #81):
;; every check does real disk writes and a real open-file!, never a stubbed stamp.
(require "no-front.rkt")   ; first: GUI tests must never take keyboard focus
(require "isolated-home.rkt")   ; second: before any ../rackmac module reads a setting
(require rackunit racket/file racket/class racket/path racket/list
         "../rackmac/ext/session-and-file-changes/external-change.rkt" "../rackmac/editor.rkt" "../rackmac/hook.rkt"
         "../rackmac/recovery.rkt"
         (only-in "../rackmac/buffer-api.rkt" replace-range! set-buffer-selection! buffer-selection-start)
         (only-in "../rackmac/buffer-caret.rkt" buffer-text))

(define dir (make-temporary-file "rackmac-extchange~a" 'directory))
(void (putenv "RACKMAC_HOME" (path->string (build-path dir "config"))))
(define notes (build-path dir "notes"))
(make-directory* notes)
(enable-external-change-detection!)

(define n 0)
(define (fresh! text)
  (set! n (add1 n))
  (define p (build-path notes (format "n~a.md" n)))
  (display-to-file text p #:exists 'truncate)
  (values p (open-file! p)))
;; Same-length rewrite, and a clock the coarse filesystem timestamps cannot hide.
(define (rewrite! p text)
  (display-to-file text p #:exists 'truncate)
  (file-or-directory-modify-seconds p (+ (current-seconds) (* 5 n))))
(define (text-of b) (buffer-text b))   ; the tab's text on either editor

(test-case "an untouched file is unchanged, and so is one we saved ourselves"
  (define-values (p b) (fresh! "one"))
  (check-equal? (check-buffer! b) 'unchanged)
  (replace-range! 3 3 "!" b)
  (send b save-to! p)
  (check-equal? (check-buffer! b) 'unchanged "our own save restamps"))

(test-case "a changed file reloads by itself when the document is clean, keeping the cursor"
  (define-values (p b) (fresh! "hello world"))
  (set-buffer-selection! 5 5 b)
  (rewrite! p "hello brave world")
  (check-equal? (check-buffer! b) 'reloaded)
  (check-equal? (text-of b) "hello brave world")
  (check-false (send b is-modified?))
  (check-equal? (buffer-selection-start b) 5)
  (check-false (buffer-pending b))
  (check-equal? (check-buffer! b) 'unchanged "restamped after the reload"))

(test-case "a changed file with unsaved edits changes nothing and raises a banner"
  (define-values (p b) (fresh! "alpha"))
  (replace-range! 5 5 " mine" b)
  (rewrite! p "alpha theirs")
  (check-equal? (check-buffer! b) 'changed)
  (check-equal? (text-of b) "alpha mine" "edits untouched")
  (check-true (send b is-modified?))
  (check-equal? (pending-kind (buffer-pending b)) 'changed)
  (check-equal? (map cdr (banner-actions b)) '(reload keep-mine compare))
  (check-regexp-match #rx"changed by another program" (banner-message b))
  (check-equal? (check-buffer! b) 'changed "asked again: still the same banner, no reload")
  (check-equal? (text-of b) "alpha mine"))

(test-case "Reload from the banner backs the edits up first, then takes the file's text"
  (define-values (p b) (fresh! "alpha"))
  (replace-range! 5 5 " mine" b)
  (rewrite! p "alpha theirs")
  (check-equal? (check-buffer! b) 'changed)
  (check-true (reload-from-disk! b))
  (check-equal? (text-of b) "alpha theirs")
  (check-false (send b is-modified?))
  (check-false (buffer-pending b))
  (define s (findf (lambda (s) (equal? (snapshot-id s) (buffer-recovery-id b))) (list-snapshots)))
  (check-not-false s "the edits are in the recovery store")
  (check-equal? (snapshot-text s) "alpha mine"))

(test-case "Keep Mine keeps the edits and does not ask again until the file changes once more"
  (define-values (p b) (fresh! "alpha"))
  (replace-range! 5 5 " mine" b)
  (rewrite! p "alpha theirs")
  (check-equal? (check-buffer! b) 'changed)
  (keep-mine! b)
  (check-false (buffer-pending b))
  (check-equal? (check-buffer! b) 'unchanged)
  (check-equal? (text-of b) "alpha mine")
  (check-true (send b is-modified?))
  (rewrite! p "alpha theirs again, longer")
  (check-equal? (check-buffer! b) 'changed "a second outside change is announced"))

(test-case "a deleted file keeps the text, marks the tab and counts as modified"
  (define-values (p b) (fresh! "precious"))
  (delete-file p)
  (check-equal? (check-buffer! b) 'deleted)
  (check-equal? (text-of b) "precious")
  (check-true (send b is-modified?) "closing now asks first")
  (check-equal? (buffer-disk-note b) "deleted")
  (check-equal? (map cdr (banner-actions b)) '(save save-as keep-mine))
  (check-equal? (check-buffer! b) 'deleted "no second announcement")
  (check-not-false (buffer-recovery-id b) "and a backup was written at once"))

(test-case "saving a deleted document writes the file again and clears the mark"
  (define-values (p b) (fresh! "precious"))
  (delete-file p)
  (check-equal? (check-buffer! b) 'deleted)
  (send b save-to! p)
  (check-true (file-exists? p))
  (check-false (buffer-pending b))
  (check-false (send b is-modified?))
  (check-equal? (check-buffer! b) 'unchanged))

(test-case "a renamed file is found beside the old one, and Follow Rename re-points the document"
  (define-values (p b) (fresh! "moving"))
  (define q (build-path notes "renamed-note.md"))
  (rename-file-or-directory p q)
  (check-equal? (check-buffer! b) 'renamed)
  (check-equal? (pending-where (buffer-pending b)) q)
  (check-regexp-match #rx"renamed to renamed-note.md" (banner-message b))
  (check-true (send b is-modified?))
  (follow-rename! b)
  (check-equal? (send b get-path) q)
  (check-equal? (send b get-name) "renamed-note.md")
  (check-false (send b is-modified?) "it was clean before the rename, so it is clean again")
  (check-equal? (check-buffer! b) 'unchanged))

(test-case "Follow Rename keeps the modified mark when the document was edited meanwhile"
  (define-values (p b) (fresh! "moving"))
  (define q (build-path notes "renamed-edited.md"))
  (rename-file-or-directory p q)
  (check-equal? (check-buffer! b) 'renamed)
  (replace-range! 0 0 "x" b)
  (follow-rename! b)
  (check-true (send b is-modified?)))

(test-case "a dirty document is never overwritten by a window coming to the front"
  (define-values (p b) (fresh! "keepme"))
  (replace-range! 6 6 "!" b)
  (rewrite! p "other")
  (run-hook 'window-activated)
  (check-equal? (text-of b) "keepme!")
  (check-equal? (pending-kind (buffer-pending b)) 'changed))

(test-case "documents with no file are left alone"
  (define b (new-buffer! "untitled"))
  (check-equal? (check-buffer! b) 'untracked))

;; K2 review, finding 3: a file that became binary while open. load-path!'s cannot-open escaped, so
;; the disk state was never noted and the reload was tried (and failed) on every activation; File >
;; Reload from Disk raised.
(test-case "a file that became binary is said once; the tab keeps its text and counts as modified"
  (define-values (p b) (fresh! "alpha"))
  (call-with-output-file p #:exists 'truncate (lambda (o) (write-bytes #"\0\1\2blob" o)))
  (file-or-directory-modify-seconds p (+ (current-seconds) (* 5 n)))
  (check-equal? (check-buffer! b) 'cannot-open)
  (check-equal? (text-of b) "alpha" "the text stays")
  (check-true (send b is-modified?) "closing asks first")
  (check-false (buffer-pending b))
  (check-equal? (check-buffer! b) 'unchanged "its state was noted: not tried again")
  ;; File > Reload from Disk takes the same way
  (check-equal? (reload-buffer! b) 'cannot-open)
  (check-equal? (text-of b) "alpha"))
