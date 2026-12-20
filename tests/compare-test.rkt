#lang racket/base
;; Compare view for a changed file (#82): the diff itself, and the tab it opens from the banner.
(require "no-front.rkt")   ; first: GUI tests must never take keyboard focus
(require "isolated-home.rkt")   ; second: before any ../rackmac module reads a setting
(require rackunit racket/file racket/class racket/list racket/string
         "../rackmac/ext/session-and-file-changes/compare.rkt" "../rackmac/editor.rkt" "../rackmac/ext/session-and-file-changes/external-change.rkt"
         "../rackmac/command.rkt" "../rackmac/ext/base/commands.rkt"
         (only-in "../rackmac/buffer-api.rkt" replace-range! text-engine-buffer? buffer-length buffer-substring))

(test-case "line-diff marks lines only in yours, only on disk, and shared"
  (check-equal? (line-diff '("a" "b" "c") '("a" "x" "c"))
                '((same . "a") (mine . "b") (disk . "x") (same . "c")))
  (check-equal? (line-diff '("a" "b") '("a" "b" "c")) '((same . "a") (same . "b") (disk . "c")))
  (check-equal? (line-diff '() '("a")) '((disk . "a")))
  (check-equal? (line-diff '("a") '()) '((mine . "a")))
  (check-equal? (line-diff '("a") '("a")) '((same . "a"))))

(test-case "an inserted line in the middle is one addition, not a rewrite"
  (check-equal? (line-diff '("1" "2" "4" "5") '("1" "2" "3" "4" "5"))
                '((same . "1") (same . "2") (disk . "3") (same . "4") (same . "5"))))

(test-case "long unchanged stretches are folded"
  (define many (for/list ([i 20]) (format "line ~a" i)))
  (define lines (unified-diff (append many '("mine")) (append many '("theirs")) #:context 2))
  (check-true (and (member "  … 18 unchanged lines" lines) #t))
  (check-equal? (take-right lines 2) '("− mine" "+ theirs")))

(test-case "identical texts say so"
  (check-regexp-match #rx"The two are the same[.]" (comparison-text "n.md" "x\ny" "x\ny")))

(test-case "a giant differing middle does not blow up"
  (define a (for/list ([i 3000]) (format "a~a" i)))
  (define b (for/list ([i 3000]) (format "b~a" i)))
  (check-equal? (length (line-diff a b)) 6000))

(test-case "Compare with Disk opens a read-only tab and leaves the document alone"
  (define dir (make-temporary-file "rackmac-compare~a" 'directory))
  (void (putenv "RACKMAC_HOME" (path->string (build-path dir "config"))))
  (define p (build-path dir "doc.txt"))
  (display-to-file "one\ntwo\nthree\n" p #:exists 'truncate)
  (define b (open-file! p))
  (replace-range! 0 0 "MINE " b)
  (display-to-file "one\n2\nthree\n" p #:exists 'truncate)
  (set-current-buffer! b)
  (run-command/safe 'compare-with-disk)
  (define c (current-buffer))
  (check-not-eq? c b)
  (check-regexp-match #rx"doc.txt — Compare" (send c get-name))
  (check-true (text-engine-buffer? c) "the comparison is an engine tab (G2)")
  (define t (buffer-substring 0 (buffer-length c) c))
  (check-regexp-match #rx"− MINE one" t)
  (check-regexp-match #rx"[+] one" t)
  (check-regexp-match #rx"− two" t)
  (check-regexp-match #rx"[+] 2" t)
  (check-true (and (send c read-only-reason) #t))
  (check-false (replace-range! 0 0 "x" c) "the comparison refuses edits")
  (check-false (send c is-modified?))
  (check-regexp-match #rx"^MINE one" (buffer-substring 0 (buffer-length b) b) "your document is unchanged")
  (check-true (send b is-modified?)))
