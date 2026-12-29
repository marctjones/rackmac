;; -*- lexical-binding: t -*-
;; emacs -Q --batch -l check.el: loads each of the small extensions and tries it.
(require 'cl-lib) (require 'org) (require 'imenu)
(let ((here (file-name-directory (or load-file-name buffer-file-name))))
  (dolist (f (directory-files (concat here "emacs") t "\\.el$")) (load f nil t)))
(defun after (words from to do)
  (with-temp-buffer
    (insert words) (set-mark (1+ from)) (goto-char (1+ to)) (activate-mark)
    (funcall do) (buffer-string)))
(defun region (command) (lambda () (funcall command (region-beginning) (region-end))))
(cl-assert (equal "dear “jo”" (after "dear jo" 5 7 (region #'quote-words))) t)
(cl-assert (string-match-p "^on [0-9]+-[0-9]+-[0-9]+$" (after "on " 3 3 #'insert-date)) t)
(cl-assert (equal "one\ntwo\ntwo\nthree" (after "one\ntwo\nthree" 5 5 #'double-line)) t)
(cl-assert (equal "1. tea\n2. cup\nbag" (after "tea\ncup\nbag" 0 7 (region #'as-steps))) t)
(cl-assert (equal "2 words" (let (said) (after "one two three" 0 7 (lambda () (setq said (say-count 1 8)))) said)) t)
(let ((file (make-temp-file "trim")))
  (with-current-buffer (find-file-noselect file) (insert "one  \ntwo\t") (save-buffer))
  (cl-assert (equal "one\ntwo" (string-trim-right (with-temp-buffer (insert-file-contents file) (buffer-string)))) t)
  (delete-file file))
(cl-assert (equal "a b" (after "" 0 0 (lambda () (kill-new "a\u00A0b") (yank)))) t)
(cl-assert (eq #'undo (key-binding (kbd "C-c u"))) t)
(with-temp-buffer
  (insert "a TODO here") (text-mode) (font-lock-mode 1) (font-lock-ensure)
  (cl-assert (memq 'error (ensure-list (get-text-property 3 'face))) t))
(with-temp-buffer
  (insert "* One\n** Two\n*** Three\n") (org-mode)
  (let ((tree (format "%S" (org-imenu-get-tree))))
    (cl-assert (string-match-p "Two" tree) t) (cl-assert (not (string-match-p "Three" tree)) t)))
(message "All ten did what they say.")
