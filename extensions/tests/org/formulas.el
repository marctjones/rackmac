;;; formulas.el --- What Emacs makes of tables with formulas  -*- lexical-binding: t -*-
;; emacs -Q --batch -l formulas.el -f run IN OUT
;; IN: a list of texts, each with a table. OUT: each of them after its first table was worked out until nothing changes, or once where that never ends.
(require 'org) (require 'org-table)
(defun one (text)
  (with-temp-buffer (insert text) (org-mode) (goto-char (point-min)) (re-search-forward "^[ \t]*|")
    (let ((inhibit-message t)) (condition-case e (progn (condition-case nil (org-table-recalculate 'iterate) (error (progn (erase-buffer) (insert text) (goto-char (point-min)) (re-search-forward "^[ \t]*|") (org-table-recalculate 'all)))) (org-table-align) (buffer-substring-no-properties (point-min) (point-max))) (error (format "ERROR %S" e))))))
(defun run () (let ((in (pop command-line-args-left)) (out (pop command-line-args-left)) (print-escape-newlines t) (coding-system-for-write 'utf-8)(coding-system-for-read 'utf-8))
  (let ((all (with-temp-buffer (insert-file-contents in) (read (current-buffer))))) (with-temp-file out (dolist (x all) (prin1 (one x) (current-buffer)) (insert "\n"))))))
