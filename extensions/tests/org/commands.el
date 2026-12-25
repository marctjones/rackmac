;;; commands.el --- What Emacs makes of a file when it does our commands  -*- lexical-binding: t -*-
;; emacs -Q --batch -l commands.el -f run-commands OUT FILE ...
;; Writes a list of (file command line text), text being #f where Emacs refuses.
(require 'org)
(defun run-commands ()
  (let ((out (pop command-line-args-left)) all (print-escape-newlines t) (coding-system-for-read 'utf-8) (coding-system-for-write 'utf-8)
        (enable-local-variables nil) (org-inhibit-startup t) (org-auto-align-tags nil) (inhibit-message t))
    (dolist (file command-line-args-left)
      (let* ((text (with-temp-buffer (insert-file-contents file) (buffer-string)))
             (count (with-temp-buffer (insert text) (count-lines (point-min) (point-max)))))
        (dotimes (line count)
          (dolist (command '(org-toggle-checkbox org-move-subtree-down))
            (with-temp-buffer
              (insert text) (org-mode) (goto-char (point-min)) (forward-line line)
              (when (if (eq command 'org-toggle-checkbox) (org-at-item-checkbox-p) (org-at-heading-p))
                (push (list file command line (condition-case nil (progn (call-interactively command) (substring-no-properties (buffer-string))) (error 'refused))) all)))))))
    (setq command-line-args-left nil)
    (with-temp-file out (prin1 (nreverse all) (current-buffer)))))
