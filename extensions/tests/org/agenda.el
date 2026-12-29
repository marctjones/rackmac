;;; agenda.el --- What Emacs's agenda says of a file  -*- lexical-binding: t -*-
;; emacs -Q --batch -l agenda.el -f run IN OUT
;; IN: a list of (text span start matches). OUT: for each a list of today and its number, the agenda's lines as (day time words heading), the headings of the list of tasks, and for each match the titles it finds.
(require 'org) (require 'org-agenda) (require 'cl-lib)
(setq org-element-use-cache nil)   ; with it, 9.6 now and then leaves out all deadlines of a file
(defvar org-agenda-use-time-grid) (defvar org-agenda-show-current-time-in-grid)
(defun plain (x) (and x (substring-no-properties x)))
(defun lines ()
  (with-current-buffer org-agenda-buffer-name
    (goto-char (point-min))
    (let (all)
      (while (not (eobp))
        (let ((m (get-text-property (point) 'org-hd-marker)))
          (when m
            (push (list (get-text-property (point) 'day) (get-text-property (point) 'time-of-day) (string-trim (plain (or (get-text-property (point) 'extra) "")))
                        (with-current-buffer (marker-buffer m) (save-excursion (goto-char m) (plain (org-get-heading t t t t)))))
                  all)))
        (forward-line 1))
      (nreverse all))))
(defun one (it file)
  (with-temp-file file (insert (nth 0 it)))
  (let ((org-agenda-files (list file)) (inhibit-message t))
    (prog1
        (list (list (format-time-string "%Y-%m-%d") (org-today))
              (let ((org-agenda-use-time-grid nil) (org-agenda-span (nth 1 it)) (org-agenda-start-on-weekday nil)) (org-agenda-list nil (nth 2 it)) (lines))
              (progn (org-todo-list) (mapcar (lambda (l) (nth 3 l)) (lines)))
              (mapcar (lambda (m) (condition-case e (org-map-entries (lambda () (substring-no-properties (org-get-heading t t t t))) m 'agenda 'archive 'comment) (error (format "error: %s" (error-message-string e)))))
                      (nth 3 it)))
      (dolist (b (buffer-list)) (when (buffer-file-name b) (with-current-buffer b (set-buffer-modified-p nil)) (kill-buffer b))))))
(defun run ()
  (let* ((in (nth 0 command-line-args-left)) (out (nth 1 command-line-args-left)) (dir (make-temp-file "agenda" t))
         (all (with-temp-buffer (insert-file-contents in) (read (current-buffer)))) (k 0) (results nil) (standard-output t))
    (setq command-line-args-left nil)
    (let ((print-escape-newlines t))
      (dolist (it all) (setq k (1+ k)) (push (prin1-to-string (one it (expand-file-name (format "f%d.org" k) dir))) results)))
    (with-temp-file out (insert "(\n" (mapconcat #'identity (nreverse results) "\n") "\n)\n"))
    (delete-directory dir t)))
