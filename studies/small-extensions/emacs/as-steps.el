(defun as-steps (from to)
  "Put a number before each selected line."
  (interactive "r")
  (let ((n 0))
    (insert (mapconcat (lambda (line) (format "%d. %s" (setq n (1+ n)) line))
                       (split-string (delete-and-extract-region from to) "\n")
                       "\n"))))
