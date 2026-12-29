(defun insert-date ()
  "Put today's date where point is."
  (interactive)
  (insert (format-time-string "%Y-%m-%d")))
(global-set-key (kbd "C-c d") #'insert-date)
