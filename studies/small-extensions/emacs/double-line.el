(defun double-line ()
  "Write the line of point once more below it."
  (interactive)
  (let ((line (buffer-substring (line-beginning-position) (line-end-position))))
    (save-excursion
      (end-of-line)
      (insert "\n" line))))
(global-set-key (kbd "C-c l") #'double-line)
