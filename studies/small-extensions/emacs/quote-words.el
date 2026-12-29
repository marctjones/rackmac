(defun quote-words (from to)
  "Put quotation marks round the selected words."
  (interactive "r")
  (insert "“" (delete-and-extract-region from to) "”"))
