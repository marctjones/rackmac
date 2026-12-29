(defun say-count (from to)
  "Say how many words are selected."
  (interactive "r")
  (message "%d words" (count-words from to)))
