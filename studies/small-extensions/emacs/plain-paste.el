(advice-add 'insert-for-yank :around
            (lambda (next words)
              (funcall next (string-replace "\u00A0" " " words))))
