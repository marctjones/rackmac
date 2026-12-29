(add-hook 'text-mode-hook
          (lambda ()
            (font-lock-add-keywords nil '(("\\bTODO\\b" 0 'error prepend)))))
