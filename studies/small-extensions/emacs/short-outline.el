(advice-add 'org-imenu-get-tree :around
            (lambda (next)
              (let ((org-imenu-depth 2)) (funcall next))))
