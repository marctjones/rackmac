;;; dump.el --- Emacs's reading of an Org file, as a tree of positions  -*- lexical-binding: t -*-
;; emacs -Q --batch -l dump.el -f dump-files IN OUT [IN OUT ...]
;; A node is (type begin end contents-begin contents-end post-blank (key value ...) child ...), positions from 0.
;; What stands in a title, an item's tag or a citation's prefix and suffix is given as children too.
(require 'org)
(require 'org-element)

(defconst dump-facts
  '((headline :level :todo-keyword :priority :tags :commentedp)
    (item :bullet :checkbox :counter)
    (plain-list :type)
    (link :type :format)
    (timestamp :type :raw-value)
    (keyword :key :value)
    (node-property :key :value)
    (src-block :language)
    (table :type)
    (table-row :type)
    (special-block :type)
    (drawer :drawer-name)
    (latex-environment)
    (footnote-reference :label :type)
    (footnote-definition :label)
    (citation :style)
    (citation-reference :key)
    (statistics-cookie :value)
    (macro :key)
    (export-snippet :back-end)))

(defun dump-plain (v)
  (cond ((null v) nil) ((stringp v) (substring-no-properties v)) ((consp v) (mapcar #'dump-plain v)) (t v)))
(defun dump-position (v) (and v (1- v)))

(defun dump-children (node)
  (let ((secondary
         (pcase (org-element-type node)
           ('headline (org-element-property :title node))
           ('item (org-element-property :tag node))
           ((or 'citation 'citation-reference)
            (append (org-element-property :prefix node) nil)))))
    (append (and (listp secondary) secondary)
            (org-element-contents node)
            (and (memq (org-element-type node) '(citation citation-reference))
                 (org-element-property :suffix node)))))

(defun dump-node (node)
  (let ((type (org-element-type node)))
    (append
     (list type
           (dump-position (org-element-property :begin node))
           (dump-position (org-element-property :end node))
           (dump-position (org-element-property :contents-begin node))
           (dump-position (org-element-property :contents-end node))
           (or (org-element-property :post-blank node) 0)
           (mapcar (lambda (k) (dump-plain (org-element-property k node))) (cdr (assq type dump-facts))))
     (delq nil (mapcar (lambda (c) (and (not (stringp c)) (not (eq (org-element-type c) 'plain-text)) (dump-node c)))
                       (dump-children node))))))

(defun dump-files ()
  (let ((print-length nil) (print-level nil) (print-escape-newlines t) (coding-system-for-read 'utf-8)
        (coding-system-for-write 'utf-8-unix) (enable-local-variables nil) (max-lisp-eval-depth 100000))
    (while command-line-args-left
      (let ((in (pop command-line-args-left)) (out (pop command-line-args-left)) tree)
        (with-temp-buffer
          (insert-file-contents in)
          (let ((org-inhibit-startup t) (org-mode-hook nil)) (org-mode))
          (setq tree (dump-node (org-element-parse-buffer))))
        (with-temp-file out
          (insert (format ";; Emacs %s, Org %s\n" emacs-version (org-version)))
          (prin1 tree (current-buffer))
          (insert "\n"))))))
