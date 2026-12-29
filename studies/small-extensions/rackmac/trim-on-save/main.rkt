#lang rackmac/part
(require rackmac/documents rackmac/text)
(wrap-command! 'save
  (lambda (next ctx)
    (define document (context-document ctx))
    (define now (call-service 'documents 'read document))
    (when (document? (snapshot-value now))
      (define ends (regexp-match-positions* #px"[ \t]+(?=\n|$)" (rope->string (document-text (snapshot-value now)))))
      (define edits (for/list ([end (in-list ends)]) (list (car end) (cdr end) "")))
      (call-service 'documents 'commit-one document (snapshot-version now) (text-change (snapshot-value now) edits) (hasheq 'label "Trim")))
    (next ctx)))
