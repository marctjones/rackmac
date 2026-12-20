#lang racket/base
;; What spell check must not check in a Markdown note (#351): code spans and blocks, link targets,
;; bare URLs written as links, [[wiki links]], #tags, raw HTML, front matter and markup characters.
;; Markdown's Language names this as its `spell-mask` local (lang-markdown-engine.rkt), and
;; spell-engine.rkt reads the local, so Spelling requires nothing of Markdown and leaving Markdown out
;; leaves Spelling checking plain prose.
;;
;; The local is called on the GUI thread with the tab and its snapshot's length; it takes the note's
;; parse from the structure field there (md-doc.rkt), and gives #f when the parse is not of that
;; text. Otherwise it gives the mask: text and its start offset in, the ranges to leave unchecked
;; out, as offsets into the text. The mask runs on the spell worker's thread and reads only the
;; parse, which is immutable.
(require (only-in "md-doc.rkt" current-md-document)
         (only-in "../../../rackmac-markdown/main.rkt" document-text style-runs run-start run-end run-roles
                  run-node link? link-kind))
(provide markdown-spell-mask)

;; Roles whose text is not prose: code, link targets, wiki links, tags, HTML, front matter, and
;; markup characters (fence info strings, list markers).
(define skip-roles '(code code-block link-dest wiki-link tag html front-matter markup))
(define (skip-run? r)
  (or (for/or ([role (in-list (run-roles r))]) (memq role skip-roles))
      (let ([n (run-node r)]) (and (link? n) (memq (link-kind n) '(literal autolink)) #t))))

;; tab b, the length of the text checked -> #f, or (text start -> list of (start . end))
(define (markdown-spell-mask b len)
  (define doc (current-md-document b))
  (and (= (string-length (document-text doc)) len)
       (lambda (text start)
         (for/list ([r (in-list (style-runs doc #:start start #:end (+ start (string-length text))))]
                    #:when (skip-run? r))
           (cons (- (run-start r) start) (- (run-end r) start))))))
