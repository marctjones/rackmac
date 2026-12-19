#lang racket/base
;; Quick Open's project search (core): every file under the current document's project root (the enclosing
;; git repo, else the document's folder), offered in the picker. commands.rkt's Quick Open runs it, and the
;; Library's own Quick Open (library/folders.rkt, #290 lib-quick-open) falls back on it before any Library
;; folder has been added. Here rather than in commands.rkt so the Library needs nothing from commands.rkt
;; (fast path §4: it is `base` at Closing, and Library must not depend on it).
(require racket/class racket/path "editor.rkt" "picker.rkt")
(provide project-root quick-open-fallback!)

;; The enclosing git repo of the current document's folder (or of the current directory for a document
;; with no file), else that folder.
(define (project-root)
  (define b (current-buffer))
  (define start (if (send b get-path)
                    (let-values ([(base n d?) (split-path (send b get-path))]) base)
                    (current-directory)))
  (or (let loop ([d (simplify-path start)])
        (cond [(directory-exists? (build-path d ".git")) d]
              [else (define-values (base n dir?) (split-path d))
                    (and (path? base) (loop base))]))
      start))

(define skipped-dirs '(".git" "node_modules" "compiled" ".svn" ".hg" "__pycache__"))

;; At most 20000 files and 2.5 s of listing, so a huge folder cannot stall the app.
(define (quick-open-fallback!)
  (define root (project-root))
  (cond
    [(member (path->string (simplify-path root)) (list "/" (path->string (find-system-path 'home-dir))))
     (message "Quick Open needs a project folder: open a file inside one first.")]
    [else
     (define started (current-inexact-milliseconds))
     (define files
       (for/list ([p (in-directory root (lambda (d) (not (member (path->string (file-name-from-path d)) skipped-dirs))))]
                  [_ (in-range 20000)]
                  #:when (and (file-exists? p)
                              (< (- (current-inexact-milliseconds) started) 2500)))
         (path->string (find-relative-path root p))))
     (define choice (pick (format "Quick Open — ~a" root) (for/list ([f files]) (list f "" f))))
     (when choice (set-current-buffer! (open-file! (build-path root choice))))]))
