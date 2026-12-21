#lang racket/base
;; What a confined unit may read while it is loaded, beside its own folder: Racket's own collections, and the files the
;; module name resolver reads to find a collection. The kernel is attached (loader.rkt), never read. A package's folder,
;; linked or installed, is not here: which libraries a confined unit may use is an allow-list (docs/TRUST.md §11).
(require (only-in setup/dirs find-config-dir))
(provide library-folders resolver-files resolver-probes)

(define (complete p) (simplify-path (path->complete-path p)))
(define (library-folders)
  (map complete (append (filter path? (current-library-collection-paths))
                        (filter complete-path? (filter path? (current-compiled-file-roots))))))
(define (resolver-files)
  (map complete (cons (build-path (find-config-dir) "config.rktd") (filter path? (current-library-collection-links)))))
;; Asked about and never opened: with no folder for this version in the add-on folder, Racket looks for this one.
(define (resolver-probes) (list (complete (build-path (find-system-path 'addon-dir) "other-version"))))
