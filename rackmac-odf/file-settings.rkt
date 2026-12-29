#lang racket/base
;; The settings of an OpenDocument file, settings.xml, by their names.
(require racket/contract/base racket/string "../rackmac-docx/office-file.rkt" "../rackmac-docx/xml.rkt" "package.rkt")
(provide
 (contract-out
  [file-setting (-> office-file? string? (or/c #f string?))]
  [recommends-reading? (-> office-file? boolean?)]))      ; whether its author wants it opened to be read

(define (file-setting f name)
  (define root (with-handlers ([exn:fail? (lambda (_) #f)]) (office-tree f "settings.xml")))
  (define sets (and root (element root 'office:settings)))
  (for*/first ([set (in-list (if sets (filter x? (x-kids sets)) '()))] [item (in-list (filter x? (x-kids set)))] #:when (equal? (x-attr item 'config:name) name))
    (string-trim (x-text item))))
(define (recommends-reading? f) (equal? (file-setting f "LoadReadonly") "true"))
