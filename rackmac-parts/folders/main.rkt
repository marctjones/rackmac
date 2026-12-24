#lang rackmac/part
;; The notes in the folders that the person added. It asks for nothing of its own: each call hands it a grant to read each folder, and
;; a row's value is a grant for the one note or folder in it. Hidden files, other files and folders without notes are left out.
(require rackmac/shell racket/string)
(provide start)

(define (start _grants) (provide-service! 'folders list-notes))

;; On a thread of its own, since a disk can be slow.
(define (list-notes folders answer)
  (start-work (lambda () (answer (map top folders))))
  (void))

(define most 5000)       ; notes in one folder that a person added
(define deepest 12)      ; folders in each other, for a link can lead round

(define (top folder)
  (define path (cadr (grant-request folder)))
  (define name (last-of path))
  (with-handlers ([exn:fail? (lambda (_) (panel-item path (list (string-append name " (cannot be read)")) folder '() #t))])
    (define left (box most))
    (panel-item path (list name) folder (rows folder left deepest) #t)))
(define (last-of path)
  (define names (filter (lambda (s) (not (string=? s ""))) (regexp-split #rx"[/\\]" path)))
  (if (null? names) path (car (reverse names))))

;; Folders first, then notes, each by name.
(define (rows folder left depth)
  (define entries (sort (filter (lambda (e) (not (string-prefix? (car e) "."))) (folder-list folder)) string<? #:key (lambda (e) (string-foldcase (car e)))))
  (append
   (for*/list ([e (in-list entries)] #:when (and (eq? (cdr e) 'folder) (positive? depth))
               [row (in-value (inner folder (car e) left (sub1 depth)))] #:when row)
     row)
   (for/list ([e (in-list entries)] #:when (and (eq? (cdr e) 'file) (note? (car e)) (positive? (unbox left))))
     (set-box! left (sub1 (unbox left)))
     (panel-item (car e) (list (car e)) (folder-file folder (car e) 'read) '() #f))))
;; #f for one without notes, or that cannot be read.
(define (inner folder name left depth)
  (with-handlers ([exn:fail? (lambda (_) #f)])
    (define its (folder-subfolder folder name 'read))
    (define below (rows its left depth))
    (and (pair? below) (panel-item name (list name) its below #f))))
(define (note? name) (regexp-match? #px"(?i:[.](?:md|markdown|txt))$" name))
