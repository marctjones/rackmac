#lang rackmac/part
;; The notes in the folders that the person added. It asks for nothing of its own: each call hands it a grant to read each folder, and
;; a row's value is a grant for the one file or folder in it. Hidden files, other files and folders without notes are left out; in the folders that are
;; whole only hidden files are, and what macOS shows as one thing, such as a program.
(require rackmac/shell racket/string)
(provide start)

(define (start _grants) (provide-service! 'folders list-notes))

;; On a thread of its own, since a disk can be slow.
(define (list-notes folders whole endings answer)
  (define (note? name) (let ([m (regexp-match #px"[.]([^.]+)$" name)]) (and m (member (string-foldcase (cadr m)) endings) #t)))
  (start-work (lambda () (answer (map (lambda (f) (top f (if (memq f whole) (lambda (_name) #t) note?))) folders))))
  (void))

(define most 5000)       ; files in one folder that a person added
(define deepest 12)      ; folders in each other, for a link can lead round

(define (top folder lists?)
  (define path (cadr (grant-request folder)))
  (define name (last-of path))
  (with-handlers ([exn:fail? (lambda (_) (panel-item path (list (string-append name " (cannot be read)")) folder '() #t))])
    (define left (box most))          ; below zero once there was one too many
    (define its (rows folder lists? left deepest))
    (panel-item path (list name) folder (if (negative? (unbox left)) (cons more-row its) its) #t)))
;; First, since nobody gets to the end of so many. It stands for nothing, and its key is no name that a file can have.
(define more-row (panel-item "/more" (list "Only 5,000 files are shown. This folder has more.") #f '() #f))
(define (last-of path)
  (define names (filter (lambda (s) (not (string=? s ""))) (regexp-split #rx"[/\\]" path)))
  (if (null? names) path (car (reverse names))))

;; Folders first, then files, each by name.
(define (rows folder lists? left depth)
  (define entries (sort (filter (lambda (e) (not (string-prefix? (car e) "."))) (folder-list folder)) string<? #:key (lambda (e) (string-foldcase (car e)))))
  (append
   (for*/list ([e (in-list entries)] #:when (and (eq? (cdr e) 'folder) (positive? depth) (not (negative? (unbox left))) (not (regexp-match? one-thing (car e))))
               [row (in-value (inner folder (car e) lists? left (sub1 depth)))] #:when row)
     row)
   (for*/list ([e (in-list entries)] #:when (and (eq? (cdr e) 'file) (lists? (car e)) (not (negative? (unbox left))))
                [_ (in-value (set-box! left (sub1 (unbox left))))] #:unless (negative? (unbox left)))
     (panel-item (car e) (list (car e)) (folder-file folder (car e) 'read) '() #f))))
(define one-thing #px"(?i:[.](?:app|bundle|framework|photoslibrary|xcodeproj))$")
;; #f for one without any, or that cannot be read.
(define (inner folder name lists? left depth)
  (with-handlers ([exn:fail? (lambda (_) #f)])
    (define its (folder-subfolder folder name 'read))
    (define below (rows its lists? left depth))
    (and (pair? below) (panel-item name (list name) its below #f))))
