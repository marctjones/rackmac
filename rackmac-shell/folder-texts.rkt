#lang racket/base
;; The texts in a folder that a person picked to search, which need not be one of notes (rackmac #897): every file that is a text, in it and in the folders
;; inside it. Folders that programs fill, and what is hidden, are left out.
(require racket/contract/base racket/list
         "../rackmac-kernel/main.rkt" (only-in "../rackmac-kernel/part/kernel.rkt" file-facts file-read folder-file folder-list folder-subfolder)
         (only-in "../rally/rally/platform/files.rkt" cloud-only?) (only-in "../rackmac-sheets/encoding.rkt" utf-8->text))
(provide (contract-out
          ;; proc: is given a grant for each file and its text, by name, those of a folder before those of the folders in it. go-on?: is asked before each; when it says no,
          ;; nothing more is read. Gives whether there were more files than are looked at. For a thread of its own.
          [for-each-text (-> grant? (-> boolean?) (-> grant? string? any) boolean?)]))

(define most-files 20000)
(define deepest 20)                  ; a link can lead round
(define most-bytes 2000000)
(define filled-by-programs '("compiled" "node_modules"))
;; By the name, so that they need not be read to be known as no text.
(define no-text #px"(?i:[.](?:png|jpe?g|gif|bmp|tiff?|heic|webp|ico|icns|pdf|docx?|xlsx?|pptx?|od[tsp]|pages|numbers|key|zip|gz|tgz|7z|rar|dmg|iso|exe|dll|so|dylib|o|zo|class|jar|mp3|mp4|m4a|mov|avi|wav|ttf|otf|woff2?|sqlite|db))$")

(define (for-each-text folder go-on? proc)
  (define left (box most-files))
  (let look ([folder folder] [depth deepest])
    (define entries
      (sort (filter (lambda (e) (not (regexp-match? #rx"^[.]" (car e)))) (with-handlers ([exn:fail? (lambda (_) '())]) (folder-list folder))) string<? #:key (lambda (e) (string-foldcase (car e)))))
    (define-values (folders files) (partition (lambda (e) (eq? (cdr e) 'folder)) entries))
    (for ([f (in-list files)] #:when (and (positive? (unbox left)) (not (regexp-match? no-text (car f))) (go-on?)))
      (set-box! left (sub1 (unbox left)))
      (define found (text-in folder (car f)))
      (when found (proc (car found) (cdr found))))
    (when (positive? depth)
      (for ([f (in-list folders)] #:when (and (positive? (unbox left)) (go-on?) (not (member (car f) filled-by-programs))))
        ;; one that leads out of the folder that was picked is refused
        (define inner (with-handlers ([exn:fail? (lambda (_) #f)]) (folder-subfolder folder (car f) 'read)))
        (when inner (look inner (sub1 depth))))))
  (zero? (unbox left)))

;; (cons grant text). #f for one that is too large, no text, gone, or only in the cloud: reading that would fetch it.
(define (text-in folder name)
  (with-handlers ([exn:fail? (lambda (_) #f)])
    (define file (folder-file folder name 'read))
    (define facts (file-facts file))
    (and facts (<= (hash-ref facts 'size) most-bytes) (not (cloud-only? (cadr (grant-request file))))
         (let* ([bytes (file-read file)] [text (and (not (regexp-match? #rx#"\0" bytes)) (utf-8->text bytes))]) (and text (cons file text))))))
