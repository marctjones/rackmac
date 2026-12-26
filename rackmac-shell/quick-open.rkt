#lang racket/base
;; Quick Open (rackmac #898): a note in the folders that the person added, found by its name, and opened.
(require racket/list racket/path
         (only-in "../rally/rally/main.rkt" call-soon)
         "../rackmac-kernel/main.rkt" "entries.rkt" "files.rkt" "folders.rkt" "keys.rkt" "menus.rkt" "picker.rkt")
(provide quick-open)

(define (path-of file) (string->path (cadr (grant-request file))))
(define (title-of path) (path->string (path-replace-extension (file-name-from-path path) #"")))
;; The folder under the one that was added, so two notes of the same name can be told apart. #f at the top of that folder.
(define (where-of path)
  (define-values (folder _name) (added-folder-of path))
  (define dir (and folder (let-values ([(base _n _d) (split-path path)]) base)))
  (and dir folder (not (equal? (simple-form-path dir) (simple-form-path folder)))
       (path->string (find-relative-path folder dir))))

(define (offer!)
  (call-with-notes!
   (lambda (files)
     (call-soon
      (lambda ()
        (define notes (for/list ([g (in-list files)]) (path-of g)))
        (pick! (pick-request "Notes" "Quick Open" #f
                             (for/list ([path (in-list notes)] [i (in-naturals)])
                               (candidate i (title-of path) (where-of path) #f))
                             #f "")
               (lambda (answer)
                 (when answer (void (open-file! (list-ref notes (candidate-key answer))))))))))))

(define-command (quick-open)
  #:title "&Quick Open\u2026" #:help "Opens a note in your folders by its name." #:repeatable? #f
  #:applies (lambda (_ctx) (any-notes-folder?))
  (call-soon offer!))
(void (register! 'menu-item 'quick-open (menu-item 'quick-open 'file 10 20))
      (register! 'key-binding (key-chord "Mod+Shift+O") (invocation-template 'quick-open '())))
