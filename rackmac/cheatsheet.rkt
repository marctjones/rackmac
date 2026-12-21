#lang racket/base
;; A shortcut table for both platforms, generated from the command registry. Used for the
;; README (a test keeps them identical) and, later, the in-app cheat sheet.
(require racket/list racket/string "command.rkt" "keymap.rkt" "platform.rkt"
         (only-in "buffer.rkt" region-keymap-entries region-label))
(provide shortcut-rows region-shortcut-rows shortcuts-markdown)

(define menu-order '("File" "Edit" "Format" "View" "Tools" "Help" #f))

(define (show plat name)
  (define strs (default-key-strings name plat))
  (if (null? strs)
      "—"
      (parameterize ([current-platform plat])
        (string-join (map (lambda (s) (key-sequence->string (parse-key-sequence s))) strs) ", "))))

;; (list menu title mac-keys windows-keys) for every command that has a default key.
(define (shortcut-rows)
  (define cs (filter (lambda (c) (or (pair? (default-key-strings (command-name c) 'mac))
                                     (pair? (default-key-strings (command-name c) 'windows))))
                     (all-commands)))
  (define (menu-rank c) (or (index-of menu-order (command-menu c)) 99))
  (for/list ([c (sort cs (lambda (a b) (or (< (menu-rank a) (menu-rank b))
                                          (and (= (menu-rank a) (menu-rank b))
                                               (< (command-menu-order a) (command-menu-order b))))))])
    (list (or (command-menu c) "Editing") (command-title c)
          (show 'mac (command-name c)) (show 'windows (command-name c)))))


;; The keys a text region binds (bind-key! #:region: Tab in a list), which only apply while the caret is in
;; one: (list where title mac-keys windows-keys command-name), where being the region's label ("In a list").
;; Not in shortcuts-markdown, whose table is the README's (the always-on defaults).
(define (region-shortcut-rows)
  (define (keys-text plat seqs)
    (parameterize ([current-platform plat])
      (string-join (map key-sequence->string seqs) ", ")))
  (define found   ; (list where name key-sequence), once each (a region has a keymap per Language)
    (remove-duplicates
     (for*/list ([e (in-list (region-keymap-entries))] [b (in-list (keymap-bindings (caddr e)))])
       (list (region-label (car e)) (cadr b) (car b)))))
  (define groups (group-by (lambda (f) (cons (car f) (cadr f))) found))
  (define rows
    (for/list ([g (in-list groups)])
      (define c (find-command (cadr (car g))))
      (define seqs (map caddr g))
      (list (car (car g)) (if c (command-title c) (symbol->string (cadr (car g))))
            (keys-text 'mac seqs) (keys-text 'windows seqs) (cadr (car g)))))
  (sort rows (lambda (a b) (or (string<? (car a) (car b))
                               (and (string=? (car a) (car b)) (string<? (cadr a) (cadr b)))))))

(define (shortcuts-markdown)
  (string-append
   "| Menu | Command | macOS | Windows and Linux |\n|---|---|---|---|\n"
   (string-join (for/list ([r (shortcut-rows)])
                  (format "| ~a | ~a | ~a | ~a |" (first r) (second r) (third r) (fourth r)))
                "\n")
   "\n"))
