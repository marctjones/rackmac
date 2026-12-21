#lang racket/base
;; File > Open Recent… (#275): the recent-files store (#274) as a choice the palette asks for, and
;; File > Clear Recent Files. GUI-free.
;;
;; On racket/gui this was a submenu rebuilt each time it opened. Rally's menu bar has no submenus yet
;; (marctjones/rally#79), so Open Recent asks in the palette until it does: tech-debt rackmac#797.
(require racket/list racket/path
         "recents.rkt" "../../command.rkt" "../../editor.rkt")
(provide open-recent-items)

;; The sidebar's own Recent list shows the last 10 (the old UI design); Open Recent matches it.
;; The store itself keeps up to 50 for that list, the start screen and search to draw on.
(define shown-count 10)

;; The rows of the choice: (list label folder path), the files still on disk, most recent first.
(define (open-recent-items)
  (define es (filter (lambda (e) (file-exists? (recent-entry-path e))) (recent-entries shown-count)))
  (for/list ([e (in-list es)])
    (define p (recent-entry-path e))
    (list (entry-label e es) (let ([d (path-only p)]) (if d (path->string d) "")) p)))

(define-command (open-recent [path (ask-choice "Open Recent" open-recent-items #:describe "a recent file")])
  #:icon "open"
  #:aliases ("recent files" "open recent file" "reopen")
  #:help "Open a file you opened recently."
  #:title "Open Recent…" #:menu "File" #:menu-order 13
  #:when (lambda () (pair? (recent-entries 1)))
  (set-current-buffer! (open-file! path)))

(define-command (clear-recent-files-command)
  #:icon "close"
  #:aliases ("clear recent files" "forget recent files")
  #:help "Forget the files you opened recently."
  #:title "Clear Recent Files" #:menu "File" #:menu-order 14
  #:when (lambda () (pair? (recent-entries 1)))
  (clear-recent-files!))
