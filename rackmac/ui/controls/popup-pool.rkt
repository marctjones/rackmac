#lang racket/base
;; Popup menus that are used again rather than made per click. On Windows racket/gui gives each popup-menu% a
;; native menu (CreatePopupMenu) and never destroys it, so a popup made for every right-click, chooser or
;; Show Definition kept one USER handle for the life of the process (#725; the menu bar's version was #704).
;; `fresh-popup-menu` hands out an empty popup-menu%: one that was shown and has closed since, else a new one.
;; A popup is only taken back after it closes (its popdown-callback), so a menu still open, or one built and
;; never shown (a test reading its items), is never emptied under its reader. Items hold no native handle.
(require racket/class racket/gui/base)
(provide fresh-popup-menu popup-closed! popup-pool-size)

(define closed '())   ; popups shown and closed since, free to use again

(define (fresh-popup-menu)
  (define m
    (if (pair? closed)
        (begin0 (car closed) (set! closed (cdr closed)))
        (new popup-menu% [popdown-callback (lambda (m e) (popup-closed! m))])))
  (for ([i (in-list (send m get-items))]) (send i delete))
  m)

;; racket/gui calls this when the popup closes, whether an item was chosen or not; tests call it as the GUI would
(define (popup-closed! m) (unless (memq m closed) (set! closed (cons m closed))))

;; for tests: how many closed popups wait to be used again
(define (popup-pool-size) (length closed))
