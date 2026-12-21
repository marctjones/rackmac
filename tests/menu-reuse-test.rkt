#lang racket/base
;; The bar is updated in place (frame.rkt's apply-menu-model!): each top menu and submenu is one racket/gui
;; menu% for the life of the window. On Windows a menu% that is thrown away keeps its USER handle (racket/gui
;; removes it without DestroyMenu), so a bar rebuilt per change leaked handles until the process hit 10,000 and
;; crashed. Here: switching between kinds of tab many times, and a command coming and going, make no new menus
;; after the first round. The Windows CI job also counts the handles themselves (rackmac/smoke.rkt's handles line).
(require "no-front.rkt")   ; first: GUI tests must never take keyboard focus
(require "isolated-home.rkt")
(require rackunit racket/class racket/gui/base
         "../rackmac/editor.rkt" "../rackmac/frame.rkt" "../rackmac/command.rkt" "../rackmac/owner.rkt"
         "../rackmac/app.rkt" "builtins.rkt")

(define f (make-main-frame))
(define bar (send f get-menu-bar))

;; every native window inside the frame now (each canvas and panel is one on Windows; the toolbar's buttons are
;; canvases, #757)
(define windows-seen (make-hasheq))
(define (walk-windows! w)
  (hash-set! windows-seen w #t)
  (when (is-a? w area-container<%>) (for ([c (in-list (send w get-children))]) (walk-windows! c))))

;; every menu% reachable from the bar now, top menus and submenus
(define seen (make-hasheq))
(define (walk! m)
  (hash-set! seen m #t)
  (for ([i (in-list (send m get-items))] #:when (is-a? i menu%)) (walk! i)))
(define (note-menus!)
  (for ([m (in-list (send bar get-items))]) (walk! m))
  (walk-windows! f))

;; a command in its own menu, registered as a throwaway extension so it can go away again
(define probe-ext #f)
(define (add-probe!)
  (set! probe-ext (make-extension 'menu-reuse-probe))
  (parameterize ([current-extension probe-ext])
    (register-command! 'menu-reuse-probe void #:menu "Probe Menu" #:menu-order 1)))
(define (remove-probe!) (unload-extension! probe-ext))

(define (close-all!) (for ([b (in-list (visible-buffers))]) (kill-buffer! b)))
;; three tabs of different kinds, made once: the rounds switch between them (a tab opened makes its view, which
;; is not what this counts)
(close-all!)
(define tabs (list (new-buffer! "note.md" #:mode 'markdown-mode) (new-buffer! "code.rkt" #:mode 'racket-mode)
                   (new-buffer! "plain.txt" #:mode 'text-mode)))
(define (round!)
  (for ([b (in-list tabs)]) (set-current-buffer! b) (note-menus!))
  (add-probe!) (note-menus!)
  (remove-probe!) (note-menus!))

(test-case "switching tabs and a command coming and going make no new menus or windows after the first round"
  (round!)
  (define after-first (hash-count seen))
  (define windows-after-first (hash-count windows-seen))
  (check-true (> after-first 3) "the bar has menus")
  (for ([_ (in-range (string->number (or (getenv "MENU_REUSE_ROUNDS") "100")))]) (round!))
  (check-equal? (hash-count seen) after-first "no menu% was made again")
  (check-equal? (hash-count windows-seen) windows-after-first "no canvas or panel was made again (the toolbar's rows are kept)")
  (check-eq? (menu-for-title "File") (for/first ([m (in-list (send bar get-items))]
                                                 #:when (equal? (send m get-label) "File")) m)))

(test-case "a menu that left the bar comes back as the same object"
  (close-all!)
  (add-probe!)
  (define probe (menu-for-title "Probe Menu"))
  (check-true (is-a? probe menu%))
  (remove-probe!)
  (check-false (menu-for-title "Probe Menu"))
  (add-probe!)
  (check-eq? (menu-for-title "Probe Menu") probe)
  (remove-probe!))
