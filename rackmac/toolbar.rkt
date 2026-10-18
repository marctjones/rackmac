#lang racket/base
;; The toolbar registry (no GUI). Items name commands; the window draws them as buttons.
;; Items are grouped (a gap between groups), can be limited to a Language (and its
;; children, like keymaps), and are unloaded with the extension that added them.
(require racket/list "owner.rkt" "hook.rkt" "mode.rkt" "definition-site.rkt")
(provide (struct-out toolbar-item) add-toolbar-item! remove-toolbar-item!
         toolbar-items toolbar-items-for toolbar-groups
         set-toolbar-layout! toolbar-layout-added toolbar-layout-hidden toolbar-remove-handler)

;; group: a symbol; groups appear in the order they were first used. end?: pushed to the
;; right-hand end of the bar (e.g. "Search commands"). items: #f for an ordinary button that
;; runs `command`, or a list of other command names (#336's Heading button: Heading 1-3, Body
;; Text) shown in a popup-menu% below the button instead, with `command` naming a backing
;; command used only for the button's title, hover hint and #:when. label: #f to derive the
;; button's letter tile from the command's own title when it has no #:icon, or an explicit
;; short override (colliding titles otherwise give the same tile, e.g. "Bold" and "Bulleted
;; List" both start with B; docs/UI-DESIGN.md #332 tracks real icons for these). document?: #t
;; (the default) for a tool that works on a document, so it is left off the bar while the start
;; screen shows and nothing is open; #f for one that makes sense then too (New Note, Open,
;; Command Palette). Hidden rather than dimmed: a row of dead buttons looks broken.
(struct toolbar-item (command group mode end? items label document?) #:transparent)

(define items '())          ; in insertion order
(define groups '())         ; group symbols, first-use order

(define (toolbar-items) items)
(define (toolbar-groups) groups)

(define (changed!) (run-hook 'toolbar-changed))

;; The person's layout (<config>/toolbar.rkt, read by rackmac/toolbar-file.rkt): buttons they added
;; and buttons they hid, each (cons command language-or-#f). An overlay that toolbar-items-for
;; applies, never a change to the registry, so reloading the file cannot disturb what extensions
;; added (whose undo puts back the list as it was). A hidden (command . #f) hides that command's
;; button in every Language; an added one goes in a group of its own after the others.
(define layout-added '())
(define layout-hidden '())
;; What a button's Remove from Toolbar does: command -> any, or #f for no such item (the window
;; offers it only once rackmac/toolbar-file.rkt, which writes the layout, has set this).
(define toolbar-remove-handler (make-parameter #f))
(define (toolbar-layout-added) layout-added)
(define (toolbar-layout-hidden) layout-hidden)
(define (set-toolbar-layout! added hidden)
  (set! layout-added added)
  (set! layout-hidden hidden)
  (changed!))

;; Adding the same command again (for the same mode) replaces it rather than duplicating.
;; add-toolbar-item! is a macro over add-toolbar-item!* (definition-site.rkt): a call records where
;; it was written, for Show Definition; used as a value it is the function.
(define (add-toolbar-item!* command #:group [group 'main] #:mode [mode #f] #:end? [end? #f]
                            #:items [popup-items #f] #:label [label #f] #:document? [document? #t]
                            #:site [site #f])
  (unless (symbol? command) (raise-argument-error 'add-toolbar-item! "symbol?" command))
  (define old items)
  (define old-groups groups)
  (define it (toolbar-item command group mode end? popup-items label (and document? #t)))
  (set! items (append (filter (lambda (x) (not (and (eq? (toolbar-item-command x) command)
                                                    (eq? (toolbar-item-mode x) mode))))
                              items)
                      (list it)))
  (unless (memq group groups) (set! groups (append groups (list group))))
  (define key (cons command mode))
  (define old-site (set-site! 'toolbar-item key (or site (extension-site))))
  (register-undo! 'toolbar (lambda () (restore-site! 'toolbar-item key old-site)
                             (set! items old) (set! groups old-groups) (changed!)))
  (changed!))
(define-site-alias add-toolbar-item! add-toolbar-item!*)

(define (remove-toolbar-item! command #:mode [mode #f])
  (define old items)
  (set! items (filter (lambda (x) (not (and (eq? (toolbar-item-command x) command)
                                            (eq? (toolbar-item-mode x) mode))))
                      items))
  (register-undo! 'toolbar (lambda () (set! items old) (changed!)))
  (changed!))

;; The items to show for a document in `mode-name`: global ones plus those for the mode or
;; any of its parents, ordered by group, with end? items last. Returns a list of groups,
;; each a list of items (empty groups dropped). With #:document? #f (no document showing),
;; only the items that apply without one.
(define (toolbar-items-for mode-name #:document? [document? #t])
  (define chain (map mode-name* (mode-chain mode-name)))
  (define (applies? mode) (or (not mode) (memq mode chain)))
  (define (hidden? command mode)
    (for/or ([h (in-list layout-hidden)])
      (and (eq? (car h) command) (or (not (cdr h)) (eq? (cdr h) mode)))))
  (define registered
    (filter (lambda (x) (and (applies? (toolbar-item-mode x))
                             (or document? (not (toolbar-item-document? x)))
                             (not (hidden? (toolbar-item-command x) (toolbar-item-mode x)))))
            items))
  ;; the person's own buttons: each once, not one the bar already shows, never without a document
  (define added
    (if document?
        (for/fold ([acc '()] #:result (reverse acc)) ([a (in-list layout-added)])
          (if (or (not (applies? (cdr a)))
                  (memq (car a) (map toolbar-item-command registered))
                  (memq (car a) (map toolbar-item-command acc)))
              acc
              (cons (toolbar-item (car a) layout-group (cdr a) #f #f #f #t) acc)))
        '()))
  (define visible (append registered added))
  (define (in-group g end?) (filter (lambda (x) (and (eq? (toolbar-item-group x) g) (eq? (toolbar-item-end? x) end?))) visible))
  (define gs (if (memq layout-group groups) groups (append groups (list layout-group))))
  (filter pair? (append (for/list ([g gs]) (in-group g #f))
                        (for/list ([g gs]) (in-group g #t)))))

(define layout-group 'yours)       ; the group the person's own buttons go in

(define (mode-name* m) (mode-name m))
