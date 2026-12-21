#lang racket/base
;; The Settings dialog on Rally (rackmac/ui/settings-rally.rkt, issue #666): the checks of
;; settings-dialog-test.rkt, made headless (no window), by keys and clicks on one Rally tree.
(require "rally-window.rkt")   ; first: Rally's headless host, the app's window on it and its loop
(require "isolated-home.rkt")   ; second: before any ../rackmac module reads a setting
(require rackunit racket/class racket/list
         "../rackmac/settings.rkt" "../rackmac/hook.rkt" "../rackmac/command.rkt"
         "../rackmac/editor.rkt" "../rackmac/ext/base/commands.rkt" "../rackmac/appearance.rkt"
         "../rackmac/ui/settings-rally.rkt"
         "../rally/element.rkt" "../rally/root.rkt" "../rally/geom.rkt" "../rally/accessibility.rkt"
         "../rally/controls/simple.rkt" "../rally/elements/text-field.rkt" "../rally/controls/choice.rkt"
         "../rally/elements/scroll-area.rkt" "../rally/controls/menu.rkt" (only-in "../rally/elements/button.rkt" button-text)
         "../rally/theme/default.rkt" "../rally/host/headless.rkt"
         (only-in "../rackmac/definition-site.rkt" definition-opener first-definition-site set-site! restore-site!))

(define-setting st-rally-bool #:contract boolean? #:default #f #:category "Dialog Test" #:doc "A checkbox row.")
(define-setting st-rally-choice #:contract (lambda (v) (and (memq v '(a b c)) #t)) #:default 'a
  #:category "Dialog Test" #:choices '((a . "Alpha") (b . "Beta") (c . "Gamma")) #:doc "A choice row.")
(define-setting st-rally-number #:contract exact-nonnegative-integer? #:default 3 #:category "Dialog Test"
  #:doc "A number row.")
(define-setting st-rally-string #:contract string? #:default "hi" #:category "Dialog Test" #:doc "A text row.")

(define (open #:close [close void] #:edit [edit void] #:height [h 600])
  (define tree (settings-view #:close close #:edit-as-code edit))
  (values tree (make-headless tree #:width 520 #:height h #:theme light-theme)))
(define (row tree name) (findf (lambda (e) (eq? (element-key e) name)) (element-descendants tree)))
(define (click! hl el)
  (define b (element-absolute-bounds el))
  (scroll-into-view! hl el)
  (let ([b (element-absolute-bounds el)]) (headless-click! hl (+ (rect-x b) 8) (+ (rect-y b) (/ (rect-h b) 2)))))
(define (scroll-into-view! hl el)
  (define sv (findf scroll-area? (element-ancestors el)))
  (when sv
    (scroll-area-scroll-to! sv (- (rect-y (element-absolute-bounds el)) (rect-y (element-absolute-bounds sv))
                                  (- (scroll-area-offset sv))))
    (headless-frame! hl)))
(define (focus! hl el) (root-focus! (headless-root hl) el) (headless-frame! hl))
(define (type! hl s) (for ([c s]) (headless-key! hl c)))
(define (select-all-and-type! hl el s)
  (focus! hl el) (headless-key! hl #\a #:mods (list (if (eq? (system-type 'os) 'macosx) 'meta 'control))) (type! hl s))

(test-case "every registered setting has a row, of the right control"
  (define-values (tree hl) (open))
  (for ([s (in-list (all-settings))])
    (check-not-false (row tree (setting-name s)) (format "~a has a row" (setting-name s))))
  (check-true (checkbox? (row tree 'st-rally-bool)))
  (check-true (choice? (row tree 'st-rally-choice)))
  (check-true (text-field? (row tree 'st-rally-number)))
  (check-true (text-field? (row tree 'st-rally-string)))
  (check-true (choice? (row tree 'editor-theme)) "a #:choices setting is a chooser"))

(define (flatten-groups n)
  (append (if (eq? (car n) 'group) (list n) '()) (append-map flatten-groups (fifth n))))

(test-case "rows are grouped by category, each a named group in the accessibility tree"
  (define-values (tree hl) (open))
  (check-not-false (member "Dialog Test" (map second (flatten-groups (accessibility-tree tree)))))
  (check-not-false (member "Appearance" (map second (flatten-groups (accessibility-tree tree))))))

(test-case "a checkbox applies its setting live"
  (define-values (tree hl) (open))
  (click! hl (row tree 'st-rally-bool))
  (check-true (setting-ref 'st-rally-bool))
  (headless-key! hl #\space)
  (check-false (setting-ref 'st-rally-bool)))

(test-case "a chooser applies its setting live, by value not by label"
  (define-values (tree hl) (open))
  (define c (row tree 'st-rally-choice))
  (click! hl c)
  (headless-key! hl 'down) (headless-key! hl 'enter)
  (check-eq? (setting-ref 'st-rally-choice) 'b))

(test-case "a text field applies on Enter, not on every keystroke"
  (define-values (tree hl) (open))
  (define tf (row tree 'st-rally-string))
  (scroll-into-view! hl tf)
  (select-all-and-type! hl tf "bye")
  (check-equal? (setting-ref 'st-rally-string) "hi" "not yet")
  (headless-key! hl 'enter)
  (check-equal? (setting-ref 'st-rally-string) "bye"))

(test-case "a number field parses on Enter; a bad or refused value is reported and the field put back"
  (define-values (tree hl) (open))
  (define tf (row tree 'st-rally-number))
  (scroll-into-view! hl tf)
  (select-all-and-type! hl tf "7") (headless-key! hl 'enter)
  (check-equal? (setting-ref 'st-rally-number) 7)
  (define seen #f)
  (parameterize ([error-reporter (lambda (who e) (set! seen (list who e)))])
    (select-all-and-type! hl tf "seven") (headless-key! hl 'enter))
  (check-equal? (setting-ref 'st-rally-number) 7)
  (check-regexp-match #rx"is not a number" (cadr seen))
  (check-equal? (text-field-value tf) "7" "the field snaps back")
  (parameterize ([error-reporter (lambda (who e) (set! seen (list who e)))])
    (select-all-and-type! hl tf "-5") (headless-key! hl 'enter))
  (check-equal? (setting-ref 'st-rally-number) 7)
  (check-regexp-match #rx"does not satisfy its contract" (cadr seen))
  (check-equal? (text-field-value tf) "7"))

(test-case "Edit as Code and Close; Return and Escape close when nothing else takes them"
  (define closed 0) (define edited 0)
  (define-values (tree hl) (open #:close (lambda () (set! closed (add1 closed))) #:edit (lambda () (set! edited (add1 edited)))))
  (define (button-named s) (findf (lambda (e) (and (button? e) (equal? (button-text e) s))) (element-descendants tree)))
  (click! hl (button-named "Edit as Code"))
  (check-equal? edited 1)
  (click! hl (button-named "Close"))
  (check-equal? closed 1)
  (focus! hl (row tree 'st-rally-bool))
  (headless-key! hl 'escape)
  (check-equal? closed 2)
  (headless-key! hl 'enter)
  (check-equal? closed 3))

(test-case "the body scrolls and the buttons stay below it, in a short window"
  (define-values (tree hl) (open #:height 260))
  (define sv (findf scroll-area? (element-descendants tree)))
  (define close (findf (lambda (e) (and (button? e) (equal? (button-text e) "Close"))) (element-descendants tree)))
  (check-true (<= (rect-bottom (element-absolute-bounds close)) 260) "Close is on screen")
  (check-false (memq sv (element-ancestors close)) "Close is outside the scroller")
  ;; Tab through every control: each one the focus reaches is shown
  (for ([i 40])
    (headless-key! hl 'tab)
    (define f (root-focused (headless-root hl)))
    (when (memq sv (element-ancestors f))
      (define fb (element-absolute-bounds f)) (define vb (element-absolute-bounds sv))
      (check-true (and (>= (rect-y fb) (- (rect-y vb) 1)) (<= (rect-bottom fb) (+ (rect-bottom vb) 1)))
                  (format "tab ~a: the focused control is in view" i)))))

(test-case "light and dark, 1x and 2x: it lays out and paints"
  (for* ([t (list light-theme dark-theme)] [scale '(1 2)])
    (define tree (settings-view #:close void #:edit-as-code void))
    (define hl (make-headless tree #:width 520 #:height 600 #:theme t #:scale scale))
    (check-true (> (headless-frames hl) 0))))

(test-case "a right-click on a row offers Show Definition, which opens the setting's definition"
  (define-values (tree hl) (open))
  (define r (headless-root hl))
  (define field (row tree 'st-rally-string))
  (define loc (first-definition-site (list (cons 'setting 'st-rally-string))))
  (check-not-false loc "define-setting records where the setting is defined")
  (define opened #f)
  (scroll-into-view! hl field)
  (define b (element-absolute-bounds field))
  (parameterize ([definition-opener (lambda (l) (set! opened l))])
    (headless-right-click! hl (+ (rect-x b) 8) (+ (rect-y b) (/ (rect-h b) 2)))
    (define m (car (root-overlays r)))
    (check-true (menu? m))
    (check-equal? (map menu-item-label (menu-entries m)) '("Show Definition"))
    (headless-key! hl 'down) (headless-key! hl 'enter))
  (check-equal? opened loc)
  (check-equal? (root-overlays r) '()))

(test-case "the row's label offers the same menu; a setting with no recorded definition offers none"
  (define-values (tree hl) (open))
  (define r (headless-root hl))
  (define lbl (findf (lambda (e) (and (text? e) (equal? (property e 'text) "St Rally String"))) (element-descendants tree)))
  (check-not-false lbl)
  (scroll-into-view! hl lbl)
  (let ([b (element-absolute-bounds lbl)])
    (headless-right-click! hl (+ (rect-x b) 4) (+ (rect-y b) (/ (rect-h b) 2))))
  (check-true (menu? (car (root-overlays r))))
  (headless-key! hl 'escape)
  (define old (set-site! 'setting 'st-rally-number #f))
  (define field (row tree 'st-rally-number))
  (scroll-into-view! hl field)
  (define b (element-absolute-bounds field))
  (headless-right-click! hl (+ (rect-x b) 8) (+ (rect-y b) (/ (rect-h b) 2)))
  (check-equal? (root-overlays r) '() "nothing to show: no menu")
  (restore-site! 'setting 'st-rally-number old))
