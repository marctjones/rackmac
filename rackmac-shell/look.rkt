#lang racket/base
;; How the window and the text in it look, as the person's settings say: a light or dark look, and the size, lines and font of
;; the text.
(require racket/contract/base racket/list
         (only-in "../rally/rally/main.rkt" call-soon computed find-theme-family signal signal? signal-peek signal-ref signal-set! system-theme theme-families theme-family-id theme-font theme-refine theme?)
         (only-in "../rally/rally/grid.rkt" grid-view-style-names)
         (only-in "../rally/rally/system.rkt" make-system-look system-look-accent system-look-font-face system-look-high-contrast? system-look-reduced-motion? system-look-reduced-transparency? system-look-text-scale system-look?)
         (only-in "../rally/rally/editor.rkt" text-style text-view-style-names) (only-in "../rally/rally/element.rkt" element-style)
         "../rackmac-kernel/main.rkt" "menus.rkt" "on-paper.rkt" "registry-changes.rkt" "settings.rkt" "workspace.rkt")
(provide bigger-text smaller-text usual-text-size
         (contract-out
          [window-theme (-> system-look? theme?)]              ; for a window's #:follow-appearance
          [letters signal?]                                    ; the font of the window's ordinary text, of whose size every other size is a multiple
          [text-scale signal?]                                 ; how much larger than usual the system wants the window's text: 1 or more
          ;; a setting and its line in the Settings window
          [add-setting! (->* (symbol? contract? any/c string? settings-item?) (#:scopes list?) void?)]
          [struct text-look ([larger (>/c 0)] [font any/c] [wrap? boolean?] [line-spacing (>=/c 1)] [line-numbers? boolean?])]
          [text-look-in (-> view-id? signal?)]                 ; of the text-look where the view is
          [zoom-text! (-> (and/c real? positive?) void?)]))

(define (add-setting! name contract default doc item #:scopes [scopes '(region document mode kind folder everywhere)])
  (register! 'setting name (make-setting-spec name contract default #:doc doc #:scopes scopes))
  (void (register! 'settings-item name item)))

;; ---- the window -------------------------------------------------------------------------------------

(add-setting! 'window.appearance #:scopes '(everywhere) (or/c 'system 'light 'dark) 'system "Whether the window is light or dark, or as the system is."
              (settings-item "Appearance" #f "Window" 10 '(choice (system . "As the system") (light . "Light") (dark . "Dark"))))
(define appearance (setting-signal 'window.appearance))
(add-setting! 'window.theme #:scopes '(everywhere) (apply or/c (map theme-family-id theme-families)) 'rally "Which colors and shapes the windows have, in light and in dark."
              (settings-item "Theme" "Each picture has the light look on the left and the dark one on the right." "Window" 11 'themes))
(define family (setting-signal 'window.theme))

(define letters (signal (theme-font (system-theme (make-system-look))) #:equal? equal?))
;; Set with it, for what has sizes of its own beside its text, such as the rows of a sheet.
(define text-scale (signal 1))
(define (window-theme look)
  (define scale (system-look-text-scale look))
  (unless (equal? scale (signal-peek text-scale)) (call-soon (lambda () (void (signal-set! text-scale scale)))))
  (define chosen (signal-ref appearance))
  (define theme (theme-refine (theme-refine (theme-for look chosen (find-theme-family (signal-ref family))) 'grid-view without-grid-lines) 'text-view lines-on-paper))
  (unless (equal? (theme-font theme) (signal-peek letters)) (call-soon (lambda () (void (signal-set! letters (theme-font theme))))))
  theme)
;; For a grid whose #:style-class is no-grid-lines, as that of a sheet whose file hides them. A border of #f would be that of the whole grid.
(define without-grid-lines (element-style #:for grid-view [#:class no-grid-lines #:part gridline border "#00000000"]))
;; A table's lines on pages of paper are as dark as its words, as Word has them.
(define lines-on-paper (element-style #:for text-view [#:class on-paper #:part table-line border 'text]))
(define (theme-for look chosen family)
  (system-theme
   #:family family
   (if (eq? chosen 'system)
       look
       (make-system-look #:scheme chosen #:high-contrast? (system-look-high-contrast? look) #:accent (system-look-accent look)
                         #:font-face (system-look-font-face look) #:text-scale (system-look-text-scale look)
                         #:reduced-motion? (system-look-reduced-motion? look)
                         #:reduced-transparency? (system-look-reduced-transparency? look)))))

;; ---- the text ---------------------------------------------------------------------------------------

(define sizes '(50 75 90 100 110 125 150 175 200 250 300 400))
(define-values (smallest largest) (values (first sizes) (last sizes)))
(add-setting! 'editor.text-size (real-in smallest largest) 100 "How large text is, in percent of the usual size."
              (settings-item "Text size" "In percent of the usual size." "Text" 20 (list 'number smallest largest)))
(add-setting! 'editor.fixed-width boolean? #f "Whether text is in a font whose characters are all as wide."
              (settings-item "Fixed-width font" "Every character is as wide as the others, so that columns line up." "Text" 21 'switch))
(add-setting! 'editor.line-spacing (real-in 1 3) 1.25 "How high a line is, as a factor of its font's own height."
              (settings-item "Line spacing" #f "Text" 22 '(choice (1 . "Close") (1.25 . "Usual") (1.5 . "One and a half") (2 . "Double"))))
(add-setting! 'editor.wrap boolean? #t "Whether a line that is too long for the window goes on below."
              (settings-item "Wrap long lines" "A line too long for the window goes on below." "Text" 23 'switch))

(add-setting! 'editor.line-numbers boolean? #f "Whether each line of a text has its number beside it."
              (settings-item "Line numbers" "Each line has its number beside it." "Text" 24 'switch))

(struct text-look (larger font wrap? line-spacing line-numbers?) #:transparent)     ; larger: how much so than usual
;; A setting may be for one kind of document or one folder, so it is asked where the view is.
(define (text-look-in view) (cond [(current-paper) => (lambda (p) (signal (for-paper-look p)))] [else (look-on-screen view)]))
(define (look-on-screen view)
  (define changes (registry-signal))
  (computed (lambda ()
              (signal-ref changes)
              (define chain (scope-chain (signal-ref workspace-signal) (current-registry) view))
              (define (its name) (setting-ref name chain))
              (define larger (/ (its 'editor.text-size) 100))
              (text-look larger (text-style #:size larger #:family (and (its 'editor.fixed-width) 'code))
                         (its 'editor.wrap) (its 'editor.line-spacing) (its 'editor.line-numbers)))
            #:equal? equal?))

;; ---- its size ---------------------------------------------------------------------------------------

;; Of the text in a view: one kind of document can have a size of its own, and then that is what changes.
(define (size-now w view) (setting-in-view 'editor.text-size w view))
;; As a pinch asks, so not only by the steps the commands take.
(define (zoom-text! by)
  (define view (active-view (current-workspace)))
  (define asked (/ (round (* 10.0 by (size-now (current-workspace) view))) 10))
  (set-setting-in-view! 'editor.text-size (max smallest (min largest asked)) view))

(define (resize-to ctx size) (set-setting-in-view! 'editor.text-size size (context-view ctx)))
(define (size-in ctx) (size-now (context-workspace ctx) (context-view ctx)))
(define (next-bigger ctx) (let ([now (size-in ctx)]) (findf (lambda (s) (> s now)) sizes)))
(define (next-smaller ctx) (let ([now (size-in ctx)]) (findf (lambda (s) (< s now)) (reverse sizes))))
(define-command (bigger-text)
  #:title "&Bigger Text" #:help "Shows the text larger." #:applies (lambda (ctx) (and (next-bigger ctx) #t))
  (resize-to ctx (next-bigger ctx)))
(define-command (smaller-text)
  #:title "&Smaller Text" #:help "Shows the text smaller." #:applies (lambda (ctx) (and (next-smaller ctx) #t))
  (resize-to ctx (next-smaller ctx)))
(define-command (usual-text-size)
  #:title "&Usual Text Size" #:help "Shows the text in its usual size."
  #:applies (lambda (ctx) (not (= (size-in ctx) 100)))
  (resize-to ctx 100))

(for ([command (in-list '(bigger-text smaller-text usual-text-size))]
      [chords (in-list '(("Mod+=" "Mod+Plus") ("Mod+-") ("Mod+0")))]
      [order (in-naturals 1)])
  (void (register! 'menu-item command (menu-item command 'view 5 (* 10 order))))
  (for ([chord (in-list chords)])
    (void (register! 'key-binding (key-chord chord) (invocation-template command '())))))
