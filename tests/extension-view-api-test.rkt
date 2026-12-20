#lang racket/base
;; The view's registries as public API (VIEW-API-A; docs/VIEW-API-DESIGN.md): an extension registers a
;; replace kind, a widget kind, a style source and an engine extension (a field and a provider) through
;; rackmac/api, in a tab that was open before it loaded; they draw at once (checked by pixels); a click
;; on the replaced range is given the tab; unloading takes them away and the tab shows the text plain
;; (and a built-in kind of the same name is back); reloading draws them again. A procedure that raises
;; is reported, not fatal. Command-click and hover handlers are given the tab. A file that requires only
;; rackmac/api loads through eval.rkt and registers the same.
;;
;; The decorations are built here with text-lib.rkt: rackmac/text-api (TEXT-API) is not on this branch's
;; base yet. When the train has it, the extension below moves into a file loaded through eval.rkt that
;; requires only rackmac/api and rackmac/text-api (the brief's "builds its decorations from text-api
;; alone").
(require "no-front.rkt")   ; first: GUI tests must never take keyboard focus
(require "isolated-home.rkt")
(require rackunit racket/class racket/file racket/list racket/string racket/runtime-path racket/gui/base
         "../rackmac/api.rkt"
         (only-in "../rackmac/owner.rkt" unload-extension! make-extension current-extension)
         (only-in "../rackmac/eval.rkt" load-extension!)
         "../rackmac/ext/base/commands.rkt"
         "../rackmac/lang-plain-text.rkt"
         "../rackmac/ext/markdown/lang-markdown-engine.rkt"
         (only-in "../rackmac/frame.rkt" make-main-frame)
         (only-in "../rackmac/text-engine/document.rkt" engine-document-of)
         (only-in "../rackmac/text-engine/view.rkt" shared-doc-state)
         (only-in "../rackmac/ext/markdown/md-engine-styles.rkt" state-md-view)
         (only-in "../rackmac/ext/markdown/md-view.rkt" set-markdown-view!)
         (only-in "../rackmac/text-engine/layout.rkt" seg-from seg-to seg-kind row-segs row-containing)
         (only-in "../rackmac/text-engine/view-kinds.rkt" replace-kind-of widget-kind-of gutter-kind-of
                  register-gutter-kind! style-source-kinds)
         (only-in "../rackmac/text-engine/engine-extensions.rkt" engine-extension-names)
         (only-in "../rackmac/ui/tokens.rkt" token-hex)
         (prefix-in t: (only-in "../rackmac/text-lib.rkt" decoration-set decoration-replace decoration-widget
                                state-field-ref editor-state-text text->string))
         (prefix-in x: "../rackmac/text-engine/ext-transactions.rkt")
         "ui-harness.rkt")

(define-runtime-path root "..")
(current-library-collection-paths (cons root (current-library-collection-paths)))

(define f (make-main-frame))                ; hidden: show is never called
(define dir (make-temporary-file "view-api-~a" 'directory))
(define (pump [n 3]) (for ([i n]) (sleep/yield 0.01)))
(define counter 0)
(define (write-file! name s)
  (define p (build-path dir name))
  (call-with-output-file p (lambda (o) (write-string s o)) #:exists 'truncate)
  p)
(define (md-tab s)
  (set! counter (add1 counter))
  (define b (open-file! (write-file! (format "v-~a.md" counter) s)))
  (set-current-buffer! b)
  (pump)
  (check-not-false (engine-document-of b) "the tab is in the engine")
  b)
(define (text b) (buffer-substring 0 (buffer-length b) b))
(define (close! b) (send (buffer-document b) set-modified #f) (kill-buffer! b))
(define (loading ext thunk) (parameterize ([current-extension ext]) (thunk)))
(define (state-of b) (shared-doc-state (send (engine-document-of b) get-shared-doc)))
;; A view of the tab's document that the document knows (as a split's pane), never shown.
(define (view-of b) (send (engine-document-of b) make-view (new frame% [label "view-api"] [width W] [height H])))
(define W 600) (define H 200)
(define (colors v) (bitmap-colors (send v render-frame W H 1.0)))
(define (drawn? v role) (hash-has-key? (colors v) (token-hex role)))

(define reports '())
(x:set-extension-reporter! (lambda (kind who item text) (set! reports (cons (list kind who item text) reports))))
(define (fresh!) (set! reports '()) (x:reset-report-throttle!))

;; ---- the extension: a box over every "BOX", a band below the line holding one ---------------------------

(define clicked-tab #f)
(define (box-decorations s)
  (define str (t:text->string (t:editor-state-text s)))
  (t:decoration-set
   (append* (for/list ([m (in-list (regexp-match-positions* #rx"BOX" str))])
              (list (t:decoration-replace (car m) (cdr m) (list 'vtest-box))
                    ;; at the box's start: a widget inside a replaced range is hidden with it, as in a fold
                    (t:decoration-widget (car m) (list 'vtest-band)))))))
;; Registers everything; returns the field, so the test reads it as the extension would.
(define (register-all!)
  (register-replace-kind! 'vtest-box
                          #:width (lambda (spec font) 40)
                          #:draw (lambda (g spec x y w h ctx) (fill-rect! g (theme-token 'error) x y w h))
                          #:click (lambda (tab spec from to)
                                    (set! clicked-tab tab)
                                    (list (list (add1 from) (+ from 2) "0"))))
  (register-widget-kind! 'vtest-band
                         #:size (lambda (spec ctx max-w) (values 120 14))
                         #:draw (lambda (g spec x y w h ctx) (fill-rect! g (theme-token 'success) x y w h)))
  (register-style-source! 'vtest 'none #:kinds '(replace widget))
  (define fld (make-engine-field 'vtest #:init box-decorations #:update (lambda (v tr s) (box-decorations s))))
  (register-engine-extension! 'markdown 'vtest
                              (list fld (make-engine-provider 'vtest (lambda (s) (t:state-field-ref s fld))))
                              #:priority 300)
  fld)

(test-case "kinds and an engine extension draw in a tab opened before the extension, and go with it"
  (with-appearance 'light
    (lambda ()
      (define b (md-tab "Alpha BOX beta.\n\nGamma.\n"))
      (define v (view-of b))
      (define plain (colors v))
      (check-false (hash-has-key? plain (token-hex 'error)) "before: no box")
      (check-false (hash-has-key? plain (token-hex 'success)) "before: no band")
      (define ext (make-extension "view-api-test"))
      (define fld (loading ext register-all!))
      (check-not-false (memq 'vtest (engine-extension-names 'markdown)) "registered for Markdown")
      (check-not-exn (lambda () (t:state-field-ref (state-of b) fld))
                     "the open tab's state has the field now: reconfigured, not only new tabs")
      (check-true (drawn? v 'error) "the replace kind draws in the open tab")
      (check-true (drawn? v 'success) "the widget kind draws below the row")
      (check-equal? (style-source-kinds 'vtest) '(replace widget))
      (check-equal? (text b) "Alpha BOX beta.\n\nGamma.\n" "the text is the text: drawing changes nothing")
      ;; unload: the tab shows the text plain at once
      (unload-extension! ext)
      (check-false (memq 'vtest (engine-extension-names 'markdown)) "gone from the registry")
      (check-false (replace-kind-of '(vtest-box)) "the kind is gone")
      (check-false (style-source-kinds 'vtest) "the style source is gone")
      (check-exn #rx"no such field" (lambda () (t:state-field-ref (state-of b) fld)) "the field left the open state")
      (check-equal? (colors v) plain "unloaded: the tab is drawn as before the extension")
      ;; reload: back again
      (define ext2 (make-extension "view-api-test"))
      (loading ext2 register-all!)
      (check-true (drawn? v 'error) "reloaded: the box again")
      (check-true (drawn? v 'success) "reloaded: the band again")
      (unload-extension! ext2)
      (check-equal? (colors v) plain)
      (close! b))))

;; Only the field and provider (the decorations name 'vtest-box), or only the kinds: a kind registered or
;; unloaded on its own changes nothing in the state, so what redraws the open tab is the view's relayout.
(define (register-field-only!)
  (define fld (make-engine-field 'vtest #:init box-decorations #:update (lambda (v tr s) (box-decorations s))))
  (register-engine-extension! 'markdown 'vtest
                              (list fld (make-engine-provider 'vtest (lambda (s) (t:state-field-ref s fld))))
                              #:priority 300))
(define (register-box-kind!)
  (register-replace-kind! 'vtest-box
                          #:width (lambda (spec font) 40)
                          #:draw (lambda (g spec x y w h ctx) (fill-rect! g (theme-token 'error) x y w h))))

(test-case "a kind registered or unloaded alone redraws the open tab; a style source alone is kept and goes"
  (with-appearance 'light
    (lambda ()
      (define b (md-tab "Alpha BOX beta.\n"))
      (define v (view-of b))
      (define ext-f (make-extension "view-api-field"))
      (loading ext-f register-field-only!)
      (define no-kind (colors v))
      (check-false (hash-has-key? no-kind (token-hex 'error)) "decorations without their kind: no box")
      (define st (state-of b))
      (define ext-k (make-extension "view-api-kind"))
      (loading ext-k register-box-kind!)
      (check-eq? (state-of b) st "the kind alone leaves the state as it was")
      (check-true (drawn? v 'error) "the kind alone: the open tab draws the box")
      (unload-extension! ext-k)
      (check-eq? (state-of b) st)
      (check-equal? (colors v) no-kind "the kind unloaded alone: the box goes at once")
      (define ext-s (make-extension "view-api-style"))
      (loading ext-s (lambda () (register-style-source! 'vtest 'none #:kinds '(replace))))
      (check-equal? (style-source-kinds 'vtest) '(replace))
      (check-equal? (colors v) no-kind "a style source alone restyles the tab and draws the same")
      (unload-extension! ext-s)
      (check-false (style-source-kinds 'vtest) "the style source goes with its extension")
      (check-equal? (colors v) no-kind)
      (unload-extension! ext-f)
      (close! b))))

(test-case "loading and unloading keeps each pane's Formatted or Source, and typing undoes as without it"
  (define (scenario load?)
    (define b (md-tab "# Title\n\nSome **bold** words BOX.\n"))
    (define d (engine-document-of b))
    (define other (view-of b))                    ; inactive, Formatted
    (set-markdown-view! b 'source)                ; the active pane goes to Source
    (pump)
    (check-eq? (state-md-view (state-of b)) 'source)
    (check-eq? (state-md-view (send other get-view-state)) 'formatted "the other pane stays Formatted")
    (insert-text "a" b)
    (define ext (make-extension "view-api-panes"))
    (when load? (loading ext register-all!))
    (check-eq? (state-md-view (state-of b)) 'source "the active pane is still Source")
    (check-eq? (state-md-view (send other get-view-state)) 'formatted "the inactive pane is still Formatted")
    (insert-text "b" b)
    (when load? (unload-extension! ext))
    (check-eq? (state-md-view (state-of b)) 'source "after unloading: still Source")
    (check-eq? (state-md-view (send other get-view-state)) 'formatted "after unloading: still Formatted")
    (send (buffer-document b) undo)
    (define after (text b))
    (close! b)
    after)
  (check-equal? (scenario #t) (scenario #f) "one undo takes back what it takes back without the extension"))

(test-case "an extension loaded and unloaded inside an edit group: the group commits, and one Undo takes it back"
  (define b (md-tab "Alpha.\n"))
  (define d (engine-document-of b))
  (define fld #f)
  (define ext (make-extension "view-api-group"))
  (send d begin-edit-sequence)
  (insert-text "x" b)
  (set! fld (loading ext register-all!))
  (insert-text "BOX " b)
  (send d end-edit-sequence)
  (check-equal? (text b) "xBOX Alpha.\n" "both edits of the group are in")
  (check-not-exn (lambda () (t:state-field-ref (state-of b) fld)) "the field is in the committed state")
  (send d begin-edit-sequence)
  (insert-text "y" b)
  (unload-extension! ext)
  (insert-text "z" b)
  (send d end-edit-sequence)
  (check-equal? (text b) "xBOX yzAlpha.\n")
  (check-exn #rx"no such field" (lambda () (t:state-field-ref (state-of b) fld)) "the field left with the unload")
  (send (buffer-document b) undo)
  (check-equal? (text b) "xBOX Alpha.\n" "one Undo takes back the second group whole")
  (send (buffer-document b) undo)
  (check-equal? (text b) "Alpha.\n" "and one the first")
  (close! b))

;; The replaced range's seg at pos in v's layout (docling-page-util.rkt's replace-seg-at).
(define (replace-seg-at v pos)
  (define L (send v current-layout))
  (for/first ([sg (in-list (row-segs (row-containing L pos)))]
              #:when (and (eq? (seg-kind sg) 'fold) (<= (seg-from sg) pos) (< pos (seg-to sg))))
    sg))

(test-case "a replace kind's click is given the tab; its edit is one undo step"
  (define b (md-tab "Alpha BOX beta.\n"))
  (define v (send (engine-document-of b) current-view))   ; the tab's own view
  (define ext (make-extension "view-api-click"))
  (loading ext register-all!)
  (set! clicked-tab #f)
  (define other (md-tab "Another note.\n"))   ; now the current tab: the click must not read it
  (define sg (replace-seg-at v 6))
  (check-not-false sg "the box is a replaced range in the tab's view")
  (check-true (send v click-replace! sg) "the kind took the click")
  (check-eq? clicked-tab b "the click was given the tab, not read from the current one")
  (check-equal? (text b) "Alpha B0X beta.\n" "the click's edit applied")
  (send (buffer-document b) undo)
  (check-equal? (text b) "Alpha BOX beta.\n" "one undo step")
  (check-equal? (text other) "Another note.\n" "the current tab untouched")
  (unload-extension! ext)
  (close! other)
  (close! b))

(test-case "an extension's kind of a built-in's name replaces it, and unloading brings the built-in back"
  (define built-in (replace-kind-of '(checkbox open)))
  (check-not-false built-in "Markdown's checkbox is registered")
  (define ext (make-extension "view-api-shadow"))
  (loading ext (lambda () (register-replace-kind! 'checkbox #:draw (lambda (g spec x y w h ctx) (void)))))
  (check-false (eq? (replace-kind-of '(checkbox open)) built-in) "the extension's kind is in force")
  (unload-extension! ext)
  (check-eq? (replace-kind-of '(checkbox open)) built-in "unloaded: the built-in again"))

(test-case "a kind or a field that raises is reported by its extension and skipped"
  (with-appearance 'light
    (lambda ()
      (fresh!)
      (define b (md-tab "One BOX two.\n"))
      (define v (view-of b))
      (define ext (make-extension "view-api-broken"))
      (loading ext
               (lambda ()
                 (register-replace-kind! 'vtest-box #:width (lambda (spec font) (error "no width"))
                                         #:draw (lambda (g spec x y w h ctx) (error "no draw")))
                 (define fld (make-engine-field 'vtest #:init box-decorations
                                                #:update (lambda (v tr s) (error "no update"))))
                 (register-engine-extension! 'markdown 'vtest
                                             (list fld (make-engine-provider 'vtest (lambda (s) (t:state-field-ref s fld)))))))
      (send v render-frame W H 1.0)
      (replace-range! 0 0 "x" b)              ; the field's update raises: the edit still applies
      (check-equal? (text b) "xOne BOX two.\n")
      (define whos (for/list ([r (in-list reports)]) (list (car r) (cadr r))))
      (check-not-false (member '(error "view-api-broken") whos) "reported by the extension's name")
      (check-true (for/or ([r (in-list reports)]) (regexp-match? #rx"no draw|no width" (cadddr r))) "the kind's failure")
      (check-true (for/or ([r (in-list reports)]) (regexp-match? #rx"no update" (cadddr r))) "the field's failure")
      (unload-extension! ext)
      (close! b))))

(test-case "the door takes only engine fields and providers, and names make-engine-field when refusing"
  (define raw (x:register-ext-field! 'not-this #:init 0 #:update (lambda (v tr s) v)))
  (check-exn #rx"make-engine-field" (lambda () (register-engine-extension! 'markdown 'raw raw)))
  (check-exn #rx"make-engine-field" (lambda () (register-engine-extension! 'markdown 'raw (list 'x)))))

(test-case "Command-click and hover handlers are given the tab, and go with the extension"
  (define b (md-tab "Some text here.\n"))
  (define v (send (engine-document-of b) current-view))
  (define got '())
  (define ext (make-extension "view-api-handlers"))
  (loading ext
           (lambda ()
             (add-view-command-click-handler! (lambda (tab pos) (set! got (cons (list 'click tab pos) got)) #t))
             (add-view-hover-handler! (lambda (tab pos mods) (set! got (cons (list 'hover tab pos) got)) 'hand))))
  (check-true (send v command-click! 3))
  (check-equal? (car got) (list 'click b 3) "Command-click: the tab and the position")
  (unload-extension! ext)
  (set! got '())
  (check-false (send v command-click! 3) "unloaded: nobody takes it")
  (check-equal? got '())
  ;; a remover by the procedure the extension gave
  (define h (lambda (tab pos) #t))
  (add-view-command-click-handler! h)
  (check-true (send v command-click! 3))
  (remove-view-command-click-handler! h)
  (check-false (send v command-click! 3))
  (close! b))

(test-case "a gutter kind's click gets the view; old three-argument clicks still work"
  (define seen #f)
  (register-gutter-kind! 'vtest-gutter #:width (lambda (spec font) 10) #:draw void
                         #:click (lambda (spec pos s view) (set! seen view) #f))
  (define b (md-tab "Line.\n"))
  (define v (send (engine-document-of b) current-view))
  (send v click-gutter! '(vtest-gutter) 0)
  (check-eq? seen v "the view clicked in")
  (register-gutter-kind! 'vtest-gutter #:width (lambda (spec font) 10) #:draw void
                         #:click (lambda (spec pos s) (set! seen 'three) #f))
  (send v click-gutter! '(vtest-gutter) 0)
  (check-eq? seen 'three)
  (close! b))

(test-case "a file that requires only rackmac/api registers kinds, an engine extension and handlers through eval.rkt"
  (define p (write-file! "view-api-ext.rkt"
                         (string-append
                          "#lang racket/base\n(require rackmac/api)\n"
                          "(register-replace-kind! 'vfile-box #:draw (lambda (g spec x y w h ctx) (fill-rounded-rect! g (theme-token 'accent) x y w h 3)))\n"
                          "(register-widget-kind! 'vfile-band #:size (lambda (spec ctx w) (values 10 10)) #:draw (lambda (g spec x y w h ctx) (call-with-clip g x y w h (lambda () (stroke-line! g (theme-token 'text) 1 x y (+ x w) y)))))\n"
                          "(register-style-source! 'vfile 'none #:kinds '(replace))\n"
                          "(define fld (make-engine-field 'vfile #:init 0 #:update (lambda (v tr s) (add1 v))))\n"
                          "(register-engine-extension! 'markdown 'vfile fld #:priority 300)\n"
                          "(add-view-hover-handler! (lambda (tab pos mods) #f))\n")))
  (define ext (load-extension! p))
  (check-not-false (replace-kind-of '(vfile-box)) "the replace kind")
  (check-not-false (widget-kind-of '(vfile-band)) "the widget kind")
  (check-not-false (memq 'vfile (engine-extension-names 'markdown)) "the engine extension")
  (unload-extension! ext)
  (check-false (replace-kind-of '(vfile-box)))
  (check-false (widget-kind-of '(vfile-band)))
  (check-false (memq 'vfile (engine-extension-names 'markdown))))
