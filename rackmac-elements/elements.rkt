#lang racket/base
;; Rally's elements for parts, `(require rackmac/elements)`, for a part with the grant (view elements). docs/ELEMENTS.md says of
;; every public name of Rally's whether it is here, and why not. Each is written out, so that a new one of Rally's is not passed on
;; until somebody has looked at it.
;;
;; A part's view is made, changed and drawn on the window's thread: in the procedure of its `element-view`, and in what that gave
;; Rally. On another thread, such as in a command, a part uses signal-post!.
(require racket/contract/base
         (except-in "../rally/rally/main.rkt" with-transaction)
         (only-in "../rally/rally/transfer.rkt" as-html as-own as-picture as-rtf as-text clip clip-first clip-form/c clip-forms clip-ref clip? drag drag-data drag-data-forms drag-data-text drag-data-value drag-data? drag? drop-action/c drop-event-action drop-event-actions drop-event-data drop-event-mods drop-event-x drop-event-y drop-event? drop-target drop-target? request-drag-data set-clipboard!)
         (only-in "../rally/rally/print.rkt" pages->pdf paginate print-page print-page-draw print-page-height print-page-width print-page?)
         (only-in "../rally/rally/grid.rkt" cell-border cell-border-bottom cell-border-left cell-border-right cell-border-top cell-border? cell-edit cell-edit-range cell-edit-text cell-edit? cell-line cell-line-color cell-line-kind cell-line-width cell-line? cell-selection cell-style cell-style-border cell-style-fill cell-style-overflow? cell-style-text cell-style-vertical-align cell-style-wrap? cell-style? column-letters data-grid data-grid-cell-bar data-grid-view data-grid? grid-drop grid-drop? grid-place/c grid-range grid-range-bottom grid-range-cells grid-range-contains? grid-range-count grid-range-left grid-range-right grid-range-top grid-range? grid-selection grid-selection-clamp grid-selection-column grid-selection-contains? grid-selection-end-column grid-selection-end-row grid-selection-range grid-selection-row grid-selection-single? grid-selection? grid-source grid-source-align grid-source-cell grid-source-cell-kind grid-source-column-label grid-source-columns grid-source-editable? grid-source-presents grid-source-revision grid-source-row-label grid-source-rows grid-source? grid-view grid-view-active-cell grid-view-begin-edit! grid-view-cancel-edit! grid-view-cell-rect grid-view-column-width grid-view-commit! grid-view-draft grid-view-editing? grid-view-left grid-view-scroll-to! grid-view-select! grid-view-selected-range grid-view-selection grid-view-set-draft! grid-view-style-names grid-view-top grid-view-type grid-view-visible-rows grid-view? items-grid-source vector-grid-source)
         (only-in "../rally/rally/forms.rkt" check-entry choice-entry form-entry form-entry-label form-entry? form-field form-field? number-entry record-form record-form-check! record-form-control record-form-pending record-form-reset! record-form? text-area-entry text-entry)
         (only-in "../rally/rally/dock.rkt" dock dock-apply dock-close-edit dock-close-edit-pane dock-close-edit? dock-dividers dock-drag dock-edit? dock-find dock-first-group dock-focus-pane! dock-insert dock-layout dock-layout-center dock-layout-sides dock-layout? dock-move-tab-edit dock-move-tab-edit-index dock-move-tab-edit-pane dock-move-tab-edit-path dock-move-tab-edit? dock-node-at dock-node? dock-pane-element dock-panes dock-path/c dock-resize-edit dock-resize-edit-path dock-resize-edit-weights dock-resize-edit? dock-resize-side-edit dock-resize-side-edit-side dock-resize-side-edit-size dock-resize-side-edit? dock-select-edit dock-select-edit-pane dock-select-edit? dock-selected? dock-set-side-open dock-side dock-side-content dock-side-of dock-side-open? dock-side-side dock-side-size dock-side? dock-split dock-split-axis dock-split-children dock-split-edit dock-split-edit-edge dock-split-edit-pane dock-split-edit-path dock-split-edit? dock-split-weights dock-split? dock-tab dock-tab-element dock-tab-style-names dock-tab-type dock-tab? dock-tabs dock-tabs-panes dock-tabs-selected dock-tabs? dock-type dock?)
         (only-in "../rally/rally/element.rkt"
                  action-check-now action-enabled-now? action-offered? action-ready? perform clear-property!
                  cubic-bezier-x1 cubic-bezier-x2 cubic-bezier-y1 cubic-bezier-y2 ease interpolate mixable?
                  transition-duration transition-easing transition-of cursor/c
                  drag-actions drag-dragged drag-on-end drag-preview drag-within-window?
                  draw-box! draw-check-mark! draw-picture! draw-radio-mark! draw-switch-mark! draw-text! draw-text-in!
                  element-absolute-bounds element-after-layout! element-animate! element-bounds element-descendants element-enabled?
                  element-focusable? element-frame-time element-id element-key element-look element-size element-theme element-type element-visible?
                  element-wake! focused? look-ref has-state? inputs-arguments inputs-children inputs-key inputs-type inputs?
                  edit-event-time edit-event-type edit-event? event-at event-mods event-time event-type event-x event-y event?
                  focus-event-type focus-event? gesture-event-angle gesture-event-direction gesture-event-mods gesture-event-phase
                  gesture-event-scale gesture-event-time gesture-event-type gesture-event-x gesture-event-y gesture-event?
                  key-event-key key-event-mods key-event-time key-event-type key-event?
                  pointer-event-button pointer-event-clicks pointer-event-device pointer-event-id pointer-event-mods
                  pointer-event-pressure pointer-event-time pointer-event-type pointer-event-x pointer-event-y pointer-event?
                  shortcut-mod shortcut? text-event-length text-event-start text-event-text text-event-time text-event-type text-event?
                  wheel-event-dx wheel-event-dy wheel-event-mods wheel-event-phase wheel-event-time wheel-event-x wheel-event-y
                  wheel-event? wheel-notch wheel-step
                  key-lookup key-mods-on key/c keymap-lookup named-keys pressed-chord sign? menu-label-text shortcut-matches?
                  theme-control-rules theme-style-names theme-value
                  properties element-data zoom-behavior takes/c
                  intrinsic-size layout-child! place-child!)
         (except-in "../rally/rally/draw.rkt" current-caret-order)
         "../rackmac-kernel/window.rkt" "blocks.rkt" "handed.rkt" "kinds.rkt" "own-element.rkt" (only-in "owners.rkt" call-as-part) "passed.rkt" "pastes.rkt")

;; ---- a view of the part's own ---------------------------------------------------------------------

;; (register! 'panel 'clock (panel "Clock" 'right (element-view "Clock" (lambda () (canvas draw-clock))))). build: gives the element, on the window's thread,
;; each time the view is put in a window.
(provide element-view? (contract-out [element-view (-> string? (procedure-arity-includes/c 0) element-view?)]))
(define (element-view title build)
  (make-element-view (string->immutable-string title) (hand build)))

;; ---- signals and time -----------------------------------------------------------------------------

(provide signal? writable-signal? signal-drop with-transaction)
(provide-owned signal signal-ref signal-peek signal-set! signal-update! signal-post!
                call-with-transaction subscribe!)
;; What a part observes can outlive the part, as the selection of a document does. An observation ends when its part has, and the procedure
;; that ends it works after that too, for Rally calls it when the view leaves the window (#1001).
(provide-through observing signal-observe! signal-observe-weakly!)
(provide-through while-in-window while-attached!)
;; What a part has put off is not done once the part has ended, since Rally calls nothing of an owner's that is closed.
(provide-owned call-soon call-after)
;; And what a part computes from such a signal keeps the value it had: a view may be asked for it once more before it leaves.
(provide-through staying computed signal-map)
(define (takes! who proc n)
  (unless (and (procedure? proc) (procedure-arity-includes? proc n)) (raise-argument-error who (format "(procedure-arity-includes/c ~a)" n) proc)))
(define (observing how)
  (define (observe s proc)
    (takes! (object-name how) proc 1)
    (define given (hand proc))
    (windows-own
     (call-as-part
      (lambda ()
        (define stop (how s (lambda (v) (if (handed-over-ended? given) (stop) (given v)))))
        stop))))
  (procedure-rename observe (object-name how)))
(define (staying how)
  (procedure-rename
   (make-keyword-procedure
    (lambda (keywords values f . signals)
      (define given (hand f))
      (define last #f)
      (define (compute . its)
        (unless (handed-over-ended? given) (set! last (apply given its)))
        last)
      (define its-values (map hand values))
      (call-as-part (lambda () (keyword-apply how keywords its-values compute signals)))))
   (object-name how)))
;; A part that has ended is not told that its view left.
(define (while-in-window while-attached!)
  (define (while-it-is el start)
    (takes! 'while-attached! start 0)
    (define given (hand start))
    (call-as-part
     (lambda ()
       (while-attached! el (lambda ()
                             (define stop (given))
                             (if (handed-over? stop) (lambda () (unless (handed-over-ended? stop) (stop))) stop))))))
  (procedure-rename while-it-is 'while-attached!))
(define its-transaction (owned call-with-transaction))
(define-syntax-rule (with-transaction body ...) (its-transaction (lambda () body ...)))

;; ---- actions, keys and the clipboard --------------------------------------------------------------

(provide action? action-id action-title action-keys action-enabled? action-enabled-now? action-checked? action-check-now action-icon
         action-edit action-offered? action-ready? edit/c shortcut/c shortcut->string
         key-lookup key-mods-on key/c key-spec/c keymap-lookup named-keys pressed-chord sign? shortcut-matches? menu-label-text
         default-text-keymap)
(provide-owned action action-with perform)

;; What a part puts on the clipboard. What is there it reads with the grant (clipboard-read) and the kernel's clipboard-text.
(provide clip? clip-first clip-forms clip-ref clip-form/c)
(provide-owned clip as-text as-html as-rtf as-picture as-own set-clipboard! set-clipboard-text!)

;; ---- layout and views of others -------------------------------------------------------------------

(provide auto fr fr? fr-weight px column? row? grid? stack? wrap-row? grid-type stack-type wrap-row-type
         element? inputs? inputs-type inputs-arguments inputs-children inputs-key
         element-id element-key element-children element-descendants element-bounds element-absolute-bounds element-size
         element-visible? element-enabled? element-focusable? element-theme element-frame-time focused? has-state?
         signal-view? signal-view-child signal-view-type scroll-area? scroll-area-offset scroll-area-offset-x scroll-area-style-names scroll-area-type
         split-pane? split-pane-position split-pane-type reveal? reveal-type popup? popup-shown? popup-content popup-type
         tab? tab-label tab-icon tab-page tabs? tabs-current-page tabs-selected tabs-strip tab-list-style-names)
(provide-owned column row grid stack wrap-row property clear-property! set-children! append-child! insert-child!
                remove-child! invalidate! element-animate! element-wake! element-after-layout!
                signal-view keyed-view scroll-area scroll-area-scroll-to! split-pane reveal popup tab tabs)

;; Rally gives an element made from inputs to whoever shows it, and not to whoever made the inputs (rally #645).
(provide-through noted inputs)
(define (noted inputs)
  (define its (owned inputs))
  (procedure-rename (make-keyword-procedure (lambda (keywords values . arguments) (note-maker! (keyword-apply its keywords values arguments)))
                                            (lambda arguments (note-maker! (apply its arguments))))
                    'inputs))
;; As Rackmac's: what a part shows may stand in another's view, or in a text, where Rally would keep the part from it.
(provide-handed focus!)

;; Rally refuses a value that the property does not accept. A signal it would keep as one where a property takes anything, and never follow it.
(provide-through refusing-a-signal set-property!)
(define (refusing-a-signal set!-it)
  (define (set-property! el name v)
    (unless (element? el) (raise-argument-error 'set-property! "element?" 0 el name v))
    (unless (symbol? name) (raise-argument-error 'set-property! "symbol?" 1 el name v))
    (when (signal? v) (raise-arguments-error 'set-property! "a signal is given when the element is made, and not here" "property" name))
    (define given (hand v))
    (call-as-part (lambda () (set!-it el name given))))
  set-property!)

;; ---- controls -------------------------------------------------------------------------------------

(provide button? button-text button-type button-style-names icon-button? icon-button-style-names
         checkbox? checkbox-style-names switch? switch-style-names radio-group? radio-group-selection radio-button-style-names
         text? text-span? text-span-text text-span-style text-span-action text-content/c text-content-string
         choice? choice-open? choice-selection combo-box? combo-box-open? combo-box-text-field has-the-words?
         number-field? number-field-text-field number->text text->number step-number
         slider? slider-type slider-value slider-style-names stepper? stepper-type stepper-style-names
         progress? progress-type progress-style-names toolbar? toolbar-separator toolbar-style-names
         menu? menu-entry? menu-separator menu-separator? menu-style-names menu-strip-style-names
         text-area-text text-field? text-field-text text-field-value text-field-problem text-field-pending? text-field-type text-field-style-names
         invalid invalid? invalid-message
         form-entry? form-entry-label form-field? record-form? record-form-control record-form-pending)
(provide-owned button icon-button checkbox switch radio-group text text-span text-link choice combo-box number-field slider stepper
                progress toolbar menu submenu menu-set-entries!
                text-area text-field text-field-check! text-field-enter-value! text-field-reset! text-field-select-all! set-text-field-value!
                parse-with
                form-entry form-field text-entry text-area-entry number-entry check-entry choice-entry record-form record-form-check!
                record-form-reset!)

;; ---- lists, trees and grids -----------------------------------------------------------------------

(provide list-view? list-view-rows list-view-row-at list-view-row-rect list-view-top list-view-visible-rows list-view-type
         list-view-style-names popup-list-style-names column/c row-drop? tree? item-source? rows?
         items? items->list items-count items-ref items-revision items-arriving items-changes-since items-index-after
         items-change items-change? items-change-at items-change-count items-change-kind items-change-to
         mutable-items? mutable-items-treelist
         grid-view? grid-view-active-cell grid-view-cell-rect grid-view-column-width grid-view-draft grid-view-editing? grid-view-left
         grid-view-selected-range grid-view-selection grid-view-style-names grid-view-top grid-view-type grid-view-visible-rows grid-drop? grid-place/c
         data-grid? data-grid-view data-grid-cell-bar
         cell-border cell-border? cell-border-top cell-border-right cell-border-bottom cell-border-left
         cell-edit cell-edit? cell-edit-range cell-edit-text cell-line cell-line? cell-line-color cell-line-kind cell-line-width cell-selection
         cell-style cell-style-border cell-style-fill cell-style-overflow? cell-style-text cell-style-vertical-align cell-style-wrap? cell-style? column-letters
         grid-range grid-range? grid-range-top grid-range-left grid-range-bottom grid-range-right grid-range-cells grid-range-contains?
         grid-range-count
         grid-selection grid-selection? grid-selection-row grid-selection-column grid-selection-end-row grid-selection-end-column
         grid-selection-clamp grid-selection-contains? grid-selection-range grid-selection-single?
         grid-source? grid-source-rows grid-source-columns grid-source-cell grid-source-cell-kind grid-source-align grid-source-column-label
         grid-source-row-label grid-source-editable? grid-source-presents grid-source-revision cell-by-block kept-while)
(provide-owned list-view list-view-expand! list-view-scroll-to! list-view-select! row-drop tree list-source tree-source
                mutable-items items-append! items-insert! items-move! items-remove! items-reset! items-set! items-touch!
                items-filter items-map items-sort
                grid-view grid-view-begin-edit! grid-view-cancel-edit! grid-view-commit! grid-view-scroll-to! grid-view-select!
                grid-view-set-draft! grid-drop data-grid grid-source items-grid-source vector-grid-source)

;; ---- a dock ---------------------------------------------------------------------------------------

(provide dock? dock-type dock-tab? dock-tab-type dock-tab-style-names dock-dividers dock-drag dock-pane-element dock-tab-element
         dock-layout dock-layout? dock-layout-center dock-layout-sides dock-apply dock-find dock-first-group dock-insert dock-node-at dock-node?
         dock-panes dock-path/c dock-edit? dock-selected? dock-set-side-open
         dock-side dock-side? dock-side-content dock-side-of dock-side-open? dock-side-side dock-side-size
         dock-split dock-split? dock-split-axis dock-split-children dock-split-weights
         dock-tabs dock-tabs? dock-tabs-panes dock-tabs-selected
         dock-close-edit dock-close-edit? dock-close-edit-pane
         dock-move-tab-edit dock-move-tab-edit? dock-move-tab-edit-index dock-move-tab-edit-pane dock-move-tab-edit-path
         dock-resize-edit dock-resize-edit? dock-resize-edit-path dock-resize-edit-weights
         dock-resize-side-edit dock-resize-side-edit? dock-resize-side-edit-side dock-resize-side-edit-size
         dock-select-edit dock-select-edit? dock-select-edit-pane
         dock-split-edit dock-split-edit? dock-split-edit-edge dock-split-edit-pane dock-split-edit-path)
(provide-owned dock dock-tab dock-focus-pane!)

;; ---- drawing --------------------------------------------------------------------------------------

(provide canvas? canvas-type image? image-type element-look look-ref cursor/c)
(provide-owned canvas image icon draw-box! draw-text! draw-text-in! draw-check-mark! draw-radio-mark! draw-switch-mark! draw-picture!
                draw-icon! draw-label! fit-text text-size lay-out-text make-box-run
                render-picture write-picture write-pdf print-page paginate pages->pdf)
(provide print-page? print-page-width print-page-height print-page-draw)

;; Rally's takes a file's path as well, which would go round the grant for a file: a part gives what file-read gave it.
(provide-through of-bytes read-picture)
(define (of-bytes rallys)
  (define its (owned rallys))
  (define (read-picture content #:scale [scale 1])
    (unless (bytes? content) (raise-argument-error 'read-picture "bytes?" content))
    (its content #:scale scale))
  read-picture)

(provide call-with-clip call-with-opacity call-with-translation draw-image! draw-image-scaled! draw-shadow! fill-path! fill-rect!
         fill-rounded-rect! stroke-line! stroke-rect! stroke-rounded-rect! gfx? gfx-size gfx-backing-scale gfx-set-smoothing!
         draw-text-layout! draw-text-layout-line!
         color/c color->hex color-over color-shade color-with-alpha contrast-ratio parse-color relative-luminance
         rgba rgba? rgba-red rgba-green rgba-blue rgba-alpha ink
         blur-filter blur-filter? blur-filter-sigma fade-filter fade-filter? fade-filter-opacity filter-value?
         rotate-filter rotate-filter? rotate-filter-degrees rotate-filter-origin saturate-filter saturate-filter? saturate-filter-amount
         scale-filter scale-filter? scale-filter-origin scale-filter-x scale-filter-y shift-filter shift-filter? shift-filter-x shift-filter-y
         tint-filter tint-filter? tint-filter-amount tint-filter-color
         font font? font-families font-features font-size font-slant font-weight font-with
         constraints constraints? constraints-bounded-h? constraints-bounded-w? constraints-clamp constraints-deflate constraints-max-h
         constraints-max-w constraints-min-h constraints-min-w constraints-tight? constraints-with-max loose tight unbounded
         max-damage merge-damage place-rect popup-position round-edge size size? size-w size-h
         rect rect? rect-x rect-y rect-w rect-h rect-right rect-bottom rect-contains? rect-empty? rect-intersect rect-translate rect-union
         icon-mirrors? icon-name? icon-names material material? material-fallback material-source system-materials
         paint/c gradient? gradient-stops linear-gradient linear-gradient? linear-gradient-from linear-gradient-length
         radial-gradient radial-gradient? radial-gradient-center radial-gradient-radius
         shadow shadow? shadow-blur shadow-color shadow-spread shadow-x shadow-y shadows/c side/c stops/c
         path drawing-path? path-scale path-steps picture? picture-pixels picture-scale picture-size pixels->picture
         affinity/c box-run? box-run-ascent box-run-descent box-run-width
         cluster cluster? cluster-from cluster-to cluster-rtl? cluster-w cluster-x
         layout-line? layout-line-baseline layout-line-clusters layout-line-from layout-line-height layout-line-to layout-line-top
         layout-line-width layout-line-x
         styled-run styled-run? styled-run-font styled-run-ink styled-run-text styled-run-underline?
         text-layout? text-layout-caret text-layout-height text-layout-hit text-layout-in-ink text-layout-ink text-layout-lines
         text-layout-move text-layout-rtl? text-layout-selection text-layout-step text-layout-text text-layout-width)

;; ---- looks and motion -----------------------------------------------------------------------------

;; A theme is a value, and a part may give its own elements another one. The window's own is not to be set from here.
(provide theme? theme/c theme-axes theme-axis theme-bold-font theme-color theme-colors theme-control-rules theme-effects theme-font
         theme-metric theme-metrics theme-style-names theme-text-style theme-type theme-value
         default-theme default-axes default-metrics default-text-styles default-control-themes
         dark-theme light-theme fluent-theme high-contrast-theme effect-names motion-durations semantic-roles type-sizes
         transition? transition-duration transition-easing transition-of easing/c spring mixable? interpolate
         cubic-bezier cubic-bezier? cubic-bezier-x1 cubic-bezier-x2 cubic-bezier-y1 cubic-bezier-y2)
(provide-owned make-theme theme-refine theme-set-control transition ease)

;; ---- input ----------------------------------------------------------------------------------------

(provide event? event-at event-mods event-time event-type event-x event-y
         edit-event? edit-event-time edit-event-type focus-event? focus-event-type
         gesture-event? gesture-event-angle gesture-event-direction gesture-event-mods gesture-event-phase gesture-event-scale
         gesture-event-time gesture-event-type gesture-event-x gesture-event-y
         key-event? key-event-key key-event-mods key-event-time key-event-type
         pointer-event? pointer-event-button pointer-event-clicks pointer-event-device pointer-event-id pointer-event-mods
         pointer-event-pressure pointer-event-time pointer-event-type pointer-event-x pointer-event-y
         shortcut-mod shortcut? text-event? text-event-length text-event-start text-event-text text-event-time text-event-type
         wheel-event? wheel-event-dx wheel-event-dy wheel-event-mods wheel-event-phase wheel-event-time wheel-event-x wheel-event-y
         wheel-notch wheel-step)

;; ---- drag and drop --------------------------------------------------------------------------------

(provide drag? drag-actions drag-dragged drag-on-end drag-preview drag-within-window? drag-data? drag-data-forms drag-data-text
         drag-data-value drop-action/c drop-target?
         drop-event? drop-event-action drop-event-actions drop-event-data drop-event-mods drop-event-x drop-event-y)
(provide-owned drag drop-target)

;; Without files: what is dropped would come as paths, which say nothing to a part that was not given the file.
(provide-through handed-without-files drag-data)
(define (handed-without-files f) (without-files (owned f)))
(provide-through not-asking-for-files request-drag-data)
(define (not-asking-for-files rallys)
  (define its (owned rallys))
  (define (request-drag-data data forms proc)
    (when (and (list? forms) (memq 'files forms)) (raise-arguments-error 'request-drag-data "a part is not given dropped files"))
    (its data forms proc))
  request-drag-data)

;; ---- an element of a part's own -------------------------------------------------------------------

;; Layout, paint and the rest run as the part, as a canvas's do (own-element.rkt). The names that reach the whole window stay out.
(provide define-element run-callback! properties element-data takes/c intrinsic-size)
(provide-owned zoom-behavior layout-child! place-child!)

;; ---- words, numbers and dates ---------------------------------------------------------------------

(provide date-style? locale-tag?)
;; They read how the system writes these, with a module that Rally loads at the first call. That is no file of the part's.
(provide-through kernels-own first-day-of-week format-date format-number parse-number plural)
