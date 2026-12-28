#lang racket/base
;; Rally's editor for parts, `(require rackmac/editor)`, for a part with the grant (view elements): the text view, its decorations and
;; its commands, and what a text view's document is made with. docs/ELEMENTS.md says what is left out. The texts, changes and
;; histories of Rackmac's own documents are in rackmac/text and rackmac/undo, and the names that are there are not here too.
(require "../rally/rally/editor.rkt" "handed.rkt" "office-fonts.rkt" "passed.rkt")
;; Rally loads its readers and writers of HTML and RTF when one is first used. A part may do that in the background, where a module can be left half made (#923).
(void (html->styled-text "") (rtf->styled-text ""))
(provide-through with-office-font text-style)
(provide font-there?)
(provide-handed
 text-view text-view-dispatch! text-view-run! text-view-scroll-to! text-view-select! text-view-set-selection! text-document
 make-editor-state state-field state-filter state-reconfigure effect-type decoration-provider decoration-set-filter
 at-each-caret completion completions line-number-source search-source styled-text-source styled-text->clip inline-image
 inline-view transaction-filter transaction-listener)
(provide
 add-to-history-annotation annotation-type annotation-type? apply-transaction caret change-compose change-depends? change-joins?
 change-map-selection changes changes-apply changes-between changes-compose changes-compose* changes-depend? changes-empty
 changes-empty? changes-invert changes-length changes-map-pos changes-new-length changes-rebase changes-replacements
 changes-sections changes-single changes-touches? changes? completion-label completion-text completion? completions-choices
 completions-from completions? decoration decoration-from decoration-kind decoration-line decoration-mark decoration-provider?
 decoration-replace decoration-set decoration-set->list decoration-set-add decoration-set-count decoration-set-map
 decoration-set-remove-starting decoration-set? decoration-side decoration-source/c decoration-spec decoration-to
 decoration-widget decoration? decorations-in decorations-on-line editor-state-length editor-state-properties
 editor-state-selection editor-state-string editor-state-text editor-state? effect effect-map effect-of? effect-type?
 effect-value effect? empty-decoration-set empty-marker-set empty-rangeset ent ent-from ent-to ent-value ent? grapheme-floor
 grapheme-next grapheme-previous group-annotation gutter-mark gutter-mark-column gutter-mark-style gutter-mark-text gutter-mark?
 hide-range history-boundary-transaction history-children history-extension history-field history-limit history-moment-back
 history-moment-step history-moment-value history-moment? history-node-relies-on history-node-source history-node-undoes
 history-obstacle history-past history-path history-queues history-undo-at history-undo-plan html->styled-text
 initial-text-view-state inline-image-description inline-image-height inline-image-picture inline-image-width inline-image?
 inline-view-inputs inline-view? key->command keyed-change keyed-change? keyed-remove keyed-set label-annotation line-decoration
 line-look line-look-background line-look-borders line-look-gutter line-look-line-spacing line-look-prefix line-look-prefix-style line-look-style
 line-look-tab-stops line-look-wrap-prefix line-look? list->rangeset list-change
 list-change? list-changes-between list-splice make-history make-selection make-transaction marker marker-map marker-pos
 marker-set->list marker-set-add marker-set-count marker-set-map marker-set-position marker-set-ref marker-set-remove
 marker-set? marker-side marker? merge-text-styles multi-edit multi-insert-transaction multi-transaction parts-change
 parts-change? person-queue plain-text-style preedit preedit-length preedit-start preedit-text preedit? property-set-map
 property-set-paste property-set-put property-set-remove property-set-slice range-edit range-edit-from range-edit-ins
 range-edit-select range-edit-to range-edit? rangeset->list rangeset-at rangeset-insert rangeset-map rangeset-overlapping
 rangeset-remove-starting rangeset? redo-transaction relies-on-annotation remove-property-effect rep rep-del rep-ilen rep-ins
 rep? replace-range rope-append rope-byte-length rope-char-ref rope-delete rope-insert rope-lines-in rope-offset->byte
 rope-replace rtf->styled-text search-count search-error search-match? search-matches search-next search-previous
 search-replacements sel-range sel-range-anchor sel-range-empty? sel-range-from sel-range-head sel-range-to sel-range?
 selection-add selection-count selection-cursor selection-drop selection-length-ok? selection-main selection-main-index
 selection-map selection-range-at selection-ranges selection-select-matches selection-set-main selection-single
 selection-strings selection-update selection? set-property-effect shown-as shown-as-content shown-as-style shown-as?
 sorted-list->rangeset source-annotation state-decorations state-decorations-in state-dispatch state-dispatch/filtered
 state-field-name state-field-ref state-field? state-history state-past state-styled-text state-undo-plan style-range styled
 styled-priority styled-style styled-text styled-text->html styled-text->rtf styled-text-effects styled-text-join
 styled-text-keys styled-text-plain? styled-text-properties styled-text-property? styled-text-split styled-text-string
 styled-text? styled? text-commands text-find-all text-keymap/c text-search text-search-query text-search?
 text-style-background text-style-color text-style-family text-style-font text-style-size text-style-slant text-style-strike
 text-style-underline text-style-weight text-style? text-view-completion-list text-view-completions text-view-document
 text-view-position-at text-view-position-rect text-view-range-rects text-view-selection text-view-state-affinity
 text-view-state-anchor text-view-state-caret text-view-state-goal-x text-view-state-of text-view-state-offset
 text-view-state-others text-view-state-preedit text-view-state-scroll-x text-view-state-selection text-view-state-switched
 text-view-state-top text-view-state? text-view-style-names text-view-styles text-view-type text-view? time-annotation
 transaction-annotation transaction-changes transaction-doc-changed? transaction-effects transaction-filter?
 transaction-listener? transaction-new-selection transaction-selection transaction-start transaction-with-selection transaction?
 undo-at-transaction undo-plan-change undo-plan-dependents undo-plan-obstacle undo-plan-steps undo-plan? undo-queue
 undo-queue-name undo-queue? undo-transaction user-event-annotation value-change value-change? view-context-document
 view-context-extend? view-context-flow view-context-page view-context-state view-context-styled? view-context-styles
 view-context-time view-context? view-drop view-map view-move view-paste view-ranges view-replace view-reveal view-rows
 view-scroll view-scroll-fraction view-scroll-to-fraction view-selection-from view-selection-to virtual-text word-completions
 word-range
 ;; a text with tables in it, and what is said of its paragraphs
 insert-table property-step rich-text rich-text-change rich-text-extension rich-text-properties rich-text-rope rich-text-transaction state-rich-text table-text)
