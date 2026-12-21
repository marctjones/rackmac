#lang racket/base
;; Rackmac on Rally with racket/gui never loaded (the proof of concept, rackmac#703 and rally#20).
;; A ratchet: no module listed here has a require chain to racket/gui/base or mred. A module that
;; gains one fails with the chain. When a module moves off racket/gui, add it here.
(require rackunit racket/runtime-path "../tools/gui-free.rkt")

(define-runtime-path root "..")

(define gui-free-modules
  '(
    "rackmac/annotations.rkt"
    "rackmac/app.rkt"
    "rackmac/backup-restorers.rkt"
    "rackmac/buffer-caret.rkt"
    "rackmac/buffer.rkt"
    "rackmac/builtin-extensions.rkt"
    "rackmac/cheatsheet.rkt"
    "rackmac/command.rkt"
    "rackmac/context-menu.rkt"
    "rackmac/date-text.rkt"
    "rackmac/definition-site.rkt"
    "rackmac/document-kind.rkt"
    "rackmac/document-view.rkt"
    "rackmac/document.rkt"
    "rackmac/editor.rkt"
    "rackmac/eval.rkt"
    "rackmac/event-key.rkt"
    "rackmac/extension-budget.rkt"
    "rackmac/fileio.rkt"
    "rackmac/fuzzy.rkt"
    "rackmac/hook-names.rkt"
    "rackmac/hook.rkt"
    "rackmac/info.rkt"
    "rackmac/input.rkt"
    "rackmac/keymap.rkt"
    "rackmac/loader-info.rkt"
    "rackmac/menu-registry.rkt"
    "rackmac/mode.rkt"
    "rackmac/modes.rkt"
    "rackmac/no-front.rkt"
    "rackmac/note-source.rkt"
    "rackmac/owner.rkt"
    "rackmac/panel.rkt"
    "rackmac/paste-dispatch.rkt"
    "rackmac/patch.rkt"
    "rackmac/platform.rkt"
    "rackmac/projection.rkt"
    "rackmac/search.rkt"
    "rackmac/services-api.rkt"
    "rackmac/settings.rkt"
    "rackmac/smoke-registry.rkt"
    "rackmac/status.rkt"
    "rackmac/store.rkt"
    "rackmac/text-api.rkt"
    "rackmac/text-first.rkt"
    "rackmac/text-lib.rkt"
    "rackmac/toolbar.rkt"
    "rackmac/version.rkt"
    "rackmac/text-engine/caret-stops.rkt"
    "rackmac/text-engine/dirty-regions.rkt"
    "rackmac/text-engine/edit-planners.rkt"
    "rackmac/text-engine/engine-extensions.rkt"
    "rackmac/text-engine/ext-marks.rkt"
    "rackmac/text-engine/ext-transactions.rkt"
    "rackmac/text-engine/layout.rkt"
    "rackmac/text-engine/line-decorations.rkt"
    "rackmac/text-engine/link-openers.rkt"
    "rackmac/text-engine/live-docs.rkt"
    "rackmac/text-engine/mark-style.rkt"
    "rackmac/text-engine/note-view.rkt"
    "rackmac/text-engine/state-kind.rkt"
    "rackmac/text-engine/structure-install.rkt"
    "rackmac/text-engine/structure.rkt"
    "rackmac/text-engine/style-sources.rkt"
    "rackmac/text-engine/view-kinds.rkt"))

(for ([m (in-list gui-free-modules)])
  (test-case m
    (check-false (gui-chain (build-path root m)) m)))

;; The check itself finds a known chain, so an empty walk can't pass silently.
(test-case "the walk finds racket/gui through theme.rkt"
  (check-pred pair? (gui-chain (build-path root "rackmac/api.rkt"))))
