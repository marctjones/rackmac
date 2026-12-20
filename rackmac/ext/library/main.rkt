#lang racket/base
;; The library extension (fast path): its entry module, written by tools/move-feature.rkt when it moved; edit by hand.
;; It requires each of its modules, so each is instantiated when the loader loads library. Not index-api.rkt: like api.rkt,
;; it is the Library's surface for extensions (index.rkt's queries again, with contracts), and api.rkt requires it.
(require "drop-link.rkt"
         "folders.rkt"
         "heading-keywords.rkt"
         "index-facts.rkt"
         "index.rkt"
         "linked-from.rkt"
         "new-note.rkt"
         "open-recent.rkt"
         "outline.rkt"
         "recents.rkt"
         "search-ui.rkt"
         "search.rkt"
         "sidebar.rkt"
         "start-screen.rkt"
         "watch.rkt"
         "wiki-ui.rkt"
         "wiki.rkt"
         "saved-searches.rkt"
         "ui/outline.rkt"
         "ui/start-screen.rkt"
         "ui/sidebar.rkt")
(module load-order racket/base (provide priority) (define priority 30))
