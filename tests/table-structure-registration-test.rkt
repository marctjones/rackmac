#lang racket/base
;; The table Language registers the CSV/TSV structure provider (D5b part 1, #557): loading the real
;; rackmac/lang-table.rkt is enough for `structure-provider-for 'table-mode` to give it.
(require "no-front.rkt")   ; first: GUI tests must never take keyboard focus
(require "isolated-home.rkt")   ; second: before any ../rackmac module reads a setting
(require rackunit
         "../rackmac/ext/tables/lang-table.rkt"
         (only-in "../rackmac/text-engine/structure.rkt" structure-provider-for)
         (only-in "../rackmac/ext/tables/csv-structure.rkt" table-structure-provider))

(test-case "table-mode's structure provider is the CSV/TSV one"
  (check-eq? (structure-provider-for 'table-mode) table-structure-provider))
