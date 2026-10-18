(module reader syntax/module-reader
  ;; `#lang rackmac/toolbar`: a toolbar layout read like Racket data, checked at compile time by the
  ;; module language. The app never runs these files; it parses them (rackmac/settings/grammar.rkt).
  rackmac/toolbar/language)
