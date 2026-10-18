(module reader syntax/module-reader
  ;; `#lang rackmac/keymap`: shortcuts read like Racket data, checked at compile time by the module
  ;; language. The app never runs these files; it parses them (rackmac/settings/grammar.rkt).
  rackmac/keymap/language)
