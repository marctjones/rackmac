(module reader syntax/module-reader
  ;; `#lang rackmac/settings`: data read like Racket, checked as settings entries at compile time
  ;; by the module language. The app never runs these files; it parses them (grammar.rkt).
  rackmac/settings/language)
