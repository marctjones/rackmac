#lang rackmac/part
(define-command (double-line ctx)
  "Writes the line of the caret once more below it."
  #:key "Mod+Alt+Shift+L"
  (define text (whole-text ctx))
  (define at (caret-position ctx))
  (define from (cdar (regexp-match-positions #rx"(?:.*\n)?" text 0 at)))
  (define to (caar (regexp-match-positions #rx"\n|$" text at)))
  (replace-text! ctx to to (string-append "\n" (substring text from to))))
