#lang rackmac/part
(wrap-function! 'markdown "look.rkt" 'look-headings
  (lambda (next look text)
    (filter (lambda (heading) (<= (car heading) 2)) (next look text))))
