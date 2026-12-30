#lang rackmac/part
(require rackmac/shell)
(before-saving! 'trim (lambda (text) (regexp-replace* #px"[ \t]+(?=\n|$)" text "")))
