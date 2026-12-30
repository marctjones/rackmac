#lang rackmac/part
(require rackmac/shell)
(mark-pattern! 'todo #px"\\bTODO\\b" #:color 'danger #:weight 'bold)
