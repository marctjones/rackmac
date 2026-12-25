#lang racket/base
;; What the evaluator of formulas is given and passes round. Without contracts, as these are read for every cell of a range.
(provide (struct-out zone) (struct-out place) (struct-out book))

(struct zone (sheet top left bottom right) #:transparent)       ; a range of cells: the index of the sheet, and its first and last rows and columns
(struct place (sheet row column rows columns))                  ; the cell that a formula is worked out for, and how far it is from the one that the text is for
;; value-at: (sheet row column) -> a value. each-value: (zone proc), proc: (row column value) for each that is not empty. rows-in: sheet -> up to the last row that
;; has something. zone-of: (reference place) -> a zone or #f. table-zone: (name words place) -> the same. named: (name place) -> the tree of its formula or #f, and the
;; place to work it out for. hidden: sheet -> its hidden rows. filtered: sheet -> the first and last row, as a pair, of each filter that is set there. formula-at: (sheet row column) -> the text or #f. found: a hash for what was looked up.
(struct book (value-at each-value rows-in zone-of table-zone named hidden filtered formula-at found date1904? today))
