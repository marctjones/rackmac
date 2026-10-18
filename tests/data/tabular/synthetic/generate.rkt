#lang racket/base
;; Writes the SYNTHETIC fixtures of tests/data/tabular/: files whose bytes are written by hand here to
;; reproduce the shapes DESIGN's table notes (docs/TABULAR-MODE-DESIGN.md §3.1) describe. None of them came
;; from Excel, Numbers or Google Sheets; that is what ../real/ is for. Run: racket generate.rkt
;; (writes next to this file; the output is committed, so this only matters when a shape is added).
(require racket/runtime-path racket/file)
(module test racket/base)   ; an empty test submodule, so `raco test tests` does not run this generator
(define-runtime-path here ".")
(define (out name . bs) (call-with-output-file (build-path here name) #:exists 'truncate (lambda (o) (for ([b bs]) (write-bytes b o)))))
(define (b . strs) (apply bytes-append (map string->bytes/utf-8 strs)))
(define (utf-16le s) (let ([c (bytes-open-converter "UTF-8" "UTF-16LE")]) (let-values ([(r n st) (bytes-convert c (string->bytes/utf-8 s))]) r)))

;; Each shape is a row of §3.1's table.
(out "lf-minimal.csv" (b "ID,Matter,Status\nPRIV-001,Smith v. Jones,Open\nPRIV-002,\"Acme, Inc.\",Closed\n"))
(out "crlf-every-field-quoted.csv" (b "\"ID\",\"Matter\",\"Status\"\r\n\"PRIV-001\",\"Smith v. Jones\",\"Open\"\r\n\"PRIV-002\",\"Acme, Inc.\",\"Closed\"\r\n"))
;; the shape a spreadsheet writes when a cell holds a typed line break: CRLF between records, a bare LF inside the cell
(out "crlf-records-bare-lf-in-cell.csv" (b "ID,Note,Status\r\nPRIV-001,\"first line\nsecond line\",Open\r\nPRIV-002,plain,Closed\r\n"))
(out "utf8-bom-crlf.csv" (bytes #xEF #xBB #xBF) (b "ID,Matter\r\nPRIV-001,Café Müller\r\n"))
(out "no-trailing-newline.csv" (b "a,b\n1,2"))
(out "two-trailing-newlines.csv" (b "a,b\n1,2\n\n"))
(out "spaces-after-delimiters-doubled-quotes.csv" (b "a, b, c\n1, \"say \"\"hi\"\"\", 3\n"))
(out "semicolon-decimal-comma.csv" (b "Betrag;Datum\n1234,50;17.10.2026\n99,00;01.11.2026\n"))
;; bytes 0x93 0x94 (curly quotes) and 0x80 (euro): not valid UTF-8; Windows-1252 text
(out "windows-1252.csv" (bytes-append (b "ID,Text\n1,") (bytes #x93) (b "quoted") (bytes #x94) (b " price ") (bytes #x80) (b "5\n")))
(out "utf-16le-bom-tab-crlf.txt" (bytes #xFF #xFE) (utf-16le "ID\tMatter\r\nPRIV-001\tSmith v. Jones\r\n"))
(out "cr-only.csv" (b "a,b\r1,2\r3,4\r"))
(out "leading-zeros-long-ids.csv" (b "ID,Bates,Range\n007,ABC0000000123,1-2\n00123,12345678901234567890,3-4\n"))
;; Concordance .dat: field separator DC4 (0x14), quote þ (0xFE) in Latin-1
(out "concordance.dat" (bytes-append (bytes #xFE) (b "BEGDOC") (bytes #xFE #x14 #xFE) (b "ENDDOC") (bytes #xFE #x0D #x0A)
                                     (bytes #xFE) (b "ABC000001") (bytes #xFE #x14 #xFE) (b "ABC000002") (bytes #xFE #x0D #x0A)))
(out "ragged-rows.csv" (b "a,b,c\n1,2\n3,4,5,6\n7,8,\n"))
(out "tab-separated.tsv" (b "ID\tMatter\tStatus\nPRIV-001\tSmith v. Jones\tOpen\nPRIV-002\tAcme, Inc.\tClosed\n"))
