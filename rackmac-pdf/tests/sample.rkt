#lang racket/base
;; A real PDF file, written here so that what is in it is known: for tests with the released program that reads PDF files (docs/PDF.md). Its letters are in
;; fonts that it does not bring, Helvetica and one for Japanese, so the program has to find them.
(require racket/string)
(provide sample-pdf sample-japanese)

(define sample-japanese "\u65E5\u672C\u8A9E\u306E\u6587\u66F8")
(define (hex s) (string-append* (for/list ([b (in-bytes (let-values ([(bs _n _s) (bytes-convert (bytes-open-converter "UTF-8" "UTF-16BE") (string->bytes/utf-8 s))]) bs))])
                                  (string-append (if (< b 16) "0" "") (number->string b 16)))))

;; Three pages: i is upright, 612 by 792, with a link to the last page and one to the web; ii is turned by the file, so that it shows as 792 by 612; 1 has a red square of 100
;; points whose left top corner is at 72, 72. The outline leads to the first and the last.
(define (sample-pdf)
  (define (stream s) (format "<< /Length ~a >>\nstream\n~a\nendstream" (string-length s) s))
  (define (page content more) (format "<< /Type /Page /Parent 2 0 R /MediaBox [0 0 612 792] /Resources << /Font << /F 3 0 R /J 4 0 R >> >> /Contents ~a 0 R ~a >>" content more))
  (define objects
    (list "<< /Type /Catalog /Pages 2 0 R /Outlines 14 0 R /PageLabels << /Nums [0 << /S /r >> 2 << /S /D >>] >> >>"
          "<< /Type /Pages /Count 3 /Kids [7 0 R 8 0 R 9 0 R] >>"
          "<< /Type /Font /Subtype /Type1 /BaseFont /Helvetica >>"
          "<< /Type /Font /Subtype /Type0 /BaseFont /HeiseiKakuGo-W5 /Encoding /UniJIS-UTF16-H /DescendantFonts [5 0 R] >>"
          "<< /Type /Font /Subtype /CIDFontType0 /BaseFont /HeiseiKakuGo-W5 /CIDSystemInfo << /Registry (Adobe) /Ordering (Japan1) /Supplement 2 >> /FontDescriptor 6 0 R >>"
          "<< /Type /FontDescriptor /FontName /HeiseiKakuGo-W5 /Flags 4 /FontBBox [-92 -250 1010 922] /ItalicAngle 0 /Ascent 752 /Descent -221 /CapHeight 737 /StemV 114 >>"
          (page 10 "/Annots [13 0 R 17 0 R]")
          (page 11 "/Rotate 90")
          (page 12 "")
          (stream (format "BT /F 24 Tf 72 696 Td (Garden Open Day) Tj 0 -40 Td /F 12 Tf (See the last page) Tj 0 -20 Td (The web site) Tj 0 -60 Td /J 24 Tf <~a> Tj ET" (hex sample-japanese)))
          (stream "BT /F 24 Tf 72 696 Td (Scanned sideways) Tj ET")
          (stream "1 0 0 rg 72 620 100 100 re f 0 g BT /F 24 Tf 72 400 Td (The end of the garden) Tj ET")
          "<< /Type /Annot /Subtype /Link /Rect [72 652 170 668] /Border [0 0 0] /Dest [9 0 R /XYZ 0 424 0] >>"
          "<< /Type /Outlines /First 15 0 R /Last 16 0 R /Count 2 >>"
          "<< /Title (Welcome) /Parent 14 0 R /Next 16 0 R /Dest [7 0 R /XYZ 0 792 0] >>"
          "<< /Title (The end) /Parent 14 0 R /Prev 15 0 R /Dest [9 0 R /XYZ 0 424 0] >>"
          "<< /Type /Annot /Subtype /Link /Rect [72 632 150 648] /Border [0 0 0] /A << /S /URI /URI (https://example.com/garden) >> >>"))
  (define head "%PDF-1.7\n")
  (define said (for/list ([o (in-list objects)] [n (in-naturals 1)]) (format "~a 0 obj\n~a\nendobj\n" n o)))
  (define-values (places end) (for/fold ([places '()] [at (string-length head)] #:result (values (reverse places) at)) ([s (in-list said)]) (values (cons at places) (+ at (string-length s)))))
  (define (ten n) (string-append (make-string (- 10 (string-length (number->string n))) #\0) (number->string n)))
  (define count (add1 (length objects)))
  (string->bytes/latin-1
   (string-append head (string-append* said)
                  (format "xref\n0 ~a\n0000000000 65535 f \n~a" count (string-append* (for/list ([p (in-list places)]) (format "~a 00000 n \n" (ten p)))))
                  (format "trailer\n<< /Size ~a /Root 1 0 R >>\nstartxref\n~a\n%%EOF\n" count end))))
