#lang racket/base
;; Files must round-trip byte-for-byte when nothing was edited, whatever their encoding
;; and line endings, and saving must never corrupt or half-write a file.
(require "no-front.rkt")   ; first: GUI tests must never take keyboard focus
(require rackunit racket/file racket/class racket/string "../rackmac/fileio.rkt" "timing.rkt")

(define (round-trip bs)
  (define-values (text enc eol note) (decode-file bs))
  (encode-text text enc eol))

(define samples
  (list #"plain ascii\n"
        #"line one\r\nline two\r\n"
        #"classic mac\rline two\r"
        #"caf\303\251 na\303\257ve \342\202\254\n"             ; UTF-8
        #"\357\273\277bom first\n"                              ; UTF-8 with BOM
        #"caf\351 cr\350me\n"                                   ; Latin-1 (invalid UTF-8)
        #"\377\376h\0i\0\n\0"                                   ; UTF-16 LE with BOM
        #"\376\377\0h\0i\0\n"                                   ; UTF-16 BE with BOM
        #"\377\376=\330\0\336\n\0"                              ; UTF-16 LE surrogate pair (U+1F600)
        #""
        #"no trailing newline"))

(test-case "unedited files round-trip byte-for-byte"
  (for ([bs samples]) (check-equal? (round-trip bs) bs (format "~s" bs))))

(test-case "detection: encoding, line ending, and the note shown to the user"
  (define (info bs) (call-with-values (lambda () (decode-file bs)) list))
  (check-equal? (cadr (info #"caf\303\251")) 'utf-8)
  (check-equal? (cadr (info #"caf\351")) 'latin-1)
  (check-regexp-match #rx"not valid UTF-8" (list-ref (info #"caf\351") 3))
  (check-equal? (cadr (info #"\357\273\277x")) 'utf-8-bom)
  (check-equal? (caddr (info #"a\r\nb")) "\r\n")
  (check-equal? (caddr (info #"a\rb")) "\r")
  (check-equal? (car (info #"a\r\nb\rc\n")) "a\nb\nc\n" "the text always uses \\n")
  (check-regexp-match #rx"mixes line endings" (list-ref (info #"a\r\nb\r\nc\n") 3))
  (check-equal? (caddr (info #"a\r\nb\r\nc\n")) "\r\n" "the majority wins")
  (check-false (list-ref (info #"plain\n") 3) "no note for an ordinary file"))

(test-case "binary files are recognised and cannot be encoded back"
  (define-values (text enc eol note) (decode-file #"PK\3\4\0\0binary"))
  (check-eq? enc 'binary)
  (check-regexp-match #rx"read-only" note)
  (check-exn exn:fail:rackmac-encoding? (lambda () (encode-text text enc eol))))

(test-case "a character Latin-1 cannot hold stops the save with a clear message"
  (check-exn (lambda (e) (and (exn:fail:rackmac-encoding? e) (regexp-match? #rx"€.*Latin-1" (exn-message e))))
             (lambda () (encode-text "price 5€" 'latin-1 "\n")))
  (check-equal? (encode-text "café" 'latin-1 "\n") #"caf\351"))

(test-case "edits keep the file's encoding and line endings"
  (define-values (text enc eol note) (decode-file #"a\r\nb\r\n"))
  (check-equal? (encode-text (string-append text "c\n") enc eol) #"a\r\nb\r\nc\r\n"))

(test-case "safe-write-bytes! replaces atomically and keeps permissions"
  (define dir (make-temporary-file "rm-io~a" 'directory))
  (define f (build-path dir "doc.txt"))
  (display-to-file "old" f)
  (file-or-directory-permissions f #o640)
  (safe-write-bytes! f #"new")
  (check-equal? (file->bytes f) #"new")
  (check-equal? (bitwise-and (file-or-directory-permissions f 'bits) #o777) #o640 "permissions kept")
  (check-equal? (map path->string (directory-list dir)) '("doc.txt") "no temp files left behind")
  (delete-directory/files dir))

(test-case "safe-write-bytes! writes through a symlink, leaving the link in place"
  (define dir (make-temporary-file "rm-io~a" 'directory))
  (define real (build-path dir "real.txt"))
  (define link (build-path dir "link.txt"))
  (display-to-file "old" real)
  (make-file-or-directory-link real link)
  (safe-write-bytes! link #"via link")
  (check-true (link-exists? link) "still a link")
  (check-equal? (file->bytes real) #"via link")
  (delete-directory/files dir))

(test-case "a failed write leaves the original untouched"
  (define dir (make-temporary-file "rm-io~a" 'directory))
  (define f (build-path dir "doc.txt"))
  (display-to-file "original" f)
  (file-or-directory-permissions dir #o500)                 ; the folder is read-only: no temp file possible
  (check-exn exn:fail? (lambda () (safe-write-bytes! f #"new")))
  (file-or-directory-permissions dir #o700)
  (check-equal? (file->string f) "original")
  (delete-directory/files dir))

(test-case "decode-text picks the encoding and leaves the line endings as the file has them"
  (define-values (text enc note) (decode-text #"one\r\ntwo\rthree\n"))
  (check-equal? text "one\r\ntwo\rthree\n")
  (check-eq? enc 'utf-8)
  (check-false note)
  (define-values (t2 e2 n2) (decode-text #"caf\351\r\n"))
  (check-equal? (list t2 e2) (list "café\r\n" 'latin-1))
  (check-true (string? n2) "the Latin-1 fallback still says so")
  (define-values (t3 e3 n3) (decode-text (bytes 1 0 2)))
  (check-eq? e3 'binary))

(test-case "a large file with no CR is decoded without a line-ending rewrite"
  ;; 11 MB of LF-only lines, the size of the CSV Track 4 measured (TABULAR-MODE-DESIGN §2.7)
  (define line #"alpha,beta,gamma,12345,2026-10-17,a longer cell of text\n")
  (define bs (apply bytes-append (for/list ([i (in-range (quotient (* 11 1024 1024) (bytes-length line)))]) line)))
  (collect-garbage)
  (define-values (r cpu real gc) (time-apply (lambda () (decode-file bs)) '()))
  (define-values (text enc eol note) (apply values r))
  (check-equal? (list enc eol note) '(utf-8 "\n" #f))
  (check-equal? (string-length text) (bytes-length bs))
  (check-true (< real (budget 600)) (format "decode-file took ~a ms" real)))

(test-case "line endings normalize to LF exactly, whatever the mix"
  (for ([bs (list #"" #"\r" #"\r\n" #"a\r" #"\r\r\n" #"a\nb" #"a\r\nb\rc\n\r" #"x\r\n\r\n\ry")])
    (define-values (text enc eol note) (decode-file bs))
    (check-equal? text (regexp-replace* #rx"\r\n?" (bytes->string/utf-8 bs) "\n") (format "~s" bs))))

(test-case "Windows-1252: bytes 0x80-0x9F decode as cp1252, round-trip, and are remembered (#434)"
  (define smart #"\223quoted\224 \226 \200 5 caf\351\r\n")
  (define-values (text enc eol note) (decode-file smart))
  (check-equal? text "\u201Cquoted\u201D \u2013 \u20AC 5 caf\u00E9\n")
  (check-eq? enc 'windows-1252)
  (check-equal? eol "\r\n")
  (check-regexp-match #rx"Windows-1252" note)
  (check-equal? (encoding-label enc) "Windows-1252")
  (check-equal? (encode-text text enc eol) smart "Save writes the same bytes")
  (check-equal? (encode-text "new \u201Cx\u201D" 'windows-1252 "\n") #"new \223x\224")
  (check-exn (lambda (e) (and (exn:fail:rackmac-encoding? e) (regexp-match? #rx"Windows-1252" (exn-message e))))
             (lambda () (encode-text "\u4E2D" 'windows-1252 "\n")))
  (check-exn exn:fail:rackmac-encoding? (lambda () (encode-text "\u0080" 'windows-1252 "\n"))
             "U+0080 has no cp1252 byte of its own"))

(test-case "Windows-1252: the five undefined bytes map to U+0081 etc. and round-trip"
  (for ([b '(#x81 #x8D #x8F #x90 #x9D)])
    (define bs (bytes 97 b 98))
    (define-values (text enc eol note) (decode-file bs))
    (check-eq? enc 'windows-1252)
    (check-equal? text (string #\a (integer->char b) #\b))
    (check-equal? (encode-text text enc eol) bs))
  (define all (apply bytes (for/list ([i 256] #:unless (zero? i)) i)))
  (define-values (t e n) (decode-text (bytes-append all #"\377")))
  (check-eq? e 'windows-1252)
  (check-equal? (encode-text t e "\n") (bytes-append all #"\377") "every non-NUL byte survives"))

(test-case "Windows-1252: a file with no bytes 0x80-0x9F stays Latin-1; valid UTF-8 is untouched"
  (check-eq? (cadr (call-with-values (lambda () (decode-file #"caf\351")) list)) 'latin-1)
  (check-eq? (cadr (call-with-values (lambda () (decode-file #"\342\200\234x")) list)) 'utf-8))
