#lang racket/base
;; RTF files that are changed in the .docx document made of them and written back (rackmac-rtf/from-word.rkt).
(require file/sha1 net/base64 racket/file racket/list racket/runtime-path racket/string rackunit "../../rackmac-docx/made-of.rkt" "../../rackmac-docx/main.rkt" (only-in "../../rackmac-docx/package.rkt" part-data part-name pkg-parts) (only-in "../../rackmac-docx/sections.rkt" page page-width page-left) "../main.rkt" (only-in "../words.rkt" scope-of) "editing.rkt")
(define-runtime-path data "data")
(define (sample name) (file->bytes (build-path data name)))
(define me '("Me" "2026-02-02T03:04:00Z"))
(define (refused rx thunk) (check-exn (lambda (e) (and (exn:fail:user? e) (regexp-match? rx (exn-message e)))) thunk))
(define (has? bytes . all) (for ([s (in-list all)]) (check-true (string-contains? (bytes->string/latin-1 bytes) s) (format "~a is not in ~a" s bytes))))

;; One of everything, as Word writes it, and words that nobody knows.
(define rich
  (string->bytes/latin-1
   (string-append
    "{\\rtf1\\ansi\\ansicpg1252\\deff0{\\fonttbl{\\f0\\froman\\fcharset0 Times New Roman;}{\\f1\\fswiss\\fcharset0 Arial;}}{\\colortbl;\\red255\\green0\\blue0;}"
    "{\\stylesheet{\\snext0 Normal;}{\\s1\\sb240\\keepn\\outlinelevel0\\b\\fs32\\sbasedon0\\snext0 heading 1;}}"
    "{\\*\\listtable{\\list\\listtemplateid1\\listhybrid{\\listlevel\\levelnfc0\\levelstartat1{\\leveltext\\'02\\'00.;}{\\levelnumbers\\'01;}\\fi-360\\li720}\\listid7}}{\\*\\listoverridetable{\\listoverride\\listid7\\listoverridecount0\\ls1}}"
    "{\\*\\revtbl{Unknown;}{Ann;}}{\\info{\\author Ann}{\\title Kept}}{\\*\\mystery keep {me}}\\paperw12240\\paperh15840\\margl1440\\margr1440\\margt1440\\margb1440\\futureword7 "
    "\\sectd\\linex0{\\header\\pard\\plain Top \\chpgn\\par}"
    "\\pard\\plain\\s1\\sb240\\keepn\\outlinelevel0\\b\\fs32 Title\\par"
    "\\pard\\plain\\f0\\fs24\\strangepar3 Some {\\b bold} and {\\cf1\\f1\\oddword5 red} words, caf\\'e9 \\u8364?.\\par"
    "\\pard\\plain\\fs24 See {\\field{\\*\\fldinst HYPERLINK \"https://example.com/\"}{\\fldrslt{\\ul here}}} now{\\footnote\\pard\\plain\\chftn  Below}.\\par"
    "\\pard\\plain\\ls1\\ilvl0\\fi-360\\li720{\\listtext 1.\\tab}one\\par{\\listtext 2.\\tab}two\\par{\\listtext 3.\\tab}three\\par"
    "\\pard\\plain\\trowd\\trgaph108\\cellx3000\\cellx6000\\pard\\intbl a\\cell b\\cell\\row\\trowd\\trgaph108\\cellx3000\\cellx6000\\pard\\intbl c\\cell d\\cell\\row"
    "\\pard\\plain before{\\pict\\pngblip\\picw20\\pich10\\picwgoal300\\pichgoal150 89504e470d0a1a0a00}after\\par"
    "\\pard\\plain old{\\revised\\revauth1\\revdttm132255940 new}{\\object\\objemb{\\*\\objclass Thing}{\\*\\objdata 0102}{\\result shown}} end\\par}")))
(define (at s) (place rich s))
(define (after s) (+ (at s) (string-length s)))
(define all (list rich (sample "textedit.rtf") (sample "libreoffice.rtf") (empty-rtf-bytes)))

(test-case "a file that is not changed keeps its bytes"
  (for ([b (in-list all)]) (check-equal? (edited b) b)))

(test-case "a letter typed in any paragraph and taken away again changes that paragraph's words alone"
  (for ([b (in-list (take all 3))])
    (for ([line (in-list (settings-of b 'word-paragraph))])
      (define one (edited b (typed (first line) (first line) "x")))
      (check-false (equal? one b))
      (check-equal? (words (edited one (typed (first line) (add1 (first line)) ""))) (words b)))))

(test-case "what is beside the place of a change stays as it is written"
  (define b (edited rich (typed (after "tw") (after "tw") "X")))
  (define changed (caar (regexp-match-positions #rx#"{.listtext 2" rich)))
  (check-equal? (subbytes b 0 changed) (subbytes rich 0 changed))
  (has? b "{\\listtext 3.\\tab}three\\par\\pard\\plain\\trowd" "{\\*\\mystery keep {me}}" "\\futureword7" "{\\*\\objdata 0102}" "89504e470d0a1a0a00")
  ;; and in the paragraph itself what is not known here
  (has? (edited rich (typed (after "Some") (after "Some") "X")) "\\strangepar3" "\\oddword5"))

(test-case "letters that are signs of RTF, or in no code page"
  (define b (edited rich (typed (after "Some") (after "Some") "\t{\\}é漢😀")))
  (check-not-false (regexp-match? #rx"Some\t{\\\\}é漢😀 bold" (words b)))
  (check-true (for/and ([c (in-bytes b)]) (< c 128))))

(test-case "looks of letters and paragraphs"
  (define two (edited (empty-rtf-bytes) (typed 0 0 "Hello world\nSecond")))
  (define b (edited two (set-to 0 5 'bold #t) (set-to 6 11 'word-size 14) (set-to 0 5 'word-font "Georgia") (set-to 0 5 'word-color "#12ab34") (set-to 11 12 'align 'center) (set-to 12 18 'link "https://e.org/")))
  (check-equal? (settings-of b 'bold) '((0 5 #t)))
  (check-not-false (member '(6 11 14) (settings-of b 'word-size)))
  (check-not-false (member '(0 5 "Georgia") (settings-of b 'word-font)))
  (check-equal? (settings-of b 'align) '((11 12 center)))
  (has? b "HYPERLINK \"https://e.org/\"" "Georgia;" "\\red18\\green171\\blue52;")
  (define off (edited rich (set-to (at "bold") (after "bold") 'bold #f)))
  (check-false (findf (lambda (r) (= (first r) (at "bold"))) (settings-of off 'bold))))

(test-case "lists: numbers go on, one can be left, and new ones are made"
  (define more (edited rich (typed (after "one") (after "one") "\nnew")))
  (define (labels b) (map (lambda (r) (third (third r))) (settings-of b 'word-number)))
  (check-equal? (labels more) '("1." "2." "3." "4."))
  (has? more "{\\listtext 3.\\tab}two" "{\\listtext 4.\\tab}three")
  (define two-end (after "two"))
  (check-equal? (labels (edited rich (set-to two-end (add1 two-end) 'word-number #f))) '("1." "2."))
  (define made (edited (edited (empty-rtf-bytes) (typed 0 0 "One\nTwo")) (set-to 3 4 'word-number '("numbers-1" 0 "1." tab)) (set-to 7 8 'word-number '("numbers-1" 0 "2." tab))))
  (check-equal? (labels made) '("1." "2.")))

(define (through b f) (word->rtf (docx->bytes (f (open-docx (rtf->word b))))))
(test-case "notes, comments, page breaks, sections and pages"
  (define here (after "Some"))
  (has? (through rich (lambda (d) (with-footnote d here "New note" #f))) "New note" "Below")
  (has? (through rich (lambda (d) (with-note-changed d (sub1 (at ".\none")) "Other"))) "Other")
  (has? (edited rich (set-to (at "Some") here '(comment . "n1") '("Me" "2026-02-02T03:04:05Z" "One\nTwo" #f #f))) "{\\*\\atnauthor Me}" "One\\par Two")
  (has? (through rich (lambda (d) (with-page-break d here #f))) "\\page")
  (define apart (through rich (lambda (d) (with-section-break d here 'next-page))))
  (has? apart "\\sect")
  (define wide (through apart (lambda (d) (with-pages d '(1) (lambda (p) (page 'next-page 12000 9000 1000 800 600 400))))))
  (check-equal? (map page-width (docx-pages (open-docx (rtf->word wide)))) '(12240 12000))
  (define one (through rich (lambda (d) (with-pages d '(0) (lambda (p) (page 'next-page 12000 9000 1000 800 600 400))))))
  (check-equal? (map page-left (docx-pages (open-docx (rtf->word one)))) '(600))
  (has? one "\\paperw12000" "{\\header\\pard\\plain Top \\chpgn\\par}")
  (has? (through rich (lambda (d) (with-story d 0 'footer 'default "Page {page}"))) "{\\footer" "{\\header\\pard\\plain Top \\chpgn\\par}"))

(test-case "tracked changes"
  (define b (edited rich (set-to (at "words") (after "words") 'deleted me) (typed (at "words") (at "words") "NEW") (set-to (at "words") (+ 3 (at "words")) 'inserted me)))
  (check-equal? (words b) (string-replace (words rich) "words" "NEWwords"))
  (check-equal? (map (lambda (r) (first (third r))) (settings-of b 'inserted)) '("Me" "Ann"))
  (has? b "{\\*\\revtbl{Unknown;}{Ann;}{Me;}}"))

(test-case "typing in a cell, and what stays of its table"
  (define b (edited rich (typed (add1 (at "a\nb\n")) (add1 (at "a\nb\n")) "A")))
  (check-equal? (words b) (string-replace (words rich) "a\nb\n" "aA\nb\n"))
  (has? b "c\\cell d\\cell\\row"))

(test-case "any edits come back as they were made, or are refused in a sentence"
  (random-seed 7)
  (define (pick . l) (list-ref l (random (length l))))
  (for ([start (in-list (take all 3))])
    (define refusals
      (for/fold ([b start] [refusals 0] #:result refusals) ([_ (in-range 60)])
        (define s (words b))
        (define rows (append (settings-of b 'word-row) (settings-of b 'word-table)))
        (define ends (map first (append (settings-of b 'ends) rows)))
        (define a (let again () (define a (random (string-length s))) (if (assv a rows) (again) a)))
        (define z (let ([z (min (sub1 (string-length s)) (+ a (random 12)))]) (if (ormap (lambda (e) (<= a e (sub1 z))) ends) a z)))
        (define change
          (case (random 6)
            [(0 1) (typed a a (pick "x" " " "\n" "a\nb" "\t"))]
            [(2) (typed a z "")]
            [(3) (set-to a z (pick 'bold 'italic 'underline) (pick #t #f))]
            [(4) (set-to a z 'word-size (pick 14 7.5))]
            [(5) (set-to a z (pick 'inserted 'deleted) (pick me #f))]))
        (define new (with-handlers ([exn:fail:user? (lambda (e) #f)]) (edited b change)))
        (values (or new b) (if new refusals (add1 refusals)))))
    (check-true (< refusals 15) (format "~a of 60" refusals))))

(test-case "a .docx document of its own has nothing of the other format"
  (define alone (word-alone (rtf->word rich)))
  (check-false (word-original alone))
  (check-true (string-contains? (word-text-string (docx->text (open-docx alone))) "bold"))
  (refused #rx"was not read from" (lambda () (word->rtf alone))))

;; Words with capitals in them are of the row too, and what is said of the file is of no paragraph: neither may come before a letter that is typed.
(test-case "a new row says how wide it is as the one that it is like, once, and none of that is said of its letters"
  (define widths "\\ts11\\trftsWidth3\\trwWidth6000\\trftsWidthB3\\trftsWidthA3\\trwWidthA400")
  (define row (string-append "\\trowd\\trgaph108" widths "\\clNoWrap\\clftsWidth3\\clwWidth3000\\cellx3000\\clftsWidth3\\clwWidth3000\\cellx6000\\pard\\plain\\intbl a\\cell b\\cell\\row"))
  (define b (string->bytes/latin-1 (string-append "{\\rtf1\\ansi{\\fonttbl{\\f0 Arial;}}\\jcompress\\grfdocevents0\\deflang1033" row "\\pard\\plain end\\par}")))
  ;; a row like the first below it, with x and y in its cells
  (define (with-row t)
    (define (row-of s) (and (eq? (third s) 'word-row) (fourth s)))
    (define its (findf row-of (word-text-settings t)))
    (define at (second its))
    ((lambda (t) (word-text (word-text-string t)
                            (append (list (list (+ at 1) (+ at 2) 'ends 'cell) (list (+ at 3) (+ at 4) 'ends 'cell) (list (+ at 4) (+ at 5) 'ends 'row)
                                          (list (+ at 1) (+ at 2) 'word-paragraph "cell-1") (list (+ at 3) (+ at 4) 'word-paragraph "cell-2")
                                          (list (+ at 4) (+ at 5) 'word-row (append (take (row-of its) 2) '(new))))
                                    (word-text-settings t))))
     (word-text (string-append (substring (word-text-string t) 0 at) "x\ny\n\n" (substring (word-text-string t) at))
                (for/list ([s (in-list (word-text-settings t))])
                  (define (moved n) (if (or (> n at) (and (= n at) (>= (first s) at))) (+ n 5) n))
                  (list* (moved (first s)) (moved (second s)) (cddr s))))))
  (define new (bytes->string/latin-1 (edited b with-row)))
  (define (times rx) (length (regexp-match* rx new)))
  (check-equal? (times #rx"[\\]trowd") (times #rx"[\\]trwWidth6000") new)
  (check-equal? (times #rx"[\\]trowd") (times #rx"[\\]trwWidthA400") new)
  (check-equal? (times #rx"[\\]clwWidth") (times #rx"[\\]cellx") new)
  (check-equal? (times #rx"[\\]clNoWrap") (times #rx"[\\]trowd"))
  (check-equal? (times #rx"[\\]jcompress") 1)
  (check-true (> (times #rx"[\\]trowd") 1)))

(test-case "what words are about: rows with capitals, table styles, and the document"
  (for ([w (in-list '(trwWidth trwWidthA trwWidthB trftsWidth trftsWidthA clwWidth clftsWidth clFitText clNoWrap ts tsbrdrh tscellwidthfts tsvertalt tdfrmtxtLeft))]) (check-equal? (cons w (scope-of w)) (cons w 'row)))
  (for ([w (in-list '(jcompress grfdocevents truncex transmf themelang))]) (check-equal? (cons w (scope-of w)) (cons w 'document)))
  (for ([w (in-list '(b fs insrsid lang tsomething))]) (check-equal? (cons w (scope-of w)) (cons w 'letters))))

(define red          ; a picture that a person can see: 20 by 10 pixels
  (base64-decode #"iVBORw0KGgoAAAANSUhEUgAAABQAAAAKCAIAAAA7N+mxAAAAFUlEQVR42mO4oKBANmIY1TyqmRACAMc11IEgBcJdAAAAAElFTkSuQmCC"))
(test-case "Windows drawings in a file are pictures of the document"
  (define emf (bytes-append (integer->integer-bytes 1 4 #f #f) (make-bytes 36 0) #" EMF" (make-bytes 44 0)))
  (define wmf (bytes-append #"\1\0\t\0\0\3" (make-bytes 12 0)))
  (define (parts kind bs)
    (define d (open-docx (rtf->word (string->bytes/latin-1 (format "{\\rtf1\\ansi A {\\pict\\~a\\picw2540\\pich1270 ~a} B\\par}" kind (bytes->hex-string bs))))))
    (for*/list ([p (in-list (pkg-parts (docx-pkg d)))] [m (in-value (regexp-match #rx"media/.*[.]([a-z]+)$" (part-name p)))] #:when m) (cons (cadr m) (part-data p))))
  (check-equal? (parts "emfblip" emf) (list (cons "emf" emf)))
  (check-equal? (parts "wmetafile8" wmf) (list (cons "wmf" wmf)))
  (check-equal? (parts "emfblip" #"no drawing") '()))
(test-case "a new picture has its own bytes in the file and is as large as it was put there"
  (define b (through rich (lambda (d) (with-picture d (after "Some") red '(20 . 10) "A red one" #f))))
  (has? b "\\pngblip" "\\picwgoal300" "\\pichgoal150")
  (check-true (string-contains? (regexp-replace* #px"\\s" (string-downcase (bytes->string/latin-1 b)) "") (bytes->hex-string red))))

(test-case "the language of text is written, and one that is not known here stays as the file has it"
  (define b (string->bytes/latin-1 "{\\rtf1\\ansi\\deff0{\\fonttbl{\\f0 Arial;}}{\\stylesheet{\\lang1033 Normal;}}\\pard\\plain\\f0\\fs24\\lang1033 one {\\lang1031\\langnp1031 zwei} {\\lang65000 tri} {\\noproof xq}\\par}"))
  (check-equal? (settings-of b 'word-language) '((0 4 "en-US") (4 8 "de-DE") (8 9 "en-US") (12 13 "en-US") (13 15 none) (15 16 "en-US")))
  (check-equal? (edited b) b)
  (define typed-in (edited b (typed 10 10 "x")))
  (has? typed-in "\\lang65000" "\\noproof" "\\lang1031\\langnp1031")
  (define changed (edited b (set-to 0 4 'word-language "fr-CH") (set-to 4 8 'word-language "en-US") (set-to 9 12 'word-language 'none) (set-to 13 15 'word-language "cy-GB")))
  (check-equal? (settings-of changed 'word-language) '((0 4 "fr-CH") (4 9 "en-US") (9 12 none) (12 13 "en-US") (13 15 "cy-GB") (15 16 "en-US")))
  (check-false (regexp-match? #rx#"lang65000|langnp1031" changed)))

(test-case "a reference to a place in paragraphs that are only shown is not to nothing"
  (define b (string->bytes/latin-1 "{\\rtf1\\ansi\\pard See {\\field{\\*\\fldinst REF Here}{\\fldrslt there}} and {\\field{\\*\\fldinst REF Nowhere}{\\fldrslt gone}}\\par{\\field{\\*\\fldinst TOC}{\\fldrslt one\\par{\\*\\bkmkstart Here}there{\\*\\bkmkend Here}\\par two}}\\par}"))
  (check-equal? (filter (lambda (f) (equal? (first f) "REF")) (map (lambda (f) (list (field-type f) (field-status f))) (docx-fields (open-docx (rtf->word b))))) '(("REF" not-checked) ("REF" missing-target)))
  (check-equal? (edited b) b)
  (has? (edited b (typed 0 0 "x")) "xSee" "{\\*\\bkmkstart Here}there{\\*\\bkmkend Here}"))

(test-case "the lines and margins of a table: the row's gap, and what a cell says itself, whose top and left Word has the wrong way round"
  (define line "\\brdrs\\brdrw20")
  (define round-it (string-append* (for/list ([side (in-list '("clbrdrt" "clbrdrl" "clbrdrb" "clbrdrr"))]) (string-append "\\" side line))))
  (define (table cell-margins)
    (string->bytes/latin-1 (string-append "{\\rtf1\\ansi{\\fonttbl{\\f0 Arial;}}\\trowd\\trgaph150" round-it cell-margins "\\cellx3000" round-it cell-margins "\\cellx6000\\pard\\plain\\intbl a\\cell b\\cell\\row\\pard\\plain end\\par}")))
  (define (said b key) (map third (settings-of b key)))
  (check-equal? (said (table "") 'cell-margins) '((0 10 0 10)))
  (check-equal? (said (table "") 'table-lines) '((4/3 4/3)))
  (check-equal? (said (table "\\clpadt300\\clpadft3\\clpadl30\\clpadfl3") 'cell-margins) '((2 10 0 20))))

(test-case "how high a row is, where words stand in a cell, where the table is, and lines that are double or dotted"
  (define (table row cell)
    (string->bytes/latin-1 (string-append "{\\rtf1\\ansi{\\fonttbl{\\f0 Arial;}}\\trowd" row cell "\\cellx3000\\cellx6000\\pard\\plain\\intbl a\\cell b\\cell\\row\\pard\\plain end\\par}")))
  (define (said b key) (map third (settings-of b key)))
  (define b (table "\\trleft300\\trrh600" "\\clvertalc\\clbrdrt\\brdrdb\\brdrw15\\clbrdrb\\brdrdot\\brdrw15"))
  (check-equal? (map (lambda (key) (said b key)) '(row-height vertical-align table-indent table-align cell-top cell-bottom)) '((40) (center) (20) () ((3 #f double)) ((1 #f dotted))))
  (check-equal? (said (table "\\trqc\\trrh-300" "") 'table-align) '(center))
  (check-equal? (said (table "\\trqc\\trrh-300" "") 'row-height) '((exactly 20)))
  (check-equal? (edited b) b))
