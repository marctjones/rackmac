#lang racket/base
;; The fonts of Office on a computer that lacks them. Free fonts whose letters are as wide come with Rackmac (fonts/, THIRD-PARTY-NOTICES.md), and one
;; of them answers to the name of the font that is missing, in this program only. So lines end where they did, and what is saved keeps its font's name.
;; An installed font is never replaced.
;;
;; A font is read when a text first names it, as each file takes about 12 ms: call office-font before the text is laid out.
(require racket/contract/base racket/runtime-path racket/string
         (only-in "../rally/rally/private/drawing/fonts.rkt" register-font-file!)     ; rally #522, and the next two
         (only-in "../rally/rally/private/drawing/current-backend.rkt" current-drawing-backend)
         (only-in "../rally/rally/private/drawing/drawing-backend.rkt" drawing-backend-families)
         "../rackmac-kernel/window.rkt")
(provide
 with-office-font
 (contract-out
  ;; The name to ask Rally for: the font's own, however it was written. Any string will do, as names come from files.
  [office-font (-> string? string?)]
  ;; whether a text in it is as wide as its program made it, or nearly: the font or its stand-in is there
  [font-there? (-> string? boolean?)]
  ;; (list name stand-in) for each font that has one
  [office-fonts (listof (list/c string? string?))]))

(define-runtime-path fonts "fonts")

;; Aptos has no free font of its widths, as far as is known. Carlito is narrower. DengXian and SimSun, Excel's own in Chinese, are for their letters and digits:
;; Chinese characters come from a font that has them.
(define office-fonts
  '(("Calibri" "Carlito") ("Calibri Light" "Carlito") ("Aptos" "Carlito") ("Aptos Display" "Carlito") ("Cambria" "Caladea")
    ("Arial" "LiberationSans") ("Helvetica" "LiberationSans") ("Times New Roman" "LiberationSerif") ("Times" "LiberationSerif")
    ("Courier New" "LiberationMono") ("Courier" "LiberationMono")
    ("DengXian" "Carlito") ("等线" "Carlito") ("SimSun" "LiberationSerif") ("宋体" "LiberationSerif") ("Arial Narrow" "Carlito") ("Tahoma" "LiberationSans")))
(define (key-of name) (string-foldcase (string-replace name " " "")))
(define by-name (for/hash ([f (in-list office-fonts)]) (values (key-of (car f)) f)))
;; Programs that make PDF files leave names such as "TimesNewRoman,Bold" and "ArialMT" behind. Rally takes no name with a comma.
(define (plain-name name)
  (define its (string-trim (car (regexp-match #rx"^[^,\u0000]*" (string-trim name #px"[\\s,\u0000]+" #:right? #f)))))
  (cond [(string=? its "") "Arial"]
        [(regexp-match #rx"^(Arial|TimesNewRoman|CourierNew)(PS)?MT$" its) => cadr]
        [else its]))
(define (files-of stand-in)
  (define folder (cond [(regexp-match? #rx"^Liberation" stand-in) "liberation"] [else (string-downcase stand-in)]))
  (for/list ([style (in-list '("Regular" "Bold" "Italic" "BoldItalic"))]) (build-path fonts folder (string-append stand-in "-" style ".ttf"))))

(define installed #f)
(define (installed? name)
  (unless installed
    (set! installed (for/hash ([n (in-list ((drawing-backend-families (current-drawing-backend))))]) (values (string-foldcase n) #t))))
  (hash-ref installed (string-foldcase name) #f))

;; The names that were seen to. Only once their files are read, so that another thread does not lay out a text without them. There is no lock, for a
;; part's thread can be ended while it holds one: a font that two threads register is there twice, which does no harm.
(define ready (make-hash))
(define (office-font said)
  (define name (plain-name said))
  (define known (hash-ref by-name (key-of name) #f))
  (cond
    [known
     (define its-name (car known))
     (unless (hash-ref ready its-name #f)
       (call-window (lambda ()
                      (unless (installed? its-name) (for ([file (in-list (files-of (cadr known)))]) (register-font-file! file its-name)))
                      (hash-set! ready its-name #t))))
     its-name]
    [else name]))

(define (font-there? said)
  (define name (plain-name said))
  (or (hash-has-key? by-name (key-of name)) (if installed (installed? name) (call-window (lambda () (installed? name))))))

;; For a name of Rally's that a part gets (passed.rkt): the font that its #:family names is there.
(define (with-office-font f)
  (procedure-rename
   (make-keyword-procedure
    (lambda (ks vs . args)
      (keyword-apply f ks (for/list ([k (in-list ks)] [v (in-list vs)]) (if (and (eq? k '#:family) (string? v)) (office-font v) v)) args)))
   (object-name f)))
