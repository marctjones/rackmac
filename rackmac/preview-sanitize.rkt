#lang racket/base
;; Sanitizing a built preview (#431, docs/PUBLISHING-DESIGN.md principle 6). A Scribble document
;; is a program: in the sandbox it has no network, but it can read its own folder and Library
;; folder and write what it read into its output. This module runs in Rackmac's own process,
;; after the worker has exited (never inside the worker, which the document controls), and
;; rewrites the output folder so that nothing in it can load or navigate to anything outside it:
;;
;;   - every .html page is parsed and written out again by this module, from allow-lists of
;;     elements and attributes, with a strict Content-Security-Policy as the first thing in its
;;     <head>. A page that cannot be parsed is replaced by a stub (the build fails when it is the
;;     entry page);
;;   - every URL is checked the way a browser reads it: only same-folder relative paths (no
;;     query, no `..`), fragments, and data: images or fonts survive. A link to the web keeps its
;;     text and loses its href, since the policy cannot stop a click;
;;   - scripts: only Scribble's own files, recognized by the SHA-256 of their bytes (a document
;;     can write a file called scribble-common.js too), and only the two inline click handlers
;;     Scribble's contents list uses, allowed in the policy by hash. Everything else goes;
;;   - style sheets, <style> and style="": no backslash escapes, only known CSS functions and
;;     at-rules, and every url() checked like any other URL;
;;   - every other file is kept only if it is an image or font whose first bytes say so; links,
;;     SVG (it runs script when opened on its own) and anything unknown are deleted.
;;
;; Why an XML reader: Scribble writes its HTML with Racket's xml writer, so its real output is
;; well-formed XML, and `read-xml` (in the base distribution) reads it exactly and refuses
;; anything sloppier, which fails closed. html-lib's reader was tried and mis-read <script> and
;; <style> content. The reader is not what makes this safe, though: the browser only ever sees
;; what this module writes, which is lowercase allow-listed tags, double-quoted escaped
;; attributes, escaped text, no comments, and no raw-text element except <style> (checked to
;; hold no `<`) and an empty <script src>. For that restricted form an HTML parser and this
;; reader agree, so a value checked here is the value the browser gets.
(require racket/file racket/list racket/path racket/string net/base64 xml
         (only-in file/sha1 bytes->hex-string))
(provide sanitize-preview-folder! (struct-out preview-check)
         sanitize-page sanitize-css classify-url preview-csp reviewed-scripts
         allowed-handler? stub-page clear-folder! preview-max-files preview-max-bytes)

;; ---- the policy --------------------------------------------------------------------------------

;; `file:` rather than 'self': what 'self' means for a file: page differs between browsers.
;; `handler-hashes` are base64 SHA-256 digests of the inline handlers the page keeps.
(define (preview-csp handler-hashes)
  (string-append
   "default-src 'none'; script-src file:"
   (if (null? handler-hashes)
       ""
       (apply string-append " 'unsafe-hashes'"
              (for/list ([h (in-list handler-hashes)]) (format " 'sha256-~a'" h))))
   "; style-src file: 'unsafe-inline'; img-src file: data:; font-src file: data:; "
   "connect-src 'none'; media-src 'none'; object-src 'none'; frame-src 'none'; child-src 'none'; "
   "worker-src 'none'; manifest-src 'none'; base-uri 'none'; form-action 'none'"))

(define (sha256-base64 s)
  (bytes->string/utf-8 (base64-encode (sha256-bytes (string->bytes/utf-8 s)) #"")))

;; Scribble's own scripts as shipped with Racket 9.3 (scribble-lib), by SHA-256 of their bytes,
;; reviewed for #431. They make no request except manual-racket.js's fetch to
;; pkgs.racket-lang.org, which connect-src 'none' blocks and whose input (the x-source-pkg
;; attribute) is never kept. A Racket with different bytes loses its scripts (the page still
;; reads; the contents list does not fold) until the new files are reviewed and added here;
;; tests/preview-sanitize-test.rkt fails when the installed files stop matching, as the reminder.
(define reviewed-scripts
  (hash "b303e876b5eee1b70cc79cd0c429a63328be81f30af8a6ba9db9b57ba2f7dc12" "scribble-common.js"
        "e240fe1ff3b1812d7c5ea45ac5cff7af4e6b6afec31166be3b40725eccaceafd" "manual-racket.js"
        "564a7bdad116af2278f50ccb82c93a9c1b2453ec04ef4a4a18402801bebbd6f3" "figure.js"))

;; The inline handlers Scribble writes (html-render.rkt) that only fold its contents list.
;; GotoPLTRoot and DoSearchKey navigate, so they are not among them.
(define (allowed-handler? v)
  (or (regexp-match? #px"^TocviewToggle\\(this,\"tocview_[0-9]+\"\\);$" v)
      (string=? v "TocsetToggle();")))

;; ---- URLs --------------------------------------------------------------------------------------

;; What a browser does before parsing: trim C0 controls and spaces at both ends, drop every tab
;; and newline inside, and (file: being a special scheme) read `\` as `/`.
(define (clean-url s)
  (define n (string-length s))
  (define start (let loop ([i 0]) (if (and (< i n) (char<=? (string-ref s i) #\space)) (loop (add1 i)) i)))
  (define end (let loop ([j n]) (if (and (> j start) (char<=? (string-ref s (sub1 j)) #\space)) (loop (sub1 j)) j)))
  (regexp-replace* #rx"\\\\" (regexp-replace* #rx"[\t\n\r]" (substring s start end) "") "/"))

;; A same-folder relative path: its decoded segments, or #f. No query (scribble-common.js puts
;; a page's `ctxtname` argument into innerHTML), no `..`, no empty segment, and no escape that
;; decodes to a separator or a control character.
(define (local-segments s)
  (define path (car (regexp-split #rx"#" s)))
  (and (not (regexp-match? #rx"[?]" path))
       (not (regexp-match? #rx"%(?![0-9A-Fa-f][0-9A-Fa-f])" path))
       (let loop ([segs (regexp-split #rx"/" path)] [acc '()])
         (cond
           [(null? segs) (and (pair? acc) (reverse acc))]
           [else
            (define d (with-handlers ([exn:fail? (lambda (e) #f)])
                        (bytes->string/utf-8
                         (regexp-replace* #px"%([0-9A-Fa-f]{2})" (string->bytes/utf-8 (car segs))
                                          (lambda (all hex) (bytes (string->number (bytes->string/utf-8 hex) 16)))))))
            (cond
              [(not d) #f]
              [(equal? d ".") (loop (cdr segs) acc)]
              [(or (equal? d "") (equal? d "..") (regexp-match? #px"[/\\\\\u0000-\u001f\u007f]" d)) #f]
              [else (loop (cdr segs) (cons d acc))])]))))

;; -> (values kind cleaned), kind one of: empty fragment local data-image data-font web bad.
;; `web` is http(s), mailto, ftp or a protocol-relative `//host`; every other scheme is `bad`.
(define (classify-url raw)
  (define s (clean-url raw))
  (define m (regexp-match #px"^([A-Za-z][A-Za-z0-9+.-]*):" s))
  (define low (string-downcase s))
  (values
   (cond
     [(string=? s "") 'empty]
     [(char=? (string-ref s 0) #\#) 'fragment]
     [m (define scheme (string-downcase (cadr m)))
        (cond
          [(member scheme '("http" "https" "mailto" "ftp")) 'web]
          [(not (equal? scheme "data")) 'bad]
          [(regexp-match? #px"^data:image/(png|jpeg|gif|webp)[;,]" low) 'data-image]
          [(regexp-match? #px"^data:(font/(woff2?|ttf|otf|sfnt)|application/(x-)?font-(woff2?|ttf|sfnt|opentype)|application/vnd[.]ms-opentype)[;,]" low)
           'data-font]
          [else 'bad])]
     [(regexp-match? #rx"^//" s) 'web]
     [(regexp-match? #rx"^/" s) 'bad]
     [(local-segments s) 'local]
     [else 'bad])
   s))

(define (shorten s) (if (> (string-length s) 80) (string-append (substring s 0 77) "...") s))

;; ---- CSS ---------------------------------------------------------------------------------------

;; Functions that take no URL (url( is checked on its own). Not here, so refused: image-set,
;; image, src, cross-fade, element, attr, env, expression, url-prefix and anything newer.
(define (word-set s) (for/hash ([w (in-list (string-split s))]) (values w #t)))
(define css-functions
  (word-set
   (string-append
    "url rgb rgba hsl hsla hwb lab lch oklab oklch color color-mix light-dark calc min max clamp var "
    "linear-gradient radial-gradient conic-gradient repeating-linear-gradient repeating-radial-gradient "
    "repeating-conic-gradient -webkit-linear-gradient -moz-linear-gradient -ms-linear-gradient "
    "-o-linear-gradient -webkit-radial-gradient "
    "translate translatex translatey translatez translate3d rotate rotatex rotatey rotatez rotate3d "
    "scale scalex scaley scalez scale3d skew skewx skewy matrix matrix3d perspective "
    "format local counter counters blur brightness contrast drop-shadow grayscale hue-rotate invert "
    "opacity saturate sepia cubic-bezier steps minmax repeat fit-content "
    "not is where has nth-child nth-of-type nth-last-child nth-last-of-type lang dir "
    "rect inset circle ellipse polygon")))
(define css-at-rules
  (word-set "media font-face import supports keyframes -webkit-keyframes page charset layer container"))

;; Removes comments, keeping strings intact (no backslash reaches here, so a string ends at its
;; own quote or a newline). What this removes is never written out, so it cannot matter that a
;; browser might have drawn the comment's edges differently: the check runs on what is left.
(define (strip-css-comments s)
  (define out (open-output-string))
  (define n (string-length s))
  (let loop ([i 0] [q #f])                               ; q: the open string's quote
    (when (< i n)
      (define c (string-ref s i))
      (cond
        [q (write-char c out)
           (loop (add1 i) (if (or (char=? c q) (char=? c #\newline)) #f q))]
        [(and (char=? c #\/) (< (add1 i) n) (char=? (string-ref s (add1 i)) #\*))
         (define close (regexp-match-positions #rx"[*]/" s (+ i 2)))
         (loop (if close (cdar close) n) #f)]
        [else (write-char c out) (loop (add1 i) (and (memv c '(#\" #\')) c))])))
  (get-output-string out))

;; The argument of the url( whose `(` ends at `start`, or #f when it is not a plain one.
(define (css-url-argument s start)
  (define m (regexp-match #px"^[ \t\n\r\f]*(?:\"([^\"]*)\"|'([^']*)'|([^\"'() \t\n\r\f]*))[ \t\n\r\f]*\\)" s start))
  (and m (or (cadr m) (caddr m) (cadddr m))))

;; The CSS to write out instead of `s`, or #f when it is refused. The scan is deliberately
;; blunt: it looks at every `name(` and `@name` anywhere, strings included, so it can refuse
;; harmless CSS but cannot miss a real function or rule.
(define (sanitize-css s)
  (and (not (regexp-match? #rx"\\\\" s))                 ; escapes can spell url( or @import
       (let ([t (strip-css-comments s)])
         (and (for/and ([m (in-list (regexp-match-positions* #px"([-A-Za-z0-9_\u0080-\U10FFFF]+)\\(" t #:match-select values))])
                (define name (string-downcase (substring t (car (cadr m)) (cdr (cadr m)))))
                (and (hash-ref css-functions name #f)
                     (or (not (equal? name "url"))
                         (let ([arg (css-url-argument t (cdr (car m)))])
                           (and arg
                                (let-values ([(kind _) (classify-url arg)])
                                  (memq kind '(empty fragment local data-image data-font))))))))
              (for/and ([m (in-list (regexp-match-positions* #px"@([-A-Za-z0-9_\u0080-\U10FFFF]*)" t #:match-select values))])
                (define name (string-downcase (substring t (car (cadr m)) (cdr (cadr m)))))
                (and (hash-ref css-at-rules name #f)
                     ;; @import "x" takes a bare string as a URL; only the url( form, checked above.
                     (or (not (equal? name "import"))
                         (regexp-match? #px"^[ \t\n\r\f]*url\\(" t (cdr (car m))))))
              t))))

;; ---- pages -------------------------------------------------------------------------------------

(define (esc-text s)
  (regexp-replace* #rx"[&<>]" s (lambda (c) (case c [("&") "&amp;"] [("<") "&lt;"] [else "&gt;"]))))
(define (esc-attr s)
  (regexp-replace* #rx"[&<>\"]" s
                   (lambda (c) (case c [("&") "&amp;"] [("<") "&lt;"] [(">") "&gt;"] [else "&quot;"]))))

(define (names s) (for/hash ([n (in-list (string-split s))]) (values (string->symbol n) #t)))

;; Written as themselves. Anything else that is not dropped below is unwrapped: its content stays.
(define body-elements
  (names "div span p a section article nav header footer main aside h1 h2 h3 h4 h5 h6 blockquote pre code tt kbd samp var b i u s em strong small big sub sup strike del ins mark q cite abbr dfn br hr wbr ul ol li dl dt dd table caption thead tbody tfoot tr td th col colgroup img figure figcaption center address details summary"))
;; Written as <x .../>, which HTML reads as the same empty element (and XML can read back).
(define void-elements (names "br hr wbr img col meta link"))
;; Dropped with everything inside (compared ignoring case; any name with a `:` is dropped too).
(define dropped-elements
  (names "script style noscript template iframe frame frameset object embed applet param svg math textarea xmp noembed noframes plaintext form input button select option optgroup datalist output keygen base video audio source track canvas picture portal fencedframe html head body title meta link"))

(define global-attributes (names "class id title lang dir style data-pltdoc"))
(define attributes-by-element
  (hash 'a (names "href name onclick x-target-lift")
        'img (names "src alt width height align border")
        'table (names "cellspacing cellpadding border width align summary")
        'td (names "colspan rowspan align valign width nowrap scope headers abbr")
        'th (names "colspan rowspan align valign width nowrap scope headers abbr")
        'tr (names "align valign") 'thead (names "align valign") 'tbody (names "align valign") 'tfoot (names "align valign")
        'col (names "span width align valign") 'colgroup (names "span width align valign")
        'ol (names "start type reversed") 'ul (names "type") 'li (names "value")
        'div (names "align") 'p (names "align")
        ;; manual-racket.js shows these as text; x-source-pkg (its fetch) is not among them.
        'h1 (names "x-source-module x-part-tag x-part-prefixes align")
        'h2 (names "x-source-module x-part-tag x-part-prefixes align")
        'h3 (names "x-source-module x-part-tag x-part-prefixes align")
        'h4 (names "x-source-module x-part-tag x-part-prefixes align")
        'h5 (names "x-source-module x-part-tag x-part-prefixes align")
        'h6 (names "align")))

(define (attr-allowed? el a)
  (or (hash-ref global-attributes a #f) (hash-ref (hash-ref attributes-by-element el (hash)) a #f)))

(define (element-attrs e)
  (for/list ([a (in-list (element-attributes e))] #:when (string? (attribute-value a)))
    (cons (attribute-name a) (attribute-value a))))

(define (whitespace-pcdata? n) (and (pcdata? n) (regexp-match? #px"^\\s*$" (pcdata-string n))))

(define (entity->string n)
  (define t (entity-text n))
  (cond [(exact-nonnegative-integer? t) (format "&#~a;" t)]
        [(and (symbol? t) (regexp-match? #px"^[A-Za-z][A-Za-z0-9]{0,31}$" (symbol->string t)))
         (format "&~a;" t)]
        [else ""]))

;; The escaped text of a <title>: #f when it holds anything but text.
(define (plain-text content)
  (for/fold ([acc ""]) ([n (in-list content)])
    (cond [(not acc) #f]
          [(pcdata? n) (string-append acc (esc-text (pcdata-string n)))]
          [(entity? n) (string-append acc (entity->string n))]
          [else #f])))

;; Sanitizes one page. `dir` is the page's folder inside the output as a list of segments,
;; `kept` maps output-relative paths ("a/b.css") to 'script, 'css, 'image or 'font.
;; -> (values html-or-#f notes); #f means the page was refused.
(define (sanitize-page text #:dir [dir '()] #:kept [kept (hash)])
  (define notes '())
  (define (note! fmt . args) (set! notes (cons (apply format fmt args) notes)))
  (define hashes '())
  (define (key-of s) (let ([segs (local-segments s)]) (and segs (string-join (append dir segs) "/"))))
  (define doc
    (with-handlers ([exn:fail? (lambda (e) #f)])
      (parameterize ([read-comments #f] [collapse-whitespace #f] [xml-count-bytes #f])
        (read-xml (open-input-string text)))))
  (define root (and doc (document-element doc)))
  (define parts (and root (eq? (element-name root) 'html)
                     (filter (lambda (n) (not (whitespace-pcdata? n))) (element-content root))))
  (cond
    [(not (and parts (= (length parts) 2)
               (element? (car parts)) (eq? (element-name (car parts)) 'head)
               (element? (cadr parts)) (eq? (element-name (cadr parts)) 'body)))
     (values #f (list (if doc "the page is not laid out as <html><head>…</head><body>…</body></html>"
                          "the page could not be read as well-formed HTML")))]
    [else
     (define out (open-output-string))
     (define (w . ss) (for ([s (in-list ss)]) (write-string s out)))
     (define (emit-tag name attrs)
       (w "<" (symbol->string name))
       (for ([a (in-list attrs)]) (w " " (symbol->string (car a)) "=\"" (esc-attr (cdr a)) "\""))
       (w (if (hash-ref void-elements name #f) "/>" ">")))

     (define (script! e)
       (define a (element-attrs e))
       (define src (assq 'src a))
       (define type (assq 'type a))
       (define-values (kind url) (if src (classify-url (cdr src)) (values 'none "")))
       (cond
         [(not (andmap whitespace-pcdata? (element-content e))) (note! "an inline script")]
         [(and type (not (member (string-downcase (string-trim (cdr type))) '("text/javascript" "application/javascript"))))
          (note! "a script of type ~a" (cdr type))]
         [(and (eq? kind 'local) (eq? (hash-ref kept (key-of url) #f) 'script))
          (w "<script type=\"text/javascript\" src=\"" (esc-attr url) "\"></script>")]
         [else (note! "a script from ~a" (shorten url))]))

     ;; <style> is raw text to a browser (no entities, ends at the first `</style`), so its
     ;; content is written as it is, and must be plain text holding no `<`.
     (define (style! e)
       (define raw (and (andmap pcdata? (element-content e))
                        (apply string-append (map pcdata-string (element-content e)))))
       (define css (and raw (not (regexp-match? #rx"<" raw)) (sanitize-css raw)))
       (if css (w "<style>" css "</style>") (note! "a <style> block")))

     (define (link! e)
       (define a (element-attrs e))
       (define rel (assq 'rel a))
       (define href (assq 'href a))
       (define-values (kind url) (if href (classify-url (cdr href)) (values 'none "")))
       (cond
         [(and rel (equal? (string-downcase (string-trim (cdr rel))) "stylesheet")
               (eq? kind 'local) (eq? (hash-ref kept (key-of url) #f) 'css))
          (emit-tag 'link (append (list (cons 'rel "stylesheet") (cons 'type "text/css") (cons 'href url))
                                  (if (assq 'title a) (list (assq 'title a)) '())))]
         [else (note! "a <link~a> to ~a" (if rel (format " rel=~a" (cdr rel)) "") (shorten url))]))

     (define (meta! e)
       (define a (element-attrs e))
       (define name (assq 'name a))
       (define content (assq 'content a))
       (define http-equiv (assq 'http-equiv a))
       (cond
         [(and name (equal? (string-downcase (cdr name)) "viewport") content
               (regexp-match? #px"^[-A-Za-z0-9=.,; ]{0,200}$" (cdr content)))
          (emit-tag 'meta (list (cons 'name "viewport") (cons 'content (cdr content))))]
         ;; Scribble's own content-type meta is replaced by the charset one written first.
         [(and http-equiv (equal? (string-downcase (cdr http-equiv)) "content-type")) (void)]
         [http-equiv (note! "a <meta http-equiv=~a>" (cdr http-equiv))]
         [else (void)]))

     (define (head! e)
       (define titled? #f)
       (for ([n (in-list (element-content e))] #:when (element? n))
         (case (element-name n)
           [(title) (define t (plain-text (element-content n)))
                    (when (and t (not titled?)) (set! titled? #t) (w "<title>" t "</title>"))]
           [(link) (link! n)]
           [(script) (script! n)]
           [(style) (style! n)]
           [(meta) (meta! n)]
           [else (note! "a <~a> in the page's head" (element-name n))])))

     (define (attrs-for name e)
       (define web-title #f)
       (for/fold ([acc '()]
                  #:result (if web-title
                               ;; The text stays; the address is shown on hover, never followed.
                               (append (filter (lambda (p) (not (eq? (car p) 'title))) (reverse acc))
                                       (list (cons 'title web-title)))
                               (reverse acc)))
                 ([a (in-list (element-attrs e))])
         (define k (car a))
         (define v (cdr a))
         (cond
           [(not (attr-allowed? name k))
            (when (regexp-match? #rx"^on" (string-downcase (symbol->string k))) (note! "an event handler (~a)" k))
            acc]
           [(eq? k 'style) (let ([css (sanitize-css v)])
                             (if css (cons (cons k css) acc) (begin (note! "a style attribute") acc)))]
           [(eq? k 'onclick)
            (cond [(allowed-handler? v)
                   (define h (sha256-base64 v))
                   (unless (member h hashes) (set! hashes (cons h hashes)))
                   (cons a acc)]
                  [else (note! "an onclick handler") acc])]
           [(eq? k 'href)
            (define-values (kind url) (classify-url v))
            (case kind
              [(empty fragment local) (cons (cons k url) acc)]
              [(web) (note! "a link to ~a" (shorten url))
                     (set! web-title (format "Web link turned off in the preview: ~a" url))
                     acc]
              [else (unless (regexp-match? #px"^(?i:javascript):void\\(0\\);?$" url)
                      (note! "a link to ~a" (shorten url)))
                    acc])]
           [(eq? k 'src)
            (define-values (kind url) (classify-url v))
            ;; Only an image this folder really holds (checked by its first bytes).
            (if (or (eq? kind 'data-image) (and (eq? kind 'local) (eq? (hash-ref kept (key-of url) #f) 'image)))
                (cons (cons k url) acc)
                acc)]
           [else (cons a acc)])))

     (define (node! n)
       (cond
         [(pcdata? n) (w (esc-text (pcdata-string n)))]
         [(entity? n) (w (entity->string n))]
         [(element? n)
          (define name (element-name n))
          (define lname (string->symbol (string-downcase (symbol->string name))))
          (cond
            [(eq? name 'script) (script! n)]
            [(eq? name 'style) (style! n)]
            [(or (hash-ref dropped-elements lname #f) (regexp-match? #rx":" (symbol->string name)))
             (note! "a <~a>" name)]
            [(eq? name 'img)
             (define attrs (attrs-for 'img n))
             (if (assq 'src attrs)
                 (emit-tag 'img attrs)
                 (note! "an image from ~a"
                        (shorten (cond [(assq 'src (element-attrs n)) => cdr] [else "nowhere"]))))]
            [(hash-ref body-elements name #f)
             (emit-tag name (attrs-for name n))
             (unless (hash-ref void-elements name #f)
               (for-each node! (element-content n))
               (w "</" (symbol->string name) ">"))]
            [else (for-each node! (element-content n))])]
         [else (void)]))                                ; comments, processing instructions, CDATA

     (define head (car parts))
     (define body (cadr parts))
     (define head-html (begin (head! head) (begin0 (get-output-string out) (set! out (open-output-string)))))
     (emit-tag 'body (for/list ([a (in-list (element-attrs body))] #:when (memq (car a) '(id class))) a))
     (for-each node! (element-content body))
     (w "</body>")
     (define body-html (get-output-string out))
     (define lang (let ([l (assq 'lang (element-attrs root))])
                    (and l (regexp-match? #px"^[A-Za-z0-9-]{1,35}$" (cdr l)) (cdr l))))
     (values
      (string-append "<!DOCTYPE html>\n<html" (if lang (format " lang=\"~a\"" lang) "") "><head>"
                     "<meta charset=\"utf-8\"/>"
                     "<meta http-equiv=\"Content-Security-Policy\" content=\""
                     (esc-attr (preview-csp (reverse hashes))) "\"/>"
                     head-html "</head>" body-html "</html>\n")
      (reverse notes))]))

(define stub-page
  (string-append
   "<!DOCTYPE html>\n<html><head><meta charset=\"utf-8\"/>"
   "<meta http-equiv=\"Content-Security-Policy\" content=\"" (esc-attr (preview-csp '())) "\"/>"
   "<title>Preview</title></head><body><p>Rackmac removed this page of the preview because it "
   "could not check that the page is safe to show.</p></body></html>\n"))

;; ---- the folder --------------------------------------------------------------------------------

;; ok? is #f when the entry page itself was refused (problem says why); notes list, in plain
;; words, everything that was removed.
(struct preview-check (ok? problem notes) #:transparent)

;; Deletes every file and link under `dir`, never following a link out of it.
(define (clear-folder! dir)
  (for ([f (in-list (find-files (lambda (p) (or (link-exists? p) (file-exists? p))) dir #:follow-links? #f))])
    (delete-file f)))

;; This runs in Rackmac's own process on what a document wrote, so it has limits of its own:
;; beyond them the build fails. Parameters, so a test can reach them without writing gigabytes.
(define preview-max-files (make-parameter 5000))
(define preview-max-bytes (make-parameter (* 256 1024 1024)))   ; all files together
(define max-file-bytes (* 64 1024 1024))

(define (magic-ok? ext bs)
  (define (starts? prefix) (and (>= (bytes-length bs) (bytes-length prefix))
                                (equal? (subbytes bs 0 (bytes-length prefix)) prefix)))
  (case ext
    [("png") (starts? #"\211PNG\r\n\32\n")]
    [("jpg" "jpeg") (starts? #"\377\330\377")]
    [("gif") (or (starts? #"GIF87a") (starts? #"GIF89a"))]
    [("webp") (and (starts? #"RIFF") (>= (bytes-length bs) 12) (equal? (subbytes bs 8 12) #"WEBP"))]
    [("woff") (starts? #"wOFF")]
    [("woff2") (starts? #"wOF2")]
    [("ttf" "otf") (or (starts? #"\0\1\0\0") (starts? #"OTTO") (starts? #"true"))]
    [else #f]))

(define (write-text! p s)
  (call-with-output-file* p #:exists 'truncate/replace (lambda (o) (write-string s o) (void))))

;; Sanitizes the folder `dir` in place; `entry` is the name of the page Preview shows, directly
;; inside it. Call only after the build's process has exited.
(define (sanitize-preview-folder! dir entry)
  (define kept (make-hash))                             ; output-relative path -> its kind
  (define notes '())
  (define (note! fmt . args) (set! notes (cons (apply format fmt args) notes)))
  (define count 0)
  (define total 0)
  ;; Pass 1: delete links and unknown files, check style sheets, scripts, images and fonts, and
  ;; collect the pages. -> list of (segments . path), or a string saying which limit was passed.
  (define pages
    (let/ec escape
      (let walk ([d dir] [segs '()])
        (append*
         (for/list ([name (in-list (sort (directory-list d) path<?))])
           (set! count (add1 count))
           (when (> count (preview-max-files))
             (escape (format "the build wrote more than ~a files" (preview-max-files))))
           (define p (build-path d name))
           (define rel (append segs (list (path->string name))))
           (define rel-s (string-join rel "/"))
           (define ext (let ([e (path-get-extension name)]) (and e (string-downcase (substring (bytes->string/utf-8 e #\?) 1)))))
           (cond
             [(link-exists? p) (delete-file p) (note! "removed the link ~a" rel-s) '()]
             [(directory-exists? p) (walk p rel)]
             [(not (file-exists? p)) '()]
             [(begin (set! total (+ total (file-size p))) (> total (preview-max-bytes)))
              (escape (format "the build wrote more than ~a MB" (quotient (preview-max-bytes) (* 1024 1024))))]
             [(> (file-size p) max-file-bytes) (delete-file p) (note! "removed ~a (too large)" rel-s) '()]
             [(equal? ext "html") (list (cons rel p))]
             [(equal? ext "css")
              (define css (with-handlers ([exn:fail? (lambda (e) #f)])
                            (sanitize-css (bytes->string/utf-8 (file->bytes p)))))
              (cond [css (write-text! p css) (hash-set! kept rel-s 'css)]
                    [else (delete-file p) (note! "removed the style sheet ~a" rel-s)])
              '()]
             [(equal? ext "js")
              (define h (bytes->hex-string (sha256-bytes (file->bytes p))))
              (cond [(equal? (hash-ref reviewed-scripts h #f) (path->string name)) (hash-set! kept rel-s 'script)]
                    [else (delete-file p) (note! "removed the script ~a (not one of Scribble's own)" rel-s)])
              '()]
             [(and ext (magic-ok? ext (call-with-input-file* p (lambda (i) (let ([b (read-bytes 16 i)]) (if (eof-object? b) #"" b))))))
              (hash-set! kept rel-s (if (member ext '("woff" "woff2" "ttf" "otf")) 'font 'image))
              '()]
             [else (delete-file p) (note! "removed the file ~a" rel-s) '()]))))))
  (cond
    [(string? pages)
     (clear-folder! dir)
     (preview-check #f pages (reverse notes))]
    [else
     (define entry-ok?
       (for/fold ([ok? #f]) ([pg (in-list pages)])
         (define rel (car pg))
         (define text (bytes->string/utf-8 (file->bytes (cdr pg)) (integer->char #xFFFD)))
         (define-values (html page-notes) (sanitize-page text #:dir (drop-right rel 1) #:kept kept))
         (for ([n (in-list page-notes)]) (note! "~a: ~a" (string-join rel "/") n))
         (write-text! (cdr pg) (or html stub-page))
         (or ok? (and html (equal? rel (list entry))))))
     (preview-check entry-ok? (and (not entry-ok?) (format "~a could not be checked" entry)) (reverse notes))]))
