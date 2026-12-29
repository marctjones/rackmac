#lang racket/base
;; A note as a web page: one file that has its pictures in it, for a web site, a mail or whoever has neither Rackmac nor Word (rackmac #902). It asks nothing of the network and runs
;; nothing, and says so to the browser. It is light or dark as the reader's system is, and prints.
;;
;; As in the Word file (word.rkt), what only means something beside the note's other files is there as its words alone: a link to another note or to a file. A link to a heading of the
;; note leads there. The fields at the top of the note and hidden comments (<!-- -->) are not in it. <u>, <sub> and <sup> do what they say; other HTML is there as it is
;; written, as the note shows it.
(require racket/contract/base racket/list racket/string net/base64 net/uri-codec xml
         (prefix-in md: "../rackmac-markdown/main.rkt") "../rackmac-markdown/footnotes.rkt" "html-marks.rkt" (only-in "../rackmac-markdown/headings.rkt" inlines->text slug)
         (only-in "word.rkt" web-address word-picture-bytes word-picture-height word-picture-width word-picture?))
(provide
 (contract-out
  ;; picture and drawn: as for note->docx. Gives the page, and the targets of the pictures that are not there.
  [note->web-page (->* (md:document? #:title string? #:picture (-> string? (or/c #f word-picture?)))
                       (#:drawn (-> md:block? (or/c #f string? (cons/c word-picture? string?))))
                       (values string? (listof string?)))]))

;; Without <, > and &, which would be written otherwise in it.
(define look #<<css
:root { color-scheme: light dark; --line: #c8c8c8; --shade: #f3f3f3; --quiet: #595959; --link: #0a58ca; }
@media (prefers-color-scheme: dark) { :root { --line: #4a4a4a; --shade: #2a2a2a; --quiet: #b0b0b0; --link: #8ab4f8; } }
body { font: 1.0625rem/1.55 system-ui, "Segoe UI", sans-serif; max-width: 44rem; margin: 0 auto; padding: 2rem 1.25rem; overflow-wrap: break-word; }
h1, h2, h3, h4, h5, h6 { line-height: 1.25; margin: 1.6em 0 .5em; }
h1 { font-size: 1.8rem; } h2 { font-size: 1.4rem; } h3 { font-size: 1.2rem; } h4, h5, h6 { font-size: 1.0625rem; }
a { color: var(--link); }
img { max-width: 100%; height: auto; }
.drawn { background: #ffffff; border-radius: 6px; }
code { font-family: ui-monospace, Consolas, monospace; font-size: .92em; background: var(--shade); padding: .1em .3em; border-radius: 3px; }
pre { background: var(--shade); padding: .8rem 1rem; border-radius: 6px; overflow-x: auto; line-height: 1.4; }
pre code { padding: 0; background: none; }
blockquote { margin: 1em 0; padding: 0 0 0 1rem; border-left: 3px solid var(--line); color: var(--quiet); }
hr { border: 0; border-top: 1px solid var(--line); margin: 2em 0; }
.wide { overflow-x: auto; margin: 1em 0; }
table { border-collapse: collapse; }
th, td { border: 1px solid var(--line); padding: .35rem .6rem; text-align: left; vertical-align: top; }
th { background: var(--shade); }
li.task { list-style: none; }
.box { display: inline-block; width: 1.3em; margin-left: -1.3em; }
ol .box { margin-left: 0; }
.footnotes { border-top: 1px solid var(--line); margin-top: 3em; font-size: .92em; }
@media print { body { max-width: none; padding: 0; } h1, h2, h3, h4, h5, h6 { break-after: avoid; } pre, img, tr { break-inside: avoid; } }
css
  )
(define policy "default-src 'none'; img-src data:; style-src 'unsafe-inline'; base-uri 'none'; form-action 'none'")

(define (writable s) (list->string (for/list ([c (in-string s)] #:unless (or (and (char<? c #\space) (not (memv c '(#\tab #\newline)))) (memv c '(#\uFFFE #\uFFFF #\rubout)))) c)))
(define (comment? html) (regexp-match? #px"^\\s*(?:<!--.*?-->\\s*)+$" html))
(define (box-of task) (case task [(done) "\u2611"] [(cancelled) "\u2612"] [(in-progress) "\u25EA"] [else "\u2610"]))
(define (task-words task) (case task [(done) "Done"] [(cancelled) "Cancelled"] [(in-progress) "In progress"] [else "To do"]))

;; An element, as xml's x-expressions have it. kids: elements, strings, lists of them in any depth, and #f for what is not there.
(define (e name #:at [attributes '()] . kids)
  (list* name (for/list ([a (in-list attributes)]) (list (car a) (writable (cdr a)))) (contents kids)))
(define (contents kids)
  (let loop ([k kids] [after '()])
    (cond [(not k) after]
          [(null? k) after]
          [(string? k) (cons (writable k) after)]
          [(symbol? (car k)) (cons k after)]
          [else (loop (car k) (loop (cdr k) after))])))

(define (note->web-page doc #:title title #:picture picture #:drawn [drawn (lambda (_b) #f)])
  (define source (md:document-text doc))
  (define missing '())

  ;; ---- headings, which links lead to: the first with a name has it
  (define named (make-hash))             ; name -> heading
  (define (note-headings! b)
    (cond [(md:heading? b) (hash-ref! named (slug (inlines->text (md:block-inlines b))) b)]
          [(md:block-quote? b) (for-each note-headings! (md:block-quote-children b))]
          [(md:list-block? b) (for ([i (in-list (md:list-block-children b))]) (for-each note-headings! (md:list-item-children i)))]
          [else (void)]))
  (for-each note-headings! (md:document-children doc))
  (define (to-heading name) (let ([s (slug name)]) (and (not (string=? s "")) (hash-ref named s #f) (string-append "#" s))))

  ;; ---- footnotes, at the end of the page. A name with a point in it is no heading's
  (define notes (document-footnotes doc))
  (define (note-name f) (format "footnote.~a" (footnote-number f)))
  (define (mark-name f) (string-append (note-name f) ".mark"))
  (define (mark i)
    (define f (footnote-of notes i))
    (cond [f (define first? (eqv? (footnote-cited f) (md:inline-start i)))
             (e 'sup (e 'a #:at (append (if first? `((id . ,(mark-name f))) '()) `((href . ,(string-append "#" (note-name f))))) (number->string (footnote-number f))))]
          [else (written i)]))
  (define (footnotes)
    (define all (footnotes-all notes))
    (and (pair? all)
         (e 'section #:at '((class . "footnotes") (aria-label . "Footnotes"))
            (e 'ol (for/list ([f (in-list all)])
                     (e 'li #:at `((id . ,(note-name f)))
                        (inlines (footnote-words f) #f)
                        (and (footnote-cited f) (list " " (e 'a #:at `((href . ,(string-append "#" (mark-name f))) (aria-label . "Back to the text")) "\u21A9\uFE0E")))))))))

  ;; ---- inlines. link?: whether they are in a link, which has no other in it
  (define (written i) (substring source (md:inline-start i) (md:inline-end i)))
  (define (linked target link? make)
    (define to (and (not link?)
                    (or (web-address target) (and (regexp-match? #rx"^#." target) (to-heading (uri-decode (substring target 1)))))))
    (if to (e 'a #:at `((href . ,to)) (make #t)) (make link?)))
  (define (shown its about #:at [more '()])
    (define bytes (word-picture-bytes its))
    (e 'img #:at `((src . ,(format "data:~a;base64,~a" (type-of bytes) (base64-encode bytes #""))) (alt . ,about)
                   (width . ,(number->string (word-picture-width its))) (height . ,(number->string (word-picture-height its)))
                   ,@more)))
  (define (inlines is link?)
    (for/list ([i (in-list (html-marks is written))])
      (define (within name children) (e name (inlines children link?)))
      (cond
        [(html-mark? i) (within (string->symbol (html-mark-name i)) (html-mark-children i))]
        [(md:text? i) (md:text-value i)]
        [(md:soft-break? i) "\n"]
        [(md:hard-break? i) (e 'br)]
        [(md:strong? i) (within 'strong (md:strong-children i))]
        [(md:emph? i) (within 'em (md:emph-children i))]
        [(md:strike? i) (within 'del (md:strike-children i))]
        [(md:code-span? i) (e 'code (md:code-span-value i))]
        [(md:link? i) (linked (md:link-dest i) link? (lambda (link?) (if (null? (md:link-children i)) (md:link-dest i) (inlines (md:link-children i) link?))))]
        [(md:wiki-link? i)
         (define-values (target heading) (values (md:wiki-link-target i) (md:wiki-link-heading i)))
         (define here? (string=? target ""))
         (define words (or (md:wiki-link-alias i) (cond [here? (or heading "")] [heading (string-append target "#" heading)] [else target])))
         (define to (and here? heading (not link?) (to-heading heading)))
         (if to (e 'a #:at `((href . ,to)) words) words)]
        [(md:image? i)
         (define-values (target about) (values (md:image-dest i) (inlines->text (md:image-children i))))
         (define words (if (string=? about "") target about))
         (cond
           [(regexp-match? #px"^(?i:https?:)" target) (linked target link? (lambda (_) words))]                   ; nothing is fetched
           [(picture target) => (lambda (its) (shown its about))]
           [else (set! missing (cons target missing)) (format "[Picture: ~a]" words)])]
        [(md:state-keyword? i) (e 'strong (md:state-keyword-keyword i))]
        [(md:date-ref? i) (e 'time #:at `((datetime . ,(md:date-ref-date i))) (written i))]
        [(md:footnote-ref? i) (mark i)]
        [(md:raw-html? i)
         (define its (written i))
         (cond [(regexp-match? #px"^<(?i:br)\\s*/?>$" its) (e 'br)] [(comment? its) #f] [else its])]
        [else (written i)])))          ; a tag

  ;; ---- blocks
  (define (lines-of ls) (for/list ([l (in-list ls)]) (string-append (make-string (third l) #\space) (string-trim (substring source (first l) (second l)) #px"[\r\n]+" #:left? #f))))
  (define (code lines) (e 'pre (e 'code (string-join lines "\n" #:after-last "\n"))))
  ;; bare?: whether it is of an item of a list whose items stand close
  (define (paragraph b bare?)
    (define-values (before its-notes) (paragraph-parts (md:block-inlines b)))
    (cond [(and (null? before) (pair? its-notes)) #f]        ; footnotes alone, which are at the end
          [bare? (inlines before #f)]
          [else (e 'p (inlines before #f))]))
  (define (blocks bs [bare? #f])
    (for/list ([b (in-list bs)]) (list (or (and (not bare?) (as-drawn b)) (block b bare?)) "\n")))
  ;; It is drawn in dark ink on nothing.
  (define (as-drawn b)
    (define its (drawn b))
    (cond [(pair? its) (e 'p (shown (car its) (cdr its) #:at '((class . "drawn"))))]
          [(string? its) (e 'p (e 'em its))]
          [else #f]))
  (define (block b bare?)
    (cond
      [(md:heading? b)
       (define name (slug (inlines->text (md:block-inlines b))))
       (e (list-ref '(h1 h2 h3 h4 h5 h6) (sub1 (md:heading-level b)))
          #:at (if (and (not (string=? name "")) (eq? (hash-ref named name #f) b)) `((id . ,name)) '())
          (inlines (md:block-inlines b) #f))]
      [(md:paragraph? b) (paragraph b bare?)]
      [(md:code-block? b) (code (lines-of (md:code-block-lines b)))]
      [(md:html-block? b) (let ([its (lines-of (md:html-block-lines b))]) (and (not (comment? (string-join its "\n"))) (code its)))]
      [(md:thematic-break? b) (e 'hr)]
      [(md:block-quote? b) (e 'blockquote (blocks (md:block-quote-children b)))]
      [(md:list-block? b) (list-of b)]
      [(md:table? b) (table b)]
      [else #f]))                      ; the fields at the top, and the targets of links
  (define (list-of b)
    (define start (and (md:list-block-ordered? b) (md:list-block-start-number b)))
    (e (if (md:list-block-ordered? b) 'ol 'ul) #:at (if (and start (not (= start 1))) `((start . ,(number->string start))) '())
       (for/list ([i (in-list (md:list-block-children b))])
         (define task (md:list-item-task i))
         (define its (for/list ([k (in-list (md:list-item-children i))]) (list (block k (md:list-block-tight? b)) "\n")))
         (define box (and task (e 'span #:at `((class . "box") (role . "img") (aria-label . ,(task-words task))) (box-of task))))
         (list (e 'li #:at (if (and task (not start)) '((class . "task")) '()) (if box (box-first box its) its)) "\n"))))
  ;; In the first paragraph of the item, so that it stands beside the words.
  (define (box-first box its)
    (define all (contents its))
    (if (and (pair? all) (pair? (car all)) (eq? (caar all) 'p))
        (cons (list* 'p (cadar all) box (cddar all)) (cdr all))
        (cons box all)))
  (define (table b)
    (define (row cells name)
      (e 'tr (for/list ([c (in-list cells)] [a (in-list (md:table-alignments b))])
               (e name #:at (if a `((style . ,(format "text-align: ~a" a))) '()) (inlines (md:block-inlines c) #f)))))
    ;; the first line names the columns
    (e 'div #:at '((class . "wide"))
       (e 'table (e 'thead (row (md:table-head b) 'th))
          (and (pair? (md:table-rows b)) (e 'tbody (for/list ([r (in-list (md:table-rows b))]) (list (row r 'td) "\n")))))))

  (define body (e 'body "\n" (e 'main (blocks (md:document-children doc))) (footnotes) "\n"))
  (define page
    (e 'html
       (e 'head "\n" (e 'meta #:at '((charset . "utf-8"))) "\n" (e 'meta #:at `((http-equiv . "Content-Security-Policy") (content . ,policy))) "\n"
          (e 'meta #:at '((name . "viewport") (content . "width=device-width, initial-scale=1"))) (e 'meta #:at '((name . "referrer") (content . "no-referrer"))) "\n"
          (e 'title title) "\n" (e 'style look) "\n")
       "\n" body))
  (values (string-append "<!DOCTYPE html>\n" (parameterize ([empty-tag-shorthand html-empty-tags]) (xexpr->string page)) "\n") (remove-duplicates (reverse missing))))

(define (type-of bytes)
  (cond [(regexp-match? #rx#"^\211PNG" bytes) "image/png"] [(regexp-match? #rx#"^\377\330" bytes) "image/jpeg"] [(regexp-match? #rx#"^GIF" bytes) "image/gif"] [else "image/bmp"]))
