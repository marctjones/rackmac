#lang racket/base
;; Scrub before sending (DESIGN.md §10's "Metadata scrub"): a copy of the document without what
;; should not leave the firm, each removal chosen and reported.
;;   #:revisions   'keep (default: no change to the text), 'accept or 'reject every tracked change
;;   #:comments?   remove comments, their ranges and references, and the reply and identity parts
;;   #:authors?    replace the author of whatever revisions and comments remain with "Author"
;;   #:properties? clear the author, last-modified-by, company and manager properties
;;   #:custom-properties?  remove custom properties too -- off by default, because a firm's document
;;                 management system keeps the document's ID there
;;   #:rsids?      remove rsid attributes and the settings' rsid table (identifiers of editing sessions)
;; -> (values package report), report a list of plain sentences. Hidden text is not removed: the
;; content report lists it, and the person decides.
(require racket/list racket/string "xml.rkt" "package.rkt" "model.rkt" "revisions.rkt")
(provide scrub-package)

;; Bottom-up; f gets the element as read and with its kids already mapped, and returns an element,
;; or #f to drop it.
(define (map-xml f e)
  (cond [(x? e) (f e (struct-copy x e [kids (filter values (map (lambda (k) (map-xml f k)) (x-kids e)))]))]
        [else e]))

(define comment-markers '(w:commentRangeStart w:commentRangeEnd w:commentReference))
(define comment-parts #rx"^word/(comments|commentsExtended|commentsIds|commentsExtensible|people)[.]xml$")
(define story-parts #rx"^word/(document|footnotes|endnotes|comments|header[0-9]*|footer[0-9]*)[.]xml$")

(define (scrub-package d #:revisions [revisions 'keep] #:comments? [comments? #t] #:authors? [authors? #t]
                       #:properties? [properties? #t] #:custom-properties? [custom? #f] #:rsids? [rsids? #t])
  (define report '())
  (define (said! fmt . args) (set! report (cons (apply format fmt args) report)))
  ;; 1. Tracked changes, through the model, in every story.
  (define before (length (list-revisions (docx-body d))))
  (define pk0
    (case revisions
      [(accept reject)
       (define-values (d2 parts n) (resolve-docx d (lambda (kind attrs) (if (eq? kind 'cell) #f revisions))))
       (when (> before 0) (said! "~a ~a tracked change~a in the body" (if (eq? revisions 'accept) "Accepted" "Rejected") before (if (= before 1) "" "s")))
       (when (> n 0) (said! "~a change~a Rackmac cannot resolve remain" n (if (= n 1) "" "s")))
       (docx->package d2 #:force? #t #:parts parts)]
      [else (when (> before 0) (said! "Kept ~a tracked change~a" before (if (= before 1) "" "s"))) (docx-pkg d)]))
  ;; 2-4. Comments, authors, rsids: XML transforms on every story part.
  (define n-comments
    (let ([c (package-xdoc pk0 "word/comments.xml")]) (if c (length (x-kids-named (xdoc-root c) 'w:comment)) 0)))
  (define (transform e)
    (map-xml
     (lambda (orig e)
       (cond
         [(and comments? (memq (x-name e) comment-markers)) #f]
         ;; A run that held a comment reference and is left with nothing but its properties goes.
         [(and comments? (eq? (x-name e) 'w:r)
               (ormap (lambda (k) (and (x? k) (eq? (x-name k) 'w:commentReference))) (x-kids orig))
               (andmap (lambda (k) (and (x? k) (eq? (x-name k) 'w:rPr))) (x-kids e)))
          #f]
         [else
          (define attrs (for/list ([a (in-list (x-attrs e))]
                                   #:unless (and rsids? (regexp-match? #rx"^w:rsid" (symbol->string (car a)))))
                          (cond [(and authors? (eq? (car a) 'w:author)) (cons 'w:author "Author")]
                                [(and authors? (eq? (car a) 'w:initials)) (cons 'w:initials "A")]
                                [else a])))
          (struct-copy x e [attrs attrs])]))
     e))
  (define pk1
    (for/fold ([pk pk0]) ([name (in-list (package-names pk0))])
      (define xd (and (regexp-match? #rx"[.]xml$" name) (package-xdoc pk name)))
      (cond
        [(not xd) pk]
        [(and comments? (regexp-match? comment-parts name))
         (package-set pk name (struct-copy xdoc xd [root (struct-copy x (xdoc-root xd) [kids '()])]))]
        [(regexp-match? story-parts name) (package-set pk name (struct-copy xdoc xd [root (transform (xdoc-root xd))]))]
        [(and rsids? (string=? name "word/settings.xml"))
         (package-set pk name (struct-copy xdoc xd [root (struct-copy x (xdoc-root xd)
                                                                      [kids (filter (lambda (k) (not (and (x? k) (eq? (x-name k) 'w:rsids)))) (x-kids (xdoc-root xd)))])]))]
        [else pk])))
  (when (and comments? (> n-comments 0)) (said! "Removed ~a comment~a" n-comments (if (= n-comments 1) "" "s")))
  (when authors? (said! "Replaced the author names on remaining changes and comments with \"Author\""))
  (when rsids? (said! "Removed the editing-session identifiers (rsids)"))
  ;; 5-6. Document properties.
  (define (clear-elements pk name locals)
    (define xd (package-xdoc pk name))
    (if xd
        (package-set pk name (struct-copy xdoc xd [root (struct-copy x (xdoc-root xd)
                                                                     [kids (for/list ([k (in-list (x-kids (xdoc-root xd)))])
                                                                             (if (and (x? k) (member (cadr (regexp-match #rx"([^:]*)$" (symbol->string (x-name k)))) locals))
                                                                                 (struct-copy x k [kids '()])
                                                                                 k))])]))
        pk))
  (define pk2 (if properties?
                  (let ([pk (clear-elements (clear-elements pk1 "docProps/core.xml" '("creator" "lastModifiedBy"))
                                            "docProps/app.xml" '("Company" "Manager"))])
                    (said! "Cleared the author, last-modified-by, company and manager properties")
                    pk)
                  pk1))
  (define pk3 (if (and custom? (package-ref pk2 "docProps/custom.xml"))
                  (let ([xd (package-xdoc pk2 "docProps/custom.xml")])
                    (said! "Removed the custom properties")
                    (package-set pk2 "docProps/custom.xml" (struct-copy xdoc xd [root (struct-copy x (xdoc-root xd) [kids '()])])))
                  pk2))
  (values pk3 (reverse report)))
