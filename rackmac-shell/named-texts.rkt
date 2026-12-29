#lang racket/base
;; The texts of files that a document names, such as `#+INCLUDE: "chapter.org"` in an Org file, for a part that puts them together for an export. The document can come from anybody, and what
;; is exported can go to anybody. So a file is only read when its name stands in the document, or in a file that was read for it, and when it is in the document's own folder or in one of
;; the person's folders of notes, wherever a link on the disk leads, and is not hidden there. The part gets the text and no path.
(require racket/contract/base racket/file racket/list racket/path racket/string
         "../rackmac-kernel/main.rkt" (only-in "../rackmac-kernel/files.rkt" below? may-be-granted? real-place) (only-in "../rackmac-kernel/part/text.rkt" document-text document?) (only-in "../rackmac-kernel/window.rkt" kernels-own)
         (only-in "../rally/rally/editor.rkt" rope->string) "entries.rkt" (only-in "folders.rkt" all-notes-folders) (only-in "links.rkt" link-place))
(provide
 (contract-out
  ;; For the document of a context, a procedure for a thread of the part's own. It is given a name as it is written, and the number of the text that it stands in, or #f for the document. It
  ;; gives a number for that file, the same each time, and its text; or a few words that say why not, such as "is not there".
  [named-texts (-> context? (-> string? (or/c #f exact-positive-integer?) (or/c string? (cons/c exact-positive-integer? string?))))]))

(define most-bytes (* 10 1024 1024))
(define (named-texts ctx)
  (define record (context-record ctx))
  (define source (and record (document-record-source record)))
  (define value (and record (document-record-value record)))
  (define folders (if (path? source) (cons (path-only source) (all-notes-folders)) '()))
  (define read '())                    ; (cons path text) of each file, the latest first
  (define (nth n) (and (<= n (length read)) (list-ref (reverse read) (sub1 n))))
  (kernels-own
   (lambda (name from)
     (define its (if from (nth from) (and (path? source) (document? value) (cons source (rope->string (document-text value))))))
     (define place (and its (link-place (plain-name name) (car its))))
     (cond
       [(not (path? source)) "starts from the folder of this one, which is not saved yet"]
       [(not (and its (string-contains? (cdr its) name))) "is not named in the document"]
       [(not (eq? (car place) 'path)) "cannot be read"]
       [else
        (define path (with-handlers ([exn:fail? (lambda (_) #f)]) (real-place (cadr place))))
        (define root (and path (findf (lambda (r) (and (directory-exists? r) (below? path r))) folders)))
        (cond
          [(not path) "is not there"]
          [(not root) "is outside the folder of this one and your folders of notes"]
          [(hidden-in? path (real-place root)) "is hidden, or in a hidden folder"]
          [(not (file-exists? path)) "is not there"]
          [(not (may-be-granted? path)) "cannot be read"]
          [(index-where read (lambda (r) (equal? (car r) path))) => (lambda (i) (cons (- (length read) i) (cdr (list-ref read i))))]
          [else
           (define text
             (with-handlers ([exn:fail? (lambda (e) (log-warning "rackmac: a file that is named was not read: ~a" (exn-message e)) "cannot be read")])
               (if (> (file-size path) most-bytes) "is too long"
                   (let ([bytes (file->bytes path)])
                     (define s (bytes->string/utf-8 bytes #\uFFFD))
                     (if (regexp-match? #rx"\0" s) "is not a text" (list (regexp-replace #rx"^\uFEFF" s "")))))))
           (cond [(string? text) text]
                 [else (set! read (cons (cons path (car text)) read)) (cons (length read) (car text))])])]))))
;; link-place takes what a link says, where % and # mean something.
(define (plain-name name) (regexp-replace* #rx"[%#+]" name (lambda (c) (case c [("%") "%25"] [("#") "%23"] [else "%2B"]))))
(define (hidden-in? path root) (for/or ([p (in-list (explode-path (find-relative-path root path)))]) (and (path? p) (regexp-match? #rx#"^[.]" (path->bytes p)))))
