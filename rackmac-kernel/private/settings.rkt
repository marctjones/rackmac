#lang racket/base
;; Settings as data (docs/KERNEL.md §3.6, §8.4): what a setting is, and the person's settings as a document value.
;;
;; The kernel does not know the grammar of the person's settings file: the settings service's kind reads that. What the
;; resolver needs from any such value is gen:settings, the list of lines it holds. The small kind here keeps lines as plain
;; data, so that settings work, and are tested, with no service loaded.
(require racket/generic racket/list racket/match racket/port "change.rkt" "presentable.rkt" "value.rkt" "scope.rkt" "data-reader.rkt")
(provide (struct-out setting-spec) make-setting-spec
         gen:settings settings? settings-lines (struct-out setting-line)
         (struct-out settings-value) setting-change setting-removal settings-kind datum->scope)

(struct setting-spec (name contract default doc scopes) #:transparent)
(define (make-setting-spec name contract default #:doc doc #:scopes [scopes scope-levels])
  (setting-spec name contract default doc scopes))

;; value: any. scope: where the line applies. line: its number in the file, or #f.
(struct setting-line (name value scope line) #:transparent)
(define-generics settings (settings-lines settings))   ; -> (listof setting-line?), a later line winning over an earlier

(struct settings-value (lines)
  #:transparent
  #:methods gen:settings
  [(define (settings-lines v) (settings-value-lines v))]
  #:methods gen:document
  [(define (document-encode v) (string->bytes/utf-8 (lines->string (settings-value-lines v))))
   (define (document-summary v) (format "Settings, ~a set" (length (settings-value-lines v))))]
  #:methods gen:presentable
  [(define (present-text v) (lines->string (settings-value-lines v)))
   (define (present-title v) "Settings")
   (define (text->value v text)
     (with-handlers ([exn:fail? (lambda (e) (list (text-problem 0 (string-length text) (exn-message e))))])
       (string->settings text)))])

;; ---- the file: (rackmac-settings 1 (name value [scope]) ...), one line each -----------------------

(define (lines->string lines)
  (string-append "(rackmac-settings 1"
                 (apply string-append
                        (for/list ([l (in-list lines)])
                          (define scope (scope->datum (setting-line-scope l)))
                          (format "\n ~s" (list* (setting-line-name l) (setting-line-value l) (if scope (list scope) '())))))
                 ")\n"))
(define (string->settings text)
  (match (call-with-input-string text read-data)
    [(list 'rackmac-settings 1 entries ...)
     (settings-value
      (for/list ([e (in-list entries)] [n (in-naturals 2)])
        (match e
          [(list (? symbol? name) value) (setting-line name value everywhere n)]
          [(list (? symbol? name) value scope) (setting-line name value (datum->scope scope) n)]
          [_ (error 'settings "line ~a is not (name value) or (name value scope): ~s" n e)])))]
    [_ (error 'settings "the file does not start with (rackmac-settings 1")]))

;; A document's scope is not written: a docref does not outlive the session (§3.1).
(define (scope->datum s)
  (match s
    [(scope 'everywhere _ _) #f]
    [(scope 'folder folder kind) `(folder ,(path->string folder) ,@(if kind (list kind) '()))]
    [(scope level name kind) `(,level ,name ,@(if kind (list kind) '()))]))
(define (datum->scope d)
  (match d
    [#f everywhere]
    [(list 'folder (? string? folder)) (in-folder folder)]
    [(list 'folder (? string? folder) (? symbol? kind)) (in-folder folder #:kind kind)]
    [(list 'region (? symbol? name)) (in-region name)]
    [(list 'region (? symbol? name) (? symbol? kind)) (in-region name #:kind kind)]
    [(list 'mode (? symbol? name)) (in-mode name)]
    [(list 'mode (? symbol? name) (? symbol? kind)) (in-mode name #:kind kind)]
    [(list 'kind (? symbol? name)) (in-kind name)]
    [_ (error 'settings "not a scope: ~s" d)]))

;; ---- changes --------------------------------------------------------------------------------------

;; Sets `name` at `scope` to the one element of `value`, or removes the line when that is #f.
(struct settings-change (name scope value)
  #:transparent
  #:methods gen:change
  [(define (change-apply c v)
     (match-define (settings-change name scope value) c)
     (define lines (settings-value-lines v))
     (define (it? l) (and (eq? (setting-line-name l) name) (equal? (setting-line-scope l) scope)))
     (define old (findf it? lines))
     (define rest (filter (lambda (l) (not (it? l))) lines))
     (define new (if value (append rest (list (setting-line name (car value) scope #f))) rest))
     (values (settings-value (renumber new))
             (settings-replace lines)))
   (define (change-rebase c over) c)])
(define (setting-change name value #:scope [scope everywhere]) (settings-change name scope (list value)))
(define (setting-removal name #:scope [scope everywhere]) (settings-change name scope #f))
;; The inverse puts the lines back as they were, in their order.
(struct settings-replace (lines)
  #:transparent
  #:methods gen:change
  [(define (change-apply c v) (values (settings-value (settings-replace-lines c)) (settings-replace (settings-value-lines v))))])
(define (renumber lines) (for/list ([l (in-list lines)] [n (in-naturals 2)]) (struct-copy setting-line l [line n])))

(define settings-kind
  (make-document-kind
   'settings
   #:value/c settings?
   #:decode (lambda (bytes #:source [source #f]) (string->settings (bytes->string/utf-8 bytes)))
   #:empty (lambda () (settings-value '()))
   #:examples (list (settings-value '())
                    (settings-value (list (setting-line 'editor.wrap #t everywhere 2)
                                          (setting-line 'editor.width 72 (in-kind 'markdown) 3))))
   #:doc "The person's settings, as plain data."))
