#lang racket/base
;; What Does This Do? (rackmac #619): for a command, a key, a setting, a part or anything else that parts add to, who made it, who changes it
;; or stands in for it, and where that is written. All of it is the registry's: each entry has its owner and the place of its source. One
;; search finds all of these by name, and the names that a part can write.
;;
;; It is the shell's own and not a part: who registered what is not told to parts, since it says what the others do.
(require racket/contract/base racket/list racket/path racket/string
         (only-in "../rally/rally/main.rkt" button call-soon column computed open-window row scroll-area shortcut->string signal signal-peek
                  signal-ref signal-set! signal-view text window-closed? window-to-front!)
         (only-in "../rally/rally/element.rkt" menu-label-text) (only-in "../rally/rally/editor.rkt" rope->string selection-single)
         "../rackmac-kernel/main.rkt" (only-in "../rackmac-kernel/window.rkt" names-for-parts)
         (only-in "../rackmac-kernel/part/text.rkt" document? document-text) "entries.rkt" "files.rkt" "keys.rkt" "look.rkt" "menus.rkt" "own-keys.rkt" "part-name.rkt" "parts.rkt" "picker.rkt" "registry-changes.rkt" "shown-source.rkt" "start.rkt" "stop.rkt" "window.rkt" "workspace.rkt")
(provide what-does-this-do
         (contract-out
          ;; kind: a kind of the registry's, or 'key, 'part or 'name. key: what it is registered under; for a key, the chords in a row.
          [struct thing ([kind symbol?] [key any/c])]
          [things (-> (listof thing?))]
          [thing-title (-> thing? string?)]
          [thing-help (-> thing? (or/c #f string?))]      ; what it does, in a sentence or two
          [thing-lines-in-words (-> thing? (listof string?))]   ; who made it and who changes it
          [open-source! (-> (cons/c path? exact-positive-integer?) void?)]   ; shows the file with that line selected
          [explain! (-> thing? any)]))   ; the window about it, which is shown

(struct thing (kind key) #:transparent)

;; ---- what there is ----------------------------------------------------------------------------------

;; These say something about another thing, and are shown with that.
(define about-others '(owner undo-action wrap hook-entry service setting-value menu-item toolbar-item key-binding key-sequence settings-item
                       shipped-provider shipped-part part-library kernel-home workspace-source host-door))
(define (things)
  (append
   (for*/list ([k (in-list (registry-entries 'kind))] #:unless (memq (entry-key k) about-others)
               [key (in-list (remove-duplicates (map entry-key (registry-entries (entry-key k)))))])
     (thing (entry-key k) key))
   (for/list ([keys (in-list (remove-duplicates (append (hash-keys (bindings-here)) (map (lambda (e) (list (entry-key e))) (registry-entries 'key-binding))
                                                        (map entry-key (registry-entries 'key-sequence)))))])
     (thing 'key keys))
   (for/list ([id (in-list (remove-duplicates (map owner-id (loaded-owners))))]) (thing 'part id))
   (for*/list ([(library names) (in-hash (names-for-parts))] [n (in-list names)]) (thing 'name (cons library n)))))

;; What each key does in the document in front, with those of the preset, which are no entries.
(define (bindings-here)
  (define w (signal-peek workspace-signal))
  (bindings (chain-at w (active-view w))))

(define kind-words
  (hasheq 'command "Command" 'key "Key" 'setting "Setting" 'part "Part" 'name "Name for parts" 'service-slot "Service" 'hook "Hook" 'document-kind "Kind of document"
          'status-segment "Status line" 'kind "Kind of entry"))
(define (kind-title kind) (hash-ref kind-words kind (lambda () (capital (string-replace (symbol->string kind) "-" " ")))))
(define (capital s) (string-append (string-upcase (substring s 0 1)) (substring s 1)))

(define (thing-title t)
  (define key (thing-key t))
  (case (thing-kind t)
    [(command) (let ([c (value-of t)]) (if c (menu-label-text (command-title c)) (symbol->string key)))]
    [(key) (keys-title key)]
    [(part) (part-name key)]
    [(name) (symbol->string (cdr key))]
    [(panel) (let ([p (value-of t)]) (if p (panel-title p) (symbol->string key)))]
    [(menu) (let ([m (value-of t)]) (if m (menu-label-text (menu-title-label m)) (symbol->string key)))]
    [else (if (symbol? key) (symbol->string key) (format "~s" key))]))
(define (keys-title keys) (string-join (for/list ([k (in-list keys)]) (shortcut->string (chord->shortcut k))) " "))
;; As they are typed, so that a key can be found on a Mac too, where it is shown with signs.
(define (keys-typed keys) (string-join (for/list ([k (in-list keys)]) (string-replace (key-chord->string k) "Mod" (if (eq? (system-type) 'macosx) "Cmd" "Ctrl"))) " "))

(define (value-of t) (let ([e (registry-lookup (thing-kind t) (thing-key t))]) (and e (entry-value e))))

;; What it does, in a sentence or two, or #f.
(define (thing-help t)
  (define key (thing-key t))
  (case (thing-kind t)
    [(command) (let ([c (value-of t)]) (and c (command-help c)))]
    [(key) (let ([run (hash-ref (bindings-here) key #f)])
             (if run (format "~a runs ~a." (keys-typed key) (thing-title (thing 'command (invocation-template-command run)))) "It does nothing in the document in front."))]
    [(setting) (let ([s (value-of t)]) (and s (setting-spec-doc s)))]
    [(service-slot) (let ([s (value-of t)]) (and s (service-slot-doc s)))]
    [(part) (let ([o (owner-named key)])
              (cond [(not o) "It is not on."]
                    [(eq? (owner-from o) 'kernel) "What Rackmac does itself, and not in a part."]
                    [(null? (owner-requests o)) "It has access to nothing but what every part has."]
                    [else (string-append (string-join (map request-words (owner-requests o)) ". ") ".")]))]
    [(name) (if (eq? (car key) 'rackmac/part) "Every part can use it." (format "A part can use it after (require ~a)." (car key)))]
    [else (let ([e (registry-lookup (thing-kind t) key)]) (and e (entry-doc e)))]))
(define (owner-named id) (findf (lambda (o) (eq? (owner-id o) id)) (loaded-owners)))

;; ---- who has to do with it ---------------------------------------------------------------------------

;; what: what the entry does to the thing, in words after the name of its part.
(struct line (part what entry) #:transparent)
(define (line-of what) (lambda (e) (line (owner-id (entry-owner e)) (string-append (what e) (where-words (entry-scope e))) e)))
(define (lines-of what es) (map (line-of what) es))

;; What the person gave to commands (own-keys.rkt). says: a command and its chords -> words, or #f.
(define (own-key-lines says)
  (for*/list ([e (in-list (registry-entries 'setting-value 'keys.own))] [l (in-list (own-keys-now))] [words (in-value (says (car l) (cdr l)))] #:when words)
    ((line-of (lambda (_) words)) e)))

(define (thing-lines t)
  (define key (thing-key t))
  (define kind (thing-kind t))
  (case kind
    [(name) '()]
    [(part) (for*/list ([k (in-list (registry-entries 'kind))] #:unless (memq (entry-key k) '(owner undo-action shipped-provider shipped-part))
                        [e (in-list (reverse (registry-entries (entry-key k))))] #:when (eq? (owner-id (entry-owner e)) key))
              ((line-of (lambda (_) (adds-words e))) e))]
    [(key) (append (own-key-lines (lambda (name chords) (and (null? (cdr key)) (member (car key) chords) (format "has it run ~a" (thing-title (thing 'command name))))))
                   (lines-of runs-words (if (null? (cdr key)) (registry-entries 'key-binding (car key)) '()))
                   (lines-of runs-words (registry-entries 'key-sequence key))
                   (for*/list ([e (in-list (registry-entries 'key-preset))]
                               [l (in-list (entry-value e))] #:when (equal? (map key-chord (car l)) key))
                     ((line-of (lambda (_) (format "has it run ~a, in the set of keys named ~a" (command-words (cdr l)) (entry-key e)))) e)))]
    [else
     (define its (registry-entries kind key))   ; the newest first
     (define wraps (append-map entry-wraps its))
     (append
      (if (null? its) '()
          (append (lines-of (lambda (_) "stands in for it") (drop-right its 1)) (lines-of (lambda (_) "made it") (take-right its 1))))
      (lines-of (lambda (_) "changes what it does") (remove-duplicates wraps #:key entry-id))
      (case kind
        [(command)
         (define (runs-it? e) (eq? (invocation-template-command (entry-value e)) key))
         (append (own-key-lines (lambda (name chords)
                                  (and (eq? name key)
                                       (if (null? chords) "gives it no key" (format "gives it the key ~a, in place of others" (string-join (map keys-title (map list chords)) ", "))))))
                 (lines-of (lambda (e) (format "gives it the key ~a" (keys-title (list (entry-key e))))) (filter runs-it? (registry-entries 'key-binding)))
                 (lines-of (lambda (e) (format "gives it the keys ~a" (keys-title (entry-key e)))) (filter runs-it? (registry-entries 'key-sequence)))
                 (for*/list ([e (in-list (registry-entries 'key-preset))] [l (in-list (entry-value e))] #:when (eq? key (invocation-template-command (cdr l))))
                   ((line-of (lambda (_) (format "gives it the key ~a" (keys-title (map key-chord (car l)))))) e))
                 (lines-of (lambda (e) (format "puts it in the menu ~a" (menu-words (menu-item-menu (entry-value e)))))
                           (filter (lambda (e) (eq? key (menu-item-what (entry-value e)))) (registry-entries 'menu-item)))
                 (lines-of (lambda (_) "puts it in the toolbar") (filter (lambda (e) (eq? key (toolbar-item-what (entry-value e)))) (registry-entries 'toolbar-item))))]
        [(setting) (lines-of (lambda (e) (format "sets it to ~s" (entry-value e))) (registry-entries 'setting-value key))]
        [(hook) (lines-of (lambda (_) "does something then") (registry-entries 'hook-entry key))]
        [(service-slot) (let* ([offers (registry-entries 'service key)] [now (in-use (first its) offers)])
                          (lines-of (lambda (e) (if (eq? now e) "does this work now" "can do this work")) offers))]
        [else '()]))]))

(define (command-words template) (thing-title (thing 'command (invocation-template-command template))))
(define (runs-words e) (format "has it run ~a" (command-words (entry-value e))))
(define (menu-words name) (if (eq? name 'context) "of a right click" (thing-title (thing 'menu name))))
;; What an entry is among those of its part.
(define (adds-words e)
  (define key (entry-key e))
  (define v (entry-value e))
  (case (entry-kind e)
    [(key-binding) (format "Key ~a, which runs ~a" (keys-title (list key)) (command-words v))]
    [(key-sequence) (format "Keys ~a, which run ~a" (keys-title key) (command-words v))]
    [(menu-item) (format "Menu ~a: ~a" (menu-words (menu-item-menu v)) (if (symbol? (menu-item-what v)) (thing-title (thing 'command (menu-item-what v))) key))]
    [(toolbar-item) (format "Toolbar: ~a" (if (symbol? (toolbar-item-what v)) (thing-title (thing 'command (toolbar-item-what v))) key))]
    [(wrap) (format "Changes ~a ~a" (string-downcase (kind-title (car key))) (thing-title (thing (car key) (cdr key))))]
    [(setting-value) (format "Sets ~a to ~s" key v)]
    [(hook-entry) (format "Does something at ~a" key)]
    [(service) (format "Can do the work of ~a" key)]
    [else (format "~a: ~a" (kind-title (entry-kind e)) (thing-title (thing (entry-kind e) key)))]))
(define (where-words s)
  (define v (scope-value s))
  (define kind (if (scope-kind s) (format ", in documents of the kind ~a" (scope-kind s)) ""))
  (string-append
   (case (scope-level s)
     [(everywhere) ""]
     [(kind) (format ", in documents of the kind ~a" v)]
     [(mode) (format ", while ~a is on" v)]
     [(folder) (format ", in ~a" v)]
     [(document) ", in one document"]
     [else (format ", in a ~a" v)])
   kind))

;; The same as text, for the assistant.
(define (thing-lines-in-words t) (for/list ([l (in-list (thing-lines t))]) (format "~a ~a" (part-name (line-part l)) (line-what l))))

;; Which of the offers is used in the document in front: whom the person chose, or else Rackmac's own.
(define (in-use slot offers)
  (define service (entry-key slot))
  (cond
    [(service-slot-cell (entry-value slot)) (let ([o (appointed-provider service)]) (findf (lambda (e) (eq? (entry-owner e) o)) offers))]
    [else
     (define w (signal-peek workspace-signal))
     (define chosen (setting-ref (string->symbol (format "services.~a" service)) (chain-at w (active-view w))))
     (or (findf (lambda (e) (eq? (owner-id (entry-owner e)) chosen)) offers)
         (findf (lambda (e) (memq (owner-id (entry-owner e)) (cons 'kernel (shipped-parts)))) offers))]))

;; ---- the source -------------------------------------------------------------------------------------

;; Where it is written, as a path and a line, or #f: what is built into the program has no file on this computer.
;; A part's place names the file of its folder.
(define (source-of e)
  (define site (entry-site e))
  (define folder (owner-source (entry-owner e)))
  (define file
    (let ([named (and site (srcloc-source site))])
      (define name (if (symbol? named) (symbol->string named) named))
      (cond [(not (path-string? name)) #f]
            [(absolute-path? name) (simple-form-path name)]
            ;; what the person did not change of one of Rackmac's own is not in their folder
            [(path? folder) (let ([its (build-path folder name)])
                              (if (file-exists? its) its (build-path shipped-folder (symbol->string (owner-id (entry-owner e))) name)))]
            [else #f])))
  (and file (file-exists? file) (cons file (or (srcloc-line site) 1))))
(define (open-source! place)
  (define view (if (shipped-module (car place)) (let ([its (source-view! (car place))]) (when its (show-view! its)) its) (open-file! (car place))))
  (define record (and view (view-record (signal-peek workspace-signal) view)))
  (when (and record (document? (document-record-value record)))
    (define text (rope->string (document-text (document-record-value record))))
    (define breaks (regexp-match-positions* #rx"\n" text))
    (define n (min (- (cdr place) 1) (length breaks)))
    (define at (if (zero? n) 0 (cdr (list-ref breaks (sub1 n)))))
    (update-view! view #:selection (selection-single at (if (< n (length breaks)) (car (list-ref breaks n)) (string-length text)))))
  (void (open-shell!)))

;; ---- the window -------------------------------------------------------------------------------------

(define shown #f)
(define about (signal #f))
(define (explain! t)
  (void (signal-set! about t))
  (if (and shown (not (window-closed? shown)))
      (window-to-front! shown)
      (set! shown (open-window (hear-stop! (page)) #:title "What Does This Do?" #:width 620 #:height 520 #:min-width 420 #:min-height 240
                               #:menu-bar? #f #:follow-appearance window-theme #:owner (open-shell!))))
  shown)

(define (page)
  (define changes (registry-signal))
  (column #:align 'stretch
          (scroll-area #:grow 1
                       (signal-view (computed (lambda () (signal-ref changes) (define t (signal-ref about)) (list t (thing-title t) (thing-help t) (thing-lines t))) #:equal? equal?)
                                    (lambda (now) (apply explanation now))))
          (row #:padding 12 (button "Look Up Something Else\u2026" #:action offer-things))))

(define (explanation t title help lines)
  (define part (and (eq? (thing-kind t) 'part) (own-part-of (thing-key t))))
  (column #:padding 20 #:gap 12 #:align 'stretch
          (text title #:style-class 'heading #:wrap? #t)
          (text (string-append (kind-title (thing-kind t)) (name-words t)) #:font 'caption #:foreground 'text-2)
          (and help (text help #:wrap? #t))
          (and part (row (button "Edit" #:action (lambda () (void (open-source! (cons part 1)))))))
          (apply column #:gap 8 #:align 'stretch
                 (for/list ([l (in-list lines)])
                   (define source (source-of (line-entry l)))
                   (define words (if (eq? (thing-kind t) 'part) (line-what l) (format "~a ~a." (who (line-part l)) (line-what l))))
                   (row #:gap 12 #:align 'center
                        (text words #:grow 1 #:wrap? #t)
                        (and source (button "Show Source" #:name (format "Show Source: ~a" words) #:action (lambda () (open-source! source)))))))))
;; The name that a part uses for it, where that is not the title.
(define (name-words t) (if (and (symbol? (thing-key t)) (not (equal? (symbol->string (thing-key t)) (thing-title t)))) (format ", named ~a in a program" (thing-key t)) ""))
(define (who id) (case id [(kernel) "Rackmac"] [(person) "You"] [else (format "The part \u201C~a\u201D" (part-name id))]))
(define (own-part-of id)
  (define p (findf (lambda (p) (eq? (own-part-id p) id)) (own-parts)))
  (define file (and p (build-path (own-part-path p) "main.rkt")))
  (and file (file-exists? file) file))

;; ---- the search -------------------------------------------------------------------------------------

(define (offer-things)
  (define found
    (sort (for/list ([t (in-list (things))])
            (define title (thing-title t))
            (list t (cond [(eq? (thing-kind t) 'key) (let ([typed (keys-typed (thing-key t))]) (if (string=? typed title) title (format "~a  ~a" title typed)))]
                          [else title])))
          (lambda (a b) (or (< (rank (car a)) (rank (car b))) (and (= (rank (car a)) (rank (car b))) (string-ci<? (cadr a) (cadr b)))))))
  (pick! (pick-request "What Does This Do?" "A command, key, setting, part or name" #f
                       (for/list ([f (in-list found)] [i (in-naturals)]) (candidate i (cadr f) (kind-title (thing-kind (car f))) (thing-help (car f))))
                       #f "")
         (lambda (answer) (when answer (void (explain! (car (list-ref found (candidate-key answer)))))))))
(define order '(command key setting part panel service-slot hook document-kind))
(define (rank t) (or (index-of order (thing-kind t)) (if (eq? (thing-kind t) 'name) 100 50)))

(define-command (what-does-this-do)
  #:title "&What Does This Do?" #:help "Shows which part made a command, key, setting or anything else, which others change it, and where that is written." #:repeatable? #f
  (call-soon offer-things))
(void (register! 'menu-item 'what-does-this-do (menu-item 'what-does-this-do 'tools 10 20)))
