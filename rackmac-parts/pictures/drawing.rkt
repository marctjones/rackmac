#lang rackmac/part
;; Changing the drawing in an SVG file (docs/SVG.md, "Changing one"): the commands, which are about what is chosen in the pane, and what the pane does when a person
;; chooses, drags, copies or deletes something. Each change is a piece of the file's bytes put in the place of another, so everything else in the file stays as it was written.
(require racket/list rackmac/documents rackmac/elements rackmac/pictures rackmac/shell "hold.rkt" "view.rkt")
(provide add-drawing-commands! (struct-out hearers) drawing-hearers drawing-change? apply-drawing-change changeable? empty-drawing)

(define (drawing-change? c) (and (list? c) (= (length c) 3) (exact-nonnegative-integer? (first c)) (bytes? (second c)) (bytes? (third c))))
(define (apply-drawing-change c data) (let-values ([(bytes back) (bytes-with-difference (first data) c)]) (values (cons bytes (rest data)) back)))

(define (bytes-of value) (and (kind-value? value) (first (kind-value-data value))))
;; By its beginning alone, for what is asked at every turn.
(define (changeable? value) (let ([bytes (bytes-of value)]) (and bytes (eq? (picture-format bytes) 'svg))))

;; What the last change was about, for the panes, which choose it when they have read that file: (cons bytes places), or #f.
(define to-choose #f)
;; change: of the things in the file as it is -> the file's new bytes, or a string that says why not; and where it says so, the places to choose then.
(define (commit! ctx label change)
  (define s (call-service 'documents 'read (context-document ctx)))
  (define bytes (bytes-of (snapshot-value s)))
  (define things (drawing-things bytes))
  (unless things (error "This drawing can only be looked at. Rackmac cannot follow how its file is written."))
  (define-values (new places) (call-with-values (lambda () (change things)) (case-lambda [(new) (values new #f)] [(new places) (values new places)])))
  (cond
    [(string? new) (error new)]
    [(equal? new bytes) (void)]
    [else
     (set! to-choose (and places (cons new places)))
     (unless (call-service 'documents 'commit-one (context-document ctx) (snapshot-version s) (kind-change 'picture (bytes-difference bytes new)) (hasheq 'label label))
       (error "The drawing has changed since. Try it again."))]))

;; Those that the pane runs itself, since they are about what is chosen in it.
(define names '())
(define (add-drawing-commands! here)
  (define (drawing? ctx) (changeable? (context-value ctx)))
  (define (add! name title help run applies arguments menu group order #:context [in-context #f] #:key [key #f])
    (register! 'command name (make-command name run #:title title #:help help #:applies applies #:arguments arguments) #:scope here)
    (register! 'menu-item name (menu-item name menu group order) #:scope here)
    (when in-context (register! 'menu-item (string->symbol (format "~a-here" name)) (menu-item name 'context (first in-context) (second in-context)) #:scope here))
    (when key (register! 'key-binding (key-chord key) (invocation-template name '()) #:scope here))
    (set! names (cons name names)))

  (register! 'menu 'drawing-insert (menu-title "&Insert" 24) #:scope here)
  (define (add-new! name title help label order form . asks)
    (add! name title help
          (lambda (ctx . answers) (commit! ctx label (lambda (v) (let-values ([(new place) (things-with-added v (if (null? answers) form (cons form (car answers))))]) (values new (list place))))))
          drawing? asks 'drawing-insert 10 order))
  (add-new! 'drawing-add-rectangle "&Rectangle" "Puts a rectangle in the drawing." "Rectangle" 10 'rectangle)
  (add-new! 'drawing-add-rounded "Rounded Rectan&gle" "Puts a rectangle with round corners in the drawing." "Rectangle" 20 'rounded)
  (add-new! 'drawing-add-oval "&Oval" "Puts an oval in the drawing." "Oval" 30 'oval)
  (add-new! 'drawing-add-diamond "&Diamond" "Puts a diamond in the drawing, as for a decision." "Diamond" 40 'diamond)
  (add-new! 'drawing-add-line "&Line" "Puts a line in the drawing." "Line" 50 'line)
  (add-new! 'drawing-add-arrow "&Arrow" "Puts an arrow in the drawing." "Arrow" 60 'arrow)
  (add-new! 'drawing-add-words "&Words\u2026" "Puts the words you type in the drawing." "Words" 70 'words (make-argument 'words string-type #:prompt "Words"))

  ;; What is chosen.
  (define chosen (make-argument 'chosen value-type #:from-subject? #t))
  (define (places-here ctx) (if (drawing? ctx) (drawing-selection-places (drawing-selection-in (context-subject ctx))) '()))
  (define ((at-least n) ctx) (>= (length (places-here ctx)) n))
  (define (things-here ctx) (drawing-things (bytes-of (context-value ctx))))
  (define (places-of c v)
    (when (null? (drawing-selection-places c)) (error "Choose something in the drawing first."))
    (or (drawing-selection-places-in c v) (error "The drawing has changed since. Try it again.")))
  (define ((changes label change) ctx c . answers) (commit! ctx label (lambda (v) (apply change v (places-of c v) answers))))
  ;; of the things, one after the other: those that have nothing of the kind are passed over, unless none has
  (define ((each change) v places answer)
    (define-values (bytes why)
      (for/fold ([bytes (things-bytes v)] [why #f] #:result (values bytes (and (equal? bytes (things-bytes v)) why))) ([p (in-list places)])
        (define new (change (if (eq? bytes (things-bytes v)) v (drawing-things bytes)) p answer))
        (if (string? new) (values bytes new) (values new why))))
    (or why bytes))
  (define (paints which) (each (lambda (v p color) (things-with-color v p which (paint-code color)))))
  (define (paint-argument) (make-argument 'color paint-type #:prompt "Color"))
  (add! 'drawing-fill-color "&Fill Color\u2026" "Fills what is chosen with the color you pick, or with none." (changes "Fill Color" (paints 'fill)) (at-least 1) (list chosen (paint-argument)) 'picture 50 10 #:context '(6 10))
  (add! 'drawing-line-color "Li&ne Color\u2026" "Gives the chosen line, or the line around what is chosen, the color you pick, or none." (changes "Line Color" (paints 'stroke)) (at-least 1) (list chosen (paint-argument)) 'picture 50 20
        #:context '(6 20))
  ;; which: 'stroke-width or 'font-size. In the drawing's pixels.
  (define ((size-here which) ctx)
    (define v (and (pair? (places-here ctx)) (things-here ctx)))
    (define size (and v (for/or ([p (in-list (places-here ctx))]) (thing-size v p which))))
    (and size (let ([tenths (inexact->exact (round (* 10 size)))]) (if (zero? (remainder tenths 10)) (quotient tenths 10) (/ tenths 10.0)))))
  (define (sizes which)
    (each (lambda (v p size) (if (<= 0.1 size 1000) (things-with-size v p which size) "Type a number from 0.1 to 1000."))))
  (define (add-size! name title help label which order)
    (add! name title help (changes label (sizes which)) (lambda (ctx) (and ((size-here which) ctx) #t)) (list chosen (make-argument 'size number-type #:prompt "Size in pixels" #:default (size-here which)))
          'picture 50 order #:context (list 6 order)))
  (add-size! 'drawing-line-width "Line &Thickness\u2026" "Makes the chosen lines, or the lines around what is chosen, as thick as you say." "Line Thickness" 'stroke-width 22)
  (add-size! 'drawing-text-size "Te&xt Size\u2026" "Makes the letters of the chosen words as large as you say." "Text Size" 'font-size 32)
  (define (words-here ctx) (let ([places (places-here ctx)]) (and (= (length places) 1) (let ([v (things-here ctx)]) (and v (or (thing-words v (car places)) (and (thing-holds-words? v (car places)) "")))))))
  (add! 'drawing-words "C&hange Words\u2026" "Puts words in the chosen shape, or other words in the place of those there." (changes "Change Words" (lambda (v places words) (values (things-with-words v (car places) words) places)))
        (lambda (ctx) (and (words-here ctx) #t)) (list chosen (make-argument 'words string-type #:prompt "Words" #:default words-here)) 'picture 50 30 #:context '(6 30))
  (add! 'drawing-delete "&Delete from Drawing" "Takes what is chosen out of the drawing." (changes "Delete" (lambda (v places) (values (things-without-all v places) '()))) (at-least 1) (list chosen) 'picture 50 40 #:context '(6 40))
  (add! 'drawing-duplicate "D&uplicate" "Puts what is chosen in the drawing once more." (changes "Duplicate" (lambda (v places) (things-with-pasted v v places))) (at-least 1) (list chosen) 'picture 50 50 #:key "Mod+D" #:context '(6 50))
  (add! 'fit-page "Fit &Page to Drawing" "Makes the drawing as large as what is in it." (lambda (ctx) (commit! ctx "Fit Page" things-with-page-fitted)) drawing? '() 'picture 60 10)

  (register! 'menu 'drawing-arrange (menu-title "&Arrange" 26) #:scope here)
  (define (arrange! name title help label change applies group order #:key [key #f] #:context [in-context #f])
    (add! name title help (changes label change) applies (list chosen) 'drawing-arrange group order #:key key #:context in-context))
  (define ((connected form) v places) (things-connected v places form))
  (arrange! 'drawing-connect "Connect with &Arrow" "Draws an arrow from the first chosen shape to the next, which goes along when they are moved." "Connect" (connected 'arrow) (at-least 2) 10 10 #:context '(7 10))
  (arrange! 'drawing-connect-corners "Connect with &Corners" "Draws an arrow with corners from the first chosen shape to the next, which goes along when they are moved." "Connect" (connected 'elbow) (at-least 2) 10 20 #:context '(7 20))
  (arrange! 'drawing-connect-line "Connect with L&ine" "Draws a line from the first chosen shape to the next, which goes along when they are moved." "Connect" (connected 'line) (at-least 2) 10 30)
  (arrange! 'drawing-group "&Group" "Makes one thing of all that is chosen." "Group" things-grouped (at-least 2) 20 10 #:key "Mod+Alt+G" #:context '(8 10))
  (arrange! 'drawing-ungroup "&Ungroup" "Makes the things in the chosen group separate again." "Ungroup" (lambda (v places) (things-ungrouped v (car places)))
            (lambda (ctx) (let ([places (places-here ctx)]) (and (= (length places) 1) (let ([v (things-here ctx)]) (and v (thing-group? v (car places))))))) 20 20 #:key "Mod+Alt+Shift+G" #:context '(8 20))
  (define ((ordered how) v places) (things-with-order v places how))
  (arrange! 'drawing-to-front "Bring to &Front" "Puts what is chosen on top of everything else in the drawing." "Bring to Front" (ordered 'front) (at-least 1) 30 10 #:key "Mod+Shift+]" #:context '(8 30))
  (arrange! 'drawing-to-back "Send to &Back" "Puts what is chosen behind everything else in the drawing." "Send to Back" (ordered 'back) (at-least 1) 30 20 #:key "Mod+Shift+[" #:context '(8 40))
  (arrange! 'drawing-forward "Bring Fo&rward" "Puts what is chosen one step further to the front." "Bring Forward" (ordered 'forward) (at-least 1) 30 30 #:key "Mod+Alt+Shift+]")
  (arrange! 'drawing-backward "Send Bac&kward" "Puts what is chosen one step further to the back." "Send Backward" (ordered 'backward) (at-least 1) 30 40 #:key "Mod+Alt+Shift+[")
  (define ((lined-up how) v places) (things-with-alignment v places how))
  (arrange! 'drawing-align-left "Align &Left" "Lines the chosen things up at their left sides, or one alone at the left of the drawing." "Align" (lined-up 'left) (at-least 1) 40 10)
  (arrange! 'drawing-align-center "Align C&enter" "Puts the middles of the chosen things under one another, or one alone at the center of the drawing." "Align" (lined-up 'center) (at-least 1) 40 20)
  (arrange! 'drawing-align-right "Align Rig&ht" "Lines the chosen things up at their right sides, or one alone at the right of the drawing." "Align" (lined-up 'right) (at-least 1) 40 30)
  (arrange! 'drawing-align-top "Align &Top" "Lines the chosen things up at their upper sides, or one alone at the top of the drawing." "Align" (lined-up 'top) (at-least 1) 40 40)
  (arrange! 'drawing-align-middle "Align &Middle" "Puts the middles of the chosen things beside one another, or one alone at the middle of the drawing." "Align" (lined-up 'middle) (at-least 1) 40 50)
  (arrange! 'drawing-align-bottom "Align B&ottom" "Lines the chosen things up at their lower sides, or one alone at the bottom of the drawing." "Align" (lined-up 'bottom) (at-least 1) 40 60)
  (arrange! 'drawing-space-across "&Space Across" "Makes the room between the chosen things the same from left to right." "Space Evenly" (lined-up 'across) (at-least 3) 50 10)
  (arrange! 'drawing-space-down "Space &Down" "Makes the room between the chosen things the same from top to bottom." "Space Evenly" (lined-up 'down) (at-least 3) 50 20)

  ;; What the pane does as a person drags or pastes.
  (define (from-pane! name title help arguments run) (register! 'command name (make-command name run #:title title #:help help #:applies drawing? #:arguments arguments) #:scope here))
  (from-pane! 'drawing-put "Move in a Drawing" "Moves something in a drawing, or makes it another size." (list (make-argument 'chosen value-type #:prompt "What to move") (make-argument 'put value-type #:prompt "Where to"))
              (changes "Move" (lambda (v places put) (things-with-put v places (first put) (second put)))))
  (from-pane! 'drawing-paste "Paste in a Drawing" "Puts what was copied in the drawing." (list (make-argument 'pasted value-type #:prompt "What to paste"))
              (lambda (ctx pasted)
                (commit! ctx "Paste"
                         (lambda (v)
                           (cond [(string? pasted) (let-values ([(new place) (things-with-added v (cons 'words pasted))]) (values new (list place)))]
                                 [else (define its (clip->things (first pasted)))      ; in a list, since bytes alone are no value to show
                                       (if its (things-with-pasted v (car its) (cdr its)) "What was copied cannot be put in a drawing.")]))))))

;; ---- in the pane ------------------------------------------------------------------------------------

(define own-form "org.rackmac.drawing-things")
(define most-letters 1000)      ; of a text that is pasted as words

;; What a picture-view of these things tells: on-choose, on-put, on-words and on-delete. said: what is chosen, in words, a signal. commands: as the pane does them, by name.
;; read-again!: takes the things of before, and the drawing and its things as they are read again.
(struct hearers (on-choose on-put on-words on-delete said commands read-again!))
;; view: gives the element. now: the things in it.
(define (drawing-hearers p view now)
  (define said (signal ""))
  (define (chosen) (things-chosen (view)))
  (define (tell!)
    (signal-set! said (if (pair? (chosen)) (places-title (now) (chosen)) ""))
    ((document-pane-chosen! p) (drawing-selection (now) (chosen))))
  (define (choose! places) (things-choose! (view) places) (tell!))
  (define (run! name . arguments) (apply (document-pane-run! p) name arguments))
  (define (put! places froms tos)
    (unless (memq (run! 'drawing-put (drawing-selection (now) places) (list froms tos)) '(done running)) (things-choose! (view) places)))
  (define ((does name))
    (things-told! (view))
    (tell!)
    (define outcome (run! name))
    ;; what stands there next is not to go with a second press
    (when (and (eq? name 'drawing-delete) (memq outcome '(done running))) (choose! '())))
  (define (copy!)
    (define places (chosen))
    (cond
      [(null? places) #f]
      [else
       (things-told! (view))
       (define own (as-own own-form (things->clip (now) places)))
       (define picture (drawing-picture (now) places))      ; for other programs, and for a slide or a letter
       (set-clipboard! (if picture (clip own (as-picture picture)) (clip own)))
       #t]))
  (define (cut!) (when (copy!) ((does 'drawing-delete))))
  (define (paste! form value)
    (things-told! (view))
    (cond [(equal? form own-form) (void (run! 'drawing-paste (list value)))]
          [(and (string? value) (regexp-match? #px"^\\s*(<[?]xml[^>]*>\\s*)?<svg\\s" value)) (void (run! 'drawing-paste (list (string->bytes/utf-8 value))))]
          [(and (string? value) (<= (string-length value) most-letters) (regexp-match? #px"\\S" value)) (void (run! 'drawing-paste value))]))
  (define (read-again! old shown things)      ; when the things now are these
    (picture-view-show! (view) shown things)
    (cond [(and to-choose (equal? (car to-choose) (things-bytes things))) (things-choose! (view) (cdr to-choose))]
          ;; when one has come or gone, another may stand at the place of the chosen one
          [(not (same-things? old things)) (things-choose! (view) '())])
    (tell!))
  (hearers (lambda (_places) (tell!)) put! (does 'drawing-words) (does 'drawing-delete) said
           (for/fold ([its (hasheq 'copy copy! 'cut cut! 'paste paste! 'paste-forms (lambda () (list own-form 'text)))]) ([name (in-list names)]) (hash-set its name (does name)))
           read-again!))
