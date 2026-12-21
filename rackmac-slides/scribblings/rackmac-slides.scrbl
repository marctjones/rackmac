#lang scribble/manual
@(require scribble/example
          (for-label racket/base racket/contract/base rackmac-flow rackmac-slides))

@(define ev (make-base-eval))
@(ev '(require rackmac-flow rackmac-slides))

@title{rackmac-slides: the slide model}
@author["marctjones"]

@defmodule[rackmac-slides]

The model every slide deck in Rackmac shares: a Markdown deck in pandoc's or Marp's conventions
today, other slide formats later. A deck is an immutable list of slides; a slide is a layout, the
frames on it and its speaker notes. The text in a frame and the notes are @racketmodname[rackmac-flow]
documents, so find, word count and export read a deck the way they read any flowing document.

Formats join the model through a @tech{slides lens}: get reads the format's own tree as a deck, and
put, when the format has one, writes an edited deck back into the tree. The viewer, the sorter's
thumbnails, present mode and PDF export all draw the same deck through @racket[place-frames].

The package needs only @racketmodname[racket/base] and @racketmodname[rackmac-flow]: no GUI, no
drawing.

@examples[#:eval ev
(define (text-doc s) (make-flow-doc (list (para 1 (hasheq) 'body (list (run s no-marks))))))
(define agenda
  (slide 1 'title-content
         (list (frame 1 'title #f (text-doc "Agenda") (hasheq))
               (frame 2 'body #f (text-doc "Budget") (hasheq)))
         (text-doc "Start on time.") (hasheq)))
(define d (make-deck (list agenda)))
(slide-title agenda)
(deck-text d)
]

@section{Decks, slides and frames}

@defstruct*[deck ([width (>/c 0)] [height (>/c 0)] [theme symbol?] [slides (listof slide?)]
                  [meta (hash/c symbol? any/c #:immutable #t)])]{
A deck. @racket[width] and @racket[height] are the page in points; @racket[theme] names a theme;
@racket[slides] are in order; @racket[meta] is what the source format said about the whole deck
(@racket['title], @racket['paginate], @racket['header], @racket['footer], @racket['class] and so
on). Make one with @racket[make-deck], which checks it.}

@defstruct*[slide ([id exact-nonnegative-integer?] [layout symbol?] [frames (listof frame?)]
                   [notes flow-doc?] [attrs (hash/c symbol? any/c #:immutable #t)])]{
A slide. @racket[id] is unique within the deck. @racket[layout] is one of @racket[slide-layouts].
@racket[frames] are in drawing order. @racket[notes] are the speaker notes. @racket[attrs] holds
what the source said about this slide: @racket['class], @racket['background],
@racket['background-image], @racket['color], @racket['paginate] and so on.}

@defstruct*[frame ([id exact-nonnegative-integer?] [kind symbol?] [box (or/c #f rect?)]
                   [content any/c] [attrs (hash/c symbol? any/c #:immutable #t)])]{
A frame on a slide. @racket[id] is unique within its slide; @racket[kind] is one of
@racket[frame-kinds]. @racket[box] is the frame's place in points, or @racket[#f] to let the
layout place it. A text frame's @racket[content] is a @racket[flow-doc?]; an image frame's is an
image reference, opaque to this package.}

@defstruct*[rect ([x real?] [y real?] [w real?] [h real?])]{A rectangle in points, from the page's
top left corner.}

@defthing[slide-layouts (listof symbol?)]{
The layouts: @racket['title] (a title, centred, with a subtitle under it), @racket['section] (a
section heading alone), @racket['title-content] (a title band and one body), @racket['two-content]
(a title band and bodies side by side), @racket['content] (bodies with no title band) and
@racket['blank] (nothing placed by the layout).
@examples[#:eval ev slide-layouts]}

@defthing[frame-kinds (listof symbol?)]{@racket['title], @racket['subtitle], @racket['body] and
@racket['image].}

@defproc[(text-frame? [f frame?]) boolean?]{Whether @racket[f] holds text (a title, subtitle or
body), and so a @racket[flow-doc?].}

@defthing[deck-sizes (listof (cons/c string? (cons/c (>/c 0) (>/c 0))))]{The named page sizes, in
points. @examples[#:eval ev deck-sizes]}

@defproc[(deck-size [name string?]) (or/c #f (cons/c (>/c 0) (>/c 0)))]{The size named
@racket[name] in @racket[deck-sizes], or @racket[#f].
@examples[#:eval ev (deck-size "4:3") (deck-size "A4")]}

@defproc[(make-deck [slides (listof slide?)]
                    [#:size size (cons/c (>/c 0) (>/c 0)) (deck-size "16:9")]
                    [#:theme theme symbol? 'default]
                    [#:meta meta (hash/c symbol? any/c #:immutable #t) (hasheq)])
         deck?]{
A deck of @racket[slides], checked with @racket[deck-problems]: raises
@racket[exn:fail:contract?] when there is a problem.
@examples[#:eval ev
(eval:error (make-deck (list agenda agenda)))]}

@defproc[(deck-problems [d deck?]) (listof string?)]{What is wrong with @racket[d]: slide ids used
twice, an unknown layout, frame ids used twice in a slide, a text frame that holds no flow document,
and the problems of each flow document (@racket[flow-doc-problems]). Empty for a good deck.}

@defproc[(deck-slide [d deck?] [id exact-nonnegative-integer?]) (or/c #f slide?)]{The slide with
this id, or @racket[#f].}

@defproc[(deck-slide-index [d deck?] [id exact-nonnegative-integer?])
         (or/c #f exact-nonnegative-integer?)]{Where the slide with this id is in the deck, or
@racket[#f].}

@defproc[(deck-fresh-id [d deck?]) exact-nonnegative-integer?]{An id no slide of @racket[d] has.
@examples[#:eval ev (deck-fresh-id d)]}

@defproc[(slide-title [s slide?]) string?]{The text of the slide's title frame, or @racket[""].}

@defproc[(slide-text [s slide?]) string?]{The slide's text: its text frames in order, then its
notes, one per line.}

@defproc[(deck-text [d deck?]) string?]{Every slide's text, a blank line between slides: what find
and word count read.}

@section{Builds}

A block of a text frame can carry a @racket['step] attribute: the build step at which it appears.
Blocks without one show from the start (step 0).

@defproc[(block-step [b block?]) exact-nonnegative-integer?]{The step at which @racket[b] appears.}

@defproc[(slide-steps [s slide?]) exact-nonnegative-integer?]{The slide's last build step: 0 for a
slide that shows all at once.}

@defproc[(doc-at-step [doc flow-doc?] [k exact-nonnegative-integer?]) flow-doc?]{The document as it
shows at step @racket[k]: the blocks whose step is at most @racket[k].
@examples[#:eval ev
(define builds
  (make-flow-doc (list (para 1 (hasheq) 'body (list (run "one" no-marks)))
                       (para 2 (hasheq 'step 1) 'body (list (run "two" no-marks))))))
(flow-text (doc-at-step builds 0))
(flow-text (doc-at-step builds 1))]}

@section{Layout}

@defproc[(slide-margin [d deck?]) real?]{The margin around a slide's content, in points: 6% of the
page's width.}

@defproc[(place-frames [d deck?] [s slide?]) (listof (cons/c frame? rect?))]{Where each frame of
@racket[s] goes, in drawing order. A frame with a box keeps it; the layout places the others: title
frames in a band across the top (or centred, in the title and section layouts), bodies under it,
side by side in @racket['two-content]. Every rectangle is on the page.
@examples[#:eval ev (map cdr (place-frames d agenda))]}

@section{Editing}

Edits are values. Applying one returns the new deck and the operation that undoes it exactly. Text
inside a frame or the notes is edited with a @racketmodname[rackmac-flow] operation, wrapped.

@defproc[(slide-op? [v any/c]) boolean?]{Whether @racket[v] is a slide operation.}

@defproc[(apply-slide-op [d deck?] [op slide-op?]) (values deck? slide-op?)]{Applies @racket[op]
and returns the new deck and the inverse operation.
@examples[#:eval ev
(define-values (d2 undo) (apply-slide-op d (slide-op:set-layout d 1 'section)))
(slide-layout (deck-slide d2 1))
(define-values (d3 redo) (apply-slide-op d2 undo))
(equal? d3 d)]}

@defproc[(slide-op:insert [d deck?] [index exact-nonnegative-integer?] [s slide?]) slide-op?]{
Inserts @racket[s] at @racket[index]. Its id must be new: take one from @racket[deck-fresh-id].}

@defproc[(slide-op:delete [d deck?] [id exact-nonnegative-integer?]) slide-op?]{Deletes the slide.}

@defproc[(slide-op:move [d deck?] [id exact-nonnegative-integer?] [index exact-nonnegative-integer?])
         slide-op?]{Moves the slide to @racket[index], counted among the other slides.}

@defproc[(slide-op:set-layout [d deck?] [id exact-nonnegative-integer?] [layout symbol?])
         slide-op?]{Changes the slide's layout to one of @racket[slide-layouts].}

@defproc[(slide-op:frame-edit [d deck?] [id exact-nonnegative-integer?]
                              [frame-id exact-nonnegative-integer?] [op flow-op?])
         slide-op?]{Applies the flow operation @racket[op] to the text in a frame.}

@defproc[(slide-op:notes-edit [d deck?] [id exact-nonnegative-integer?] [op flow-op?])
         slide-op?]{Applies the flow operation @racket[op] to the slide's notes.}

@defproc[(slide-op:sequence [ops (listof slide-op?)]) slide-op?]{The operations in order, as one.}

@section{Slides lenses}

@deftech{slides lens}es join a slide format to the model, as @racketmodname[rackmac-flow]'s
lenses do for flowing text. Capabilities say what put can write back: @racket['put],
@racket['put-order] (reorder and delete slides), @racket['put-layout], @racket['put-text] and
@racket['put-insert]. A lens without put is read-only.

@defstruct*[slides-view ([deck deck?] [losses (listof flow-loss?)])]{What get returns: the deck,
and what the deck cannot show of the source (each loss's node is a slide id, or @racket[#f]).}

@defthing[slides-capabilities (listof symbol?)]{The capabilities a lens can have.}

@defproc[(slides-lens? [v any/c]) boolean?]{Whether @racket[v] is a slides lens.}

@defproc[(make-slides-lens [#:name name symbol?]
                           [#:get get (-> any/c slides-view?)]
                           [#:put put (or/c #f (-> any/c deck? any/c)) #f]
                           [#:capabilities caps (listof symbol?) '()])
         slides-lens?]{A lens. A lens with put always has the @racket['put] capability; one
without put can have none.
@examples[#:eval ev
(define one-deck (make-slides-lens #:name 'fixed #:get (lambda (tree) (slides-view d '()))))
(slides-lens-capabilities one-deck)
(deck-text (slides-view-deck (slides-lens-get one-deck 'any-tree)))]}

@defproc[(slides-lens-name [l slides-lens?]) symbol?]{The lens's name.}
@defproc[(slides-lens-capabilities [l slides-lens?]) (listof symbol?)]{Its capabilities.}
@defproc[(slides-lens-can? [l slides-lens?] [cap symbol?]) boolean?]{Whether it has @racket[cap].}
@defproc[(slides-lens-get [l slides-lens?] [tree any/c]) slides-view?]{Reads @racket[tree].}
@defproc[(slides-lens-put [l slides-lens?] [tree any/c] [d deck?]) any/c]{Writes @racket[d] back
into @racket[tree]. Raises @racket[exn:fail:contract?] for a lens without put; a lens may refuse
an edit it cannot write, with @racket[exn:fail:flow-refused?].}
