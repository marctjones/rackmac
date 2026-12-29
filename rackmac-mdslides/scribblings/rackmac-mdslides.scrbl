#lang scribble/manual
@(require scribble/example
          (for-label racket/base racket/contract/base rackmac-flow rackmac-slides rackmac-mdslides rackmac-mdslides/pptx))

@(define ev (make-base-eval))
@(ev '(require racket/list rackmac-flow rackmac-slides rackmac-mdslides rackmac-mdslides/pptx))

@title{rackmac-mdslides: Markdown slide decks}
@author["marctjones"]

@defmodule[rackmac-mdslides]

A Markdown note read as a slide deck, in pandoc's and Marp's conventions, so the same file presents
in Rackmac, in Marp and in pandoc's reveal.js output. The note stays an ordinary note: a change
of a slide is a change of its text. A note becomes a deck only when its front matter says so, with @tt{marp: true},
@tt{slides: true} or a pandoc @tt{slide-level}; a @tt{---} alone never makes a deck.

Both conventions cut slides at horizontal rules, and a slide's first heading is its title.
@itemlist[
 @item{pandoc: a heading at the slide level or above starts a slide; a heading above it makes a
       section slide; @tt{title}, @tt{subtitle}, @tt{author} and @tt{date} make a title slide;
       @tt{::: notes} holds speaker notes; @tt{::: incremental} and @tt{incremental: true} build
       lists item by item; @tt{. . .} pauses; @tt{:::: columns} sets columns.}
 @item{Marp: HTML comments are speaker notes, except directives (@tt{<!-- _class: lead -->}; an
       underscore applies to one slide, no underscore to it and the ones after it); @tt{theme},
       @tt{paginate}, @tt{size}, @tt{class}, @tt{header}, @tt{footer}, @tt{backgroundColor} and
       @tt{color} in the front matter; @tt{headingDivider}, which starts a slide at each heading of
       its level or above; @tt{![bg](x.png)} is the slide's background.}]
What the deck cannot show (an unsupported directive, raw HTML) stays in the text and is named in
the view's losses.

@examples[#:eval ev
(define text "---\nmarp: true\n---\n\n# Hello\n\n<!-- Smile. -->\n\n---\n\n# Plan\n\n- one\n- two\n")
(define t (read-md-deck text))
(define view (slides-lens-get md-slides-lens t))
(map slide-title (deck-slides (slides-view-deck view)))
(flow-text (slide-notes (first (deck-slides (slides-view-deck view)))))
]

@defstruct*[md-deck ([text string?] [mode (or/c 'marp 'pandoc)] [fields list?]
                     [head exact-nonnegative-integer?] [chunks (listof md-chunk?)])]{
The lens's tree: the whole note's @racket[text], its convention, its front matter as an association
list, the length of the text before the first slide, and the note cut at slide boundaries.}

@defstruct*[md-chunk ([start exact-nonnegative-integer?] [end exact-nonnegative-integer?]
                      [sep string?])]{
A piece of the note between slide boundaries: its text runs from @racket[start] to @racket[end],
and @racket[sep] is the separator after it (a rule's line, or @racket[""]).}

@defproc[(markdown-deck-mode [text string?]) (or/c #f 'marp 'pandoc)]{Which convention the note's
front matter asks for, or @racket[#f] for a note that is not a deck.
@examples[#:eval ev (markdown-deck-mode text) (markdown-deck-mode "# Just a note\n\n---\n\nMore.\n")]}

@defproc[(read-md-deck [text string?]) (or/c #f md-deck?)]{The note as a deck's tree, or
@racket[#f] when it is not a deck.}

@defproc[(write-md-deck [t md-deck?]) string?]{The note's text: what is saved.
@examples[#:eval ev (equal? (write-md-deck t) text)]}

@defproc[(md-deck-reorder-refusal [t md-deck?]) (or/c #f string?)]{Why the slides of @racket[t]
cannot be reordered, or @racket[#f]. A Marp directive without an underscore carries to the slides
after it, so moving a slide would change how others look.}

@defthing[md-slides-lens slides-lens?]{The lens. get reads an @racket[md-deck] as a deck; put
writes a new slide order, or deleted slides, back into the text, and refuses any other edit with
@racket[exn:fail:flow-refused?]: text is edited as text. Its capability is @racket['put-order].
@examples[#:eval ev
(define d (slides-view-deck view))
(define swapped (struct-copy deck d [slides (reverse (deck-slides d))]))
(display (write-md-deck (slides-lens-put md-slides-lens t swapped)))]}

@section{As a PowerPoint file}

@defmodule[rackmac-mdslides/pptx]

A deck says what is on a slide, and not where. This module lays it out, as a whole .pptx file with a
master, layouts and a theme. Rackmac shows, presents, prints and exports a deck through it.

@defproc[(deck->pptx [view slides-view?]
                     [#:picture picture (-> string? (or/c #f (list/c bytes? exact-positive-integer? exact-positive-integer?))) (lambda (_) #f)])
         made-pptx?]{
The file of the deck. @racket[picture] gives, for an address in the note, the bytes of a PNG, JPEG,
GIF or BMP file with its width and height in pixels, or @racket[#f].
@examples[#:eval ev (made-pptx-missing (deck->pptx view))]}

@defstruct*[made-pptx ([bytes bytes?] [steps list?] [missing (listof (listof string?))]
                       [sources list?])]{
@racket[bytes] is the file. @racket[steps] says for each slide what comes later in a show, as pairs
of a shape's place on the slide and its step, or the steps of its paragraphs. @racket[missing] has
for each slide sentences about what is not on it. @racket[sources] says for each slide what its shapes
are made of, as pairs of a shape's place and the blocks of the note.}

@defproc[(deck-picture-refs [d deck?]) (listof string?)]{The addresses of the pictures that the deck
asks for.}

@defproc[(css-color [v any/c]) (or/c #f string?)]{A color of CSS as six digits, or @racket[#f].
@examples[#:eval ev (css-color "#fa0") (css-color "steelblue")]}

@section{Changing a slide}
@defmodule[rackmac-mdslides/design]

For an editor in which a person changes the slides where they show. A change is an edit of the note's text,
and it is only taken when the note, read again, has the slide that was wanted and every other slide as it was.
What Markdown cannot say is refused with an @racket[exn:fail:user] in words for the person.
@tt{docs/SLIDES.md}, "Changing a slide", has what a change writes. The parts of it are
@tt{rackmac-mdslides/places} (where the words of a slide are in the note), @tt{rackmac-mdslides/words} (typing on it)
and @tt{rackmac-mdslides/change} (layouts, pictures, colors, order and notes); their contracts say what each gives.
