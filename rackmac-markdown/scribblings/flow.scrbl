#lang scribble/manual
@(require scribble/example
          (for-label racket/base racket/contract/base rackmac-flow rackmac-markdown/flow
                     (only-in rackmac-markdown parse-document all-extensions)))

@(define ev (make-base-eval))
@(ev '(require rackmac-flow rackmac-markdown/flow))

@title{rackmac-markdown/flow: Markdown as flowing text}
@author["marctjones"]

@defmodule[rackmac-markdown/flow]

A Markdown note read into the @racketmodname[rackmac-flow] model, for import, export, conversion and
the slide reader. Markdown is source-first: the note's text is what is saved, so this is a get with
no put. What the model cannot show (raw HTML, an HTML block) is named in the losses.

Headings become heading paragraphs, lists become list items with their level, code stays code,
GFM tables become tables, a paragraph holding one image becomes an image block, a thematic break
is kept as an island, and front matter becomes the document's metadata. Inline emphasis, strong,
strikethrough, code, links (wiki links as @tt{wiki:} targets) and tags become marks.

@defproc[(markdown->flow-view [text string?] [#:extensions exts extension-set? all-extensions])
         flow-view?]{The whole note as a flow document, and what it lost.
@examples[#:eval ev
(define v (markdown->flow-view "---\ntitle: Minutes\n---\n# Agenda\n\nWe met **early**.\n\n<div>x</div>\n"))
(flow-text (flow-view-doc v))
(flow-doc-meta (flow-view-doc v))
(map flow-loss-what (flow-view-losses v))]}

@defproc[(markdown-blocks->flow [blocks (listof block?)] [text string?] [next-id (-> node-id?)])
         (values (listof block?) (listof flow-loss?))]{Some of a parsed note's blocks (from
@racket[parse-document] on @racket[text]), with node ids from @racket[next-id]: what the slide
reader uses for one slide's blocks. The @racket[blocks] are Markdown blocks; the result's are flow
blocks.}

@defproc[(markdown-inlines->flow [inlines (listof inline?)] [text string?])
         (values (listof inline?) (listof flow-loss?))]{A Markdown block's inlines as flow
inlines with marks.}
