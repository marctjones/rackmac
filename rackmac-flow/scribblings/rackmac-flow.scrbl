#lang scribble/manual
@(require scribble/example
          (for-label racket/base racket/contract/base rackmac-flow))

@(define ev (make-base-eval))
@(ev '(require rackmac-flow))

@title{rackmac-flow: the flowing-text model}
@author["marctjones"]

@defmodule[rackmac-flow]

The document model that every flowing document in Rackmac shares: a .docx file, a Docling
conversion, a Markdown note when it is imported or exported, a Scribble or Pollen preview, and the
text frames and speaker notes of a slide. Formats join it through @tech{lenses} over their own
trees, so a file writes back byte for byte while every editor feature (find, comments, tracked
changes, outline, word count, export) is written once, against this model.

The package needs only @racketmodname[racket/base]: no GUI, no drawing, nothing of Rackmac. Any
Racket program can use it.

A document is immutable. It is a tree of @tech{blocks} with inline content in its text blocks, plus
three layers beside the tree: annotations (comments and suggestions), revisions (tracked changes)
and metadata. Every node has an id, unique within its document, so a whole document can be copied
into another (a text frame into another deck) without renumbering.

@examples[#:eval ev
(define doc
  (make-flow-doc
   (list (para 1 (hasheq) 'heading-1 (list (run "Minutes" no-marks)))
         (para 2 (hasheq) 'body (list (run "We met at " no-marks)
                                      (run "noon" (hasheq 'bold #t))
                                      (run "." no-marks))))))
(flow-text doc)
(flow-outline doc)
]

@section{Documents}

@defstruct*[flow-doc ([blocks (listof block?)]
                      [notes (listof note?)]
                      [annotations (hash/c node-id? flow-annotation? #:immutable #t)]
                      [revisions (hash/c node-id? flow-revision? #:immutable #t)]
                      [meta (hash/c symbol? any/c #:immutable #t)])
            #:transparent]{
The body, the footnote and endnote bodies, and the three layers. Build one with
@racket[make-flow-doc], which checks it; operations keep a good document good.}

@defproc[(make-flow-doc [blocks (listof block?)]
                        [#:notes notes (listof note?) '()]
                        [#:annotations annotations (hash/c node-id? flow-annotation? #:immutable #t) (hash)]
                        [#:revisions revisions (hash/c node-id? flow-revision? #:immutable #t) (hash)]
                        [#:meta meta (hash/c symbol? any/c #:immutable #t) (hasheq)])
         flow-doc?]{
Makes a document, raising an error that names the first of @racket[flow-doc-problems] when there is one.
@examples[#:eval ev #:label #f
(eval:error (make-flow-doc (list (para 1 (hasheq) 'body '()) (para 1 (hasheq) 'body '()))))]}

@defthing[empty-flow-doc flow-doc?]{A document with nothing in it.}

@defproc[(flow-doc-problems [d flow-doc?]) (listof string?)]{
What is wrong with @racket[d], as sentences: an id used twice, content that is not normal, marks
that are not marks, a role outside @racket[flow-roles], a table holding something other than rows.
The empty list for a good document.}

@section{Blocks}

@deftech{Blocks} are text blocks (@racket[para], @racket[item], @racket[code]), containers
(@racket[blockquote], @racket[note], @racket[table] with its @racket[row]s and @racket[cell]s) and
leaves (@racket[image], @racket[page-break], @racket[island]). Every node carries an id and
@racket[attrs]: an immutable @racket[hasheq] of a format's extras that the model carries but does
not read, such as a Word paragraph's property reference or a block-level revision's id.

@defstruct*[para ([id node-id?] [attrs (hash/c symbol? any/c)] [role symbol?] [content (listof inline?)]) #:transparent]{
A paragraph. @racket[role] is one of @racket[flow-roles]; headings are paragraphs whose role is
@racket['heading-1] to @racket['heading-6].}
@defstruct*[item ([id node-id?] [attrs (hash/c symbol? any/c)] [role symbol?] [kind (or/c 'bullet 'ordered)]
                  [level exact-nonnegative-integer?] [task (or/c #f symbol?)] [content (listof inline?)]) #:transparent]{
A list item: bulleted or numbered, at a level from 0, and a task when @racket[task] is a state
such as @racket['open] or @racket['done].}
@defstruct*[code ([id node-id?] [attrs (hash/c symbol? any/c)] [info string?] [content (listof inline?)]) #:transparent]{
A code block; @racket[info] names its language, or is @racket[""].}
@defstruct*[blockquote ([id node-id?] [attrs (hash/c symbol? any/c)] [children (listof block?)]) #:transparent]{A quotation.}
@defstruct*[note ([id node-id?] [attrs (hash/c symbol? any/c)] [children (listof block?)]) #:transparent]{
A footnote's or endnote's body, kept in @racket[flow-doc-notes] and referred to by an @racket[atom]
of kind @racket['footnote-ref].}
@defstruct*[table ([id node-id?] [attrs (hash/c symbol? any/c)] [rows (listof row?)]) #:transparent]{A table.}
@defstruct*[row ([id node-id?] [attrs (hash/c symbol? any/c)] [cells (listof cell?)]) #:transparent]{A table row.}
@defstruct*[cell ([id node-id?] [attrs (hash/c symbol? any/c)] [colspan exact-positive-integer?]
                  [rowspan exact-positive-integer?] [children (listof block?)]) #:transparent]{A cell; it holds blocks.}
@defstruct*[image ([id node-id?] [attrs (hash/c symbol? any/c)] [ref any/c] [alt string?] [title string?]) #:transparent]{
An image. @racket[ref] is opaque here: the shared image component (rackmac#746) defines it.}
@defstruct*[page-break ([id node-id?] [attrs (hash/c symbol? any/c)] [kind (or/c 'page 'column 'section)]) #:transparent]{A break.}
@defstruct*[island ([id node-id?] [attrs (hash/c symbol? any/c)] [kind symbol?] [summary string?] [payload any/c]) #:transparent]{
A part of the file the model does not understand. The editor shows @racket[summary] in its place,
and the lens's put gets @racket[payload], the format's own node, back untouched.}

@defproc[(block? [v any/c]) boolean?]{A body block: a text block, quote, table, image, break or island.}
@defproc[(text-block? [v any/c]) boolean?]{A @racket[para], @racket[item] or @racket[code].}
@defproc[(container? [v any/c]) boolean?]{A node whose children are blocks: a quote, note or cell.}
@defproc[(flow-node? [v any/c]) boolean?]{A block, note, row or cell.}
@defproc[(node-id? [v any/c]) boolean?]{An id: an exact nonnegative integer.}
@defproc[(node-id [n flow-node?]) node-id?]{The node's id.}
@defproc[(node-attrs [n flow-node?]) (hash/c symbol? any/c #:immutable #t)]{The node's attrs.}
@defproc[(node-children [n flow-node?]) (or/c #f list?)]{The node's child nodes, or @racket[#f] for a text block or a leaf.}
@defproc[(node-with-children [n flow-node?] [children list?]) flow-node?]{@racket[n] with other children.}
@defproc[(text-block-content [b text-block?]) (listof inline?)]{The block's inlines.}
@defproc[(text-block-with-content [b text-block?] [content (listof inline?)]) text-block?]{@racket[b] with other content.}
@defproc[(text-block-shell [b text-block?] [id node-id?]) text-block?]{
@racket[b] with a new id and no content: what Return makes after it.}

@defthing[flow-roles (listof symbol?)]{
The paragraph roles of Rackmac's document style sheet (@tt{rackmac/doc-style.rkt}). A format's own
style name goes in the block's attrs.
@examples[#:eval ev #:label #f flow-roles]}
@defproc[(heading-level [role symbol?]) (or/c #f (integer-in 1 6))]{The heading level a role names, or @racket[#f].}

@section{Inlines and marks}

@defstruct*[run ([text string?] [marks marks?]) #:transparent]{Text with its marks.}
@defstruct*[atom ([kind symbol?] [value any/c] [text string?] [marks marks?]) #:transparent]{
One position of content that is not text: a footnote reference (@racket[value] is the note's id),
a field (@racket[value] is its code, @racket[text] its result), an inline image, a line break.
@racket[text] is what @racket[flow-text] shows for it.}
@defproc[(inline? [v any/c]) boolean?]{A @racket[run] or an @racket[atom].}

@defproc[(marks? [v any/c]) boolean?]{
An immutable @racket[hasheq] from symbols to values other than @racket[#f]. The editor knows
@racket['bold], @racket['italic], @racket['underline], @racket['strike], @racket['code],
@racket['sub], @racket['sup] (each @racket[#t]) and @racket['link] (a URL string). Two more carry
the layers' ranges: @racket['comment], the sorted ids of the annotations over the text, and
@racket['revision], the id of the revision the text belongs to. Because ranges are marks, an edit
carries them with the text and an inverse puts them back exactly.}
@defthing[no-marks marks?]{No marks.}

@defproc[(normalize-inlines [is (listof inline?)]) (listof inline?)]{
Drops empty runs and merges neighbouring runs whose marks are equal. Content in a document is always
normal, so two documents with the same content are @racket[equal?].
@examples[#:eval ev #:label #f
(normalize-inlines (list (run "a" no-marks) (run "" (hasheq 'bold #t)) (run "b" no-marks)))]}
@defproc[(inlines-normal? [is (listof inline?)]) boolean?]{Whether @racket[is] is normal.}
@defproc[(inline-length [i inline?]) exact-nonnegative-integer?]{A run's length, or 1 for an atom.}
@defproc[(inlines-length [is (listof inline?)]) exact-nonnegative-integer?]{The positions the content takes.}
@defproc[(inline-marks [i inline?]) marks?]{The inline's marks.}
@defproc[(inline-with-marks [i inline?] [m marks?]) inline?]{The inline with other marks.}
@defproc[(split-inlines [is (listof inline?)] [n exact-nonnegative-integer?]) (values (listof inline?) (listof inline?))]{
The content before and after position @racket[n].}
@defproc[(slice-inlines [is (listof inline?)] [start exact-nonnegative-integer?] [end exact-nonnegative-integer?]) (listof inline?)]{
The content from @racket[start] to @racket[end].}
@defproc[(marks-at [is (listof inline?)] [n exact-nonnegative-integer?]) marks?]{
The marks text typed at @racket[n] takes: those of the position before it, else after it.}
@defproc[(inlines-plain [is (listof inline?)]) string?]{
The content as a string whose offsets are positions: an atom is @racket["\uFFFC"].}

@section{Layers}

@defstruct*[flow-annotation ([id node-id?] [kind (or/c 'comment 'suggestion)] [author string?]
                             [time (or/c #f real?)] [text string?] [replacement (or/c #f string?)]
                             [state (or/c 'open 'resolved 'outdated)] [replies (listof flow-reply?)]
                             [detail (or/c #f string?)] [outcome (or/c #f 'accepted 'rejected)]) #:transparent]{
A comment or suggestion, with the fields of Rackmac's annotation model (@tt{rackmac/annotations.rkt})
but no anchor: its range is the text whose @racket['comment] mark holds its id
(@racket[flow-annotation-span]).}
@defstruct*[flow-reply ([author string?] [time (or/c #f real?)] [text string?]) #:transparent]{A reply to an annotation.}
@defstruct*[flow-revision ([id node-id?] [kind (or/c 'insert 'delete 'move-from 'move-to 'format)]
                           [author string?] [time (or/c #f real?)] [detail any/c]) #:transparent]{
A tracked change. The text it covers carries a @racket['revision] mark with its id; a block it
covers has its id in its attrs under @racket['revision]. For a format change, @racket[detail] is
what it was before.}

@section{Finding things}

A node's place is its parent and index. The parent is @racket[#f] for the body, @racket['notes] for
the notes, or the id of the node holding it. A @deftech{locator} is @racket[(cons block-id offset)]:
a position in a text block, the @tt{(block-id . offset)} form of Rackmac's document anchors.

@defproc[(locator? [v any/c]) boolean?]{A pair of an id and an offset.}
@defproc[(parent? [v any/c]) boolean?]{@racket[#f], @racket['notes] or an id.}
@defproc[(flow-ref [d flow-doc?] [id node-id?]) (or/c #f flow-node?)]{The node with this id.}
@defproc[(flow-text-block [d flow-doc?] [id node-id?]) text-block?]{The text block with this id, or an error.}
@defproc[(flow-locate [d flow-doc?] [id node-id?]) (values parent? exact-nonnegative-integer?)]{The node's parent and index.}
@defproc[(flow-children [d flow-doc?] [parent parent?]) list?]{The children of a place.}
@defproc[(flow-set-children [d flow-doc?] [parent parent?] [children list?]) flow-doc?]{The document with other children there.}
@defproc[(flow-update [d flow-doc?] [id node-id?] [f (-> flow-node? flow-node?)]) flow-doc?]{The document with the node replaced by @racket[(f node)].}
@defproc[(flow-ids [d flow-doc?]) (listof node-id?)]{Every id, in reading order.}
@defproc[(node-ids [n flow-node?]) (listof node-id?)]{The ids of a node and its descendants.}
@defproc[(flow-fresh-id [d flow-doc?]) node-id?]{An id the document does not use.}
@defproc[(flow-inside? [d flow-doc?] [inner node-id?] [outer parent?]) boolean?]{Whether the node @racket[inner] is @racket[outer] or inside it.}
@defproc[(flow-text-blocks [d flow-doc?]) (listof text-block?)]{The text blocks in reading order: the body, then the notes.}
@defproc[(flow-locator-ok? [d flow-doc?] [loc any/c]) boolean?]{Whether @racket[loc] is a position in a text block of @racket[d].}
@defproc[(locator<? [d flow-doc?] [a locator?] [b locator?]) boolean?]{Reading order.}
@defproc[(flow-block-text [b text-block?]) string?]{A block's text, atoms shown by their text.}
@defproc[(flow-text [d flow-doc?]) string?]{The document's text, one line per text block, for find and word count.}
@defproc[(flow-outline [d flow-doc?]) (listof (list/c node-id? (integer-in 1 6) string?))]{The body's headings.}
@defproc[(flow-annotation-span [d flow-doc?] [id node-id?]) (or/c #f (cons/c locator? locator?))]{
Where annotation @racket[id]'s range is, or @racket[#f] when no text carries it.}

@section{Operations}

Every edit is an operation value built against the document as it is now. Applying it returns the
new document and the operation that undoes it, and that inverse is exact: applying it gives back a
document @racket[equal?] to the old one. An undo stack is a list of inverses, and redo is the
inverse's inverse.

@examples[#:eval ev
(define op (flow-op:insert-text doc '(2 . 10) "exactly "))
(define-values (doc2 undo) (apply-flow-op doc op))
(flow-text doc2)
(define-values (doc3 redo) (apply-flow-op doc2 undo))
(equal? doc3 doc)
]

Builders refuse what cannot be done with a reason fit to show the person, by raising
@racket[exn:fail:flow-refused]; @racket[try-flow-op] turns that into a @racket[flow-refusal].

@defproc[(flow-op? [v any/c]) boolean?]{An operation.}
@defproc[(apply-flow-op [d flow-doc?] [op flow-op?]) (values flow-doc? flow-op?)]{The new document and the inverse.}
@defproc[(apply-flow-ops [d flow-doc?] [ops (listof flow-op?)]) (values flow-doc? (listof flow-op?))]{
Applies @racket[ops] in order; the inverses come in the same order, so undo applies them reversed.}
@defproc[(flow-op-empty? [op flow-op?]) boolean?]{Whether the operation does nothing (an empty sequence).}
@defproc[(flow-map-locator [d flow-doc?] [op flow-op?] [loc locator?]) (or/c #f locator?)]{
Where @racket[loc], a locator in @racket[d], is after @racket[op]; @racket[#f] when its block went
away. A caret where text was inserted ends after it.}
@defstruct*[flow-refusal ([reason string?]) #:transparent]{Why a builder refused.}
@defproc[(exn:fail:flow-refused? [v any/c]) boolean?]{A refusal raised by a builder.}
@defproc[(try-flow-op [thunk (-> flow-op?)]) (or/c flow-op? flow-refusal?)]{
@examples[#:eval ev #:label #f (try-flow-op (lambda () (flow-op:join-blocks doc 2)))]}

@defproc[(flow-op:insert-text [d flow-doc?] [loc locator?] [s string?] [#:marks marks (or/c #f marks?) #f]) flow-op?]{
Types @racket[s] at @racket[loc]. Without @racket[marks] it takes the marks of the character before,
except comment marks: typing after a comment does not widen it.}
@defproc[(flow-op:insert-inlines [d flow-doc?] [loc locator?] [is (listof inline?)]) flow-op?]{Inserts content (a paste).}
@defproc[(flow-op:delete-range [d flow-doc?] [from locator?] [to locator?]) flow-op?]{
Deletes from @racket[from] to @racket[to]. Across blocks, both ends must be in the same container,
and the two ends' blocks join.}
@defproc[(flow-op:update-marks [d flow-doc?] [from locator?] [to locator?] [f (-> marks? marks?)]) flow-op?]{Applies @racket[f] to the marks of a range, across any blocks.}
@defproc[(flow-op:set-marks [d flow-doc?] [from locator?] [to locator?] [key symbol?] [value any/c]) flow-op?]{
Sets one mark over a range; @racket[#f] removes it.
@examples[#:eval ev #:label #f
(let-values ([(d _) (apply-flow-op doc (flow-op:set-marks doc '(2 . 0) '(2 . 6) 'italic #t))])
  (para-content (flow-ref d 2)))]}
@defproc[(flow-op:add-comment-range [d flow-doc?] [from locator?] [to locator?] [id node-id?]) flow-op?]{
Puts annotation @racket[id]'s range over a span of text.}
@defproc[(flow-op:set-block-style [d flow-doc?] [id node-id?] [role symbol?]) flow-op?]{A paragraph's or item's role.}
@defproc[(flow-op:replace-block [d flow-doc?] [n flow-node?]) flow-op?]{Replaces the node with @racket[n]'s id by @racket[n].}
@defproc[(flow-op:split-block [d flow-doc?] [loc locator?]) flow-op?]{
Return: the block's second half becomes a new block of the same kind after it.}
@defproc[(flow-op:join-blocks [d flow-doc?] [id node-id?]) flow-op?]{Joins a text block with the text block after it.}
@defproc[(flow-op:insert-block [d flow-doc?] [parent parent?] [index exact-nonnegative-integer?] [n flow-node?]) flow-op?]{
Inserts a node whose ids are new to the document (take them from @racket[flow-fresh-id]).}
@defproc[(flow-op:remove-block [d flow-doc?] [id node-id?]) flow-op?]{Removes a node.}
@defproc[(flow-op:move-block [d flow-doc?] [id node-id?] [parent parent?] [index exact-nonnegative-integer?]) flow-op?]{
Moves a node; @racket[index] counts the new parent's children without it.}
@defproc[(flow-op:set-annotation [d flow-doc?] [a flow-annotation?]) flow-op?]{Adds or changes an annotation.}
@defproc[(flow-op:remove-annotation [d flow-doc?] [id node-id?]) flow-op?]{Removes an annotation.}
@defproc[(flow-op:set-revision [d flow-doc?] [r flow-revision?]) flow-op?]{Adds or changes a revision.}
@defproc[(flow-op:remove-revision [d flow-doc?] [id node-id?]) flow-op?]{Removes a revision.}
@defproc[(flow-op:set-meta [d flow-doc?] [key symbol?] [v any/c]) flow-op?]{Sets a metadata entry.}
@defproc[(flow-op:remove-meta [d flow-doc?] [key symbol?]) flow-op?]{Removes a metadata entry.}
@defproc[(flow-op:sequence [ops (listof flow-op?)]) flow-op?]{Several operations, each built against the document the ones before it make, as one undo step.}

@section{Lenses}

A format joins the model through a @deftech{lens} over its own tree. @racket[get] gives a
@racket[flow-view]: the document, and what it cannot show. @racket[put] takes the original tree and
an edited document, and changes only what the edit touched. A lens may have no put: Markdown is
saved from its own text, so its lens is for import, export and conversion.

A lens must keep three laws, which @tt{rackmac-lens/state} checks: GetPut (putting back an unedited
document gives the original tree, @racket[equal?]), PutGet (getting after a put gives the edited
document, for edits the lens can show), and, with the format's reader and writer, a byte-for-byte
round trip of an untouched file.

@defstruct*[flow-view ([doc flow-doc?] [losses (listof flow-loss?)]) #:transparent]{What get gives.}
@defstruct*[flow-loss ([node (or/c #f node-id?)] [what symbol?] [detail string?]) #:transparent]{
Something of the file the document does not show, so the editor can say so: the node standing for
it, or @racket[#f] for the whole document; what kind of thing; a sentence for the person.}
@defproc[(flow-lens? [v any/c]) boolean?]{A lens.}
@defproc[(make-flow-lens [#:name name symbol?] [#:get get (-> any/c flow-view?)]
                         [#:put put (or/c #f (-> any/c flow-doc? any/c)) #f]
                         [#:capabilities capabilities (listof symbol?) '()]) flow-lens?]{
Makes a lens. A lens with a put always has the capability @racket['put]; one without may have none.}
@defthing[flow-capabilities (listof symbol?)]{
What a put can write back: @racket['put], @racket['put-marks], @racket['put-styles],
@racket['put-structure], @racket['put-comments], @racket['put-revisions], @racket['put-notes],
@racket['put-meta]. An editor offers a feature the lens cannot put another way (a diff instead of
tracked changes, a session-only comment).}
@defproc[(flow-lens-name [l flow-lens?]) symbol?]{The lens's name.}
@defproc[(flow-lens-capabilities [l flow-lens?]) (listof symbol?)]{Its capabilities.}
@defproc[(flow-lens-can? [l flow-lens?] [cap symbol?]) boolean?]{Whether it has one.}
@defproc[(flow-lens-get [l flow-lens?] [tree any/c]) flow-view?]{Get.}
@defproc[(flow-lens-put [l flow-lens?] [tree any/c] [d flow-doc?]) any/c]{Put; an error for a lens without one.}

@subsection{Plain text}

Plain text is the smallest whole example of a format: a reader, a writer, its own tree, and a lens.
The tree keeps each line's ending, so a file with mixed endings writes back byte for byte; bytes
that are not UTF-8 are kept whole as one island.

@examples[#:eval ev
(define t (read-plain #"one\r\ntwo"))
(define v (flow-lens-get plain-lens t))
(flow-text (flow-view-doc v))
(define-values (edited _)
  (apply-flow-op (flow-view-doc v) (flow-op:insert-text (flow-view-doc v) '(2 . 3) "!")))
(write-plain (flow-lens-put plain-lens t edited))
]

@defstruct*[plain-text ([lines (listof plain-line?)]) #:transparent]{A text file's lines.}
@defstruct*[plain-line ([text string?] [eol (or/c "\n" "\r\n" "\r" "")]) #:transparent]{A line and its ending.}
@defstruct*[plain-bytes ([bytes bytes?]) #:transparent]{A file that is not UTF-8.}
@defproc[(read-plain [bs bytes?]) (or/c plain-text? plain-bytes?)]{Reads a file's bytes.}
@defproc[(write-plain [t (or/c plain-text? plain-bytes?)]) bytes?]{Writes them back.}
@defthing[plain-lens flow-lens?]{One body paragraph per line.}
