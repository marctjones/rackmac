#lang racket/base
;; Regenerates tests/corpus/*.docx, the public corpus the round-trip and compare tests read
;; (docs/RICH-DOCUMENTS-DESIGN.md §7.2). The files are committed, so the tests never need these
;; tools; run this only to add or refresh a document:
;;     racket rackmac-docx/tests/make-corpus.rkt
;; Producers: pandoc (styles, numbering, footnotes, tracked changes and comments it writes from
;; Markdown spans) and macOS textutil (Cocoa's own .docx writer: no styles part, direct
;; formatting on every run, justify and spacing from CSS). Word-made files are the gap; the
;; owner's own documents are read in place through RACKMAC_DOCX_CORPUS and never committed.
(require racket/file racket/port racket/runtime-path racket/system)

(define-runtime-path corpus-dir "corpus")

(define contract-md #<<MD
---
title: Master Services Agreement
---

# Article I Definitions

1. **"Affiliate"** means any entity that directly or indirectly *controls*, is controlled by, or is
   under common control with a Party.
2. **"Confidential Information"** means all non-public information disclosed by a Party, including:
    a. business plans and [financial]{.underline} information;
    b. ~~trade secrets~~ technical data, ^1^ and
    c. information marked [Confidential]{.smallcaps}.
3. **"Effective Date"** has the meaning given in Section 2.01.[^1]

# Article II Term

## Section 2.01 Commencement

This Agreement commences on the Effective Date and continues for an initial term of three (3) years,
unless terminated earlier under Article VIII. H~2~O is not a defined term.

> The Parties acknowledge that this Agreement was negotiated at arm's length.

## Section 2.02 Renewal

| Term | Length | Notice |
|------|--------|--------|
| Initial | 3 years | 90 days |
| Renewal | 1 year | 60 days |

See the [Uniform Commercial Code](https://www.law.cornell.edu/ucc) for defaults.

[^1]: The Effective Date is the later of the two signature dates.
MD
  )

(define redline-md #<<MD
# Settlement Term Sheet

The Defendant shall pay [one hundred thousand dollars ($100,000)]{.insertion author="J. Roe" date="2026-10-01T10:00:00Z"} [fifty thousand dollars ($50,000)]{.deletion author="J. Roe" date="2026-10-01T10:00:00Z"} within thirty (30) days.

[Payment]{.comment-start id="0" author="A. Doe" date="2026-10-02T09:00:00Z"}Is the wire deadline realistic?[]{.comment-end id="0"} shall be made by wire transfer to the account designated by Plaintiff's counsel.

1. Release of all claims [arising before the Effective Date]{.insertion author="A. Doe" date="2026-10-02T09:30:00Z"}.
2. No admission of liability.
3. [Confidentiality of the terms.]{.deletion author="J. Roe" date="2026-10-01T11:00:00Z"}

[Each Party bears its own costs.]{.comment-start id="1" author="J. Roe" date="2026-10-03T08:00:00Z"}Including expert fees?[]{.comment-end id="1"}
MD
  )

(define memo-md #<<MD
# Memorandum

**To:** Litigation Team
**From:** A. Doe
**Re:** Deadline computation

The court's order sets the response deadline at **21 days** after service. Service by mail adds three
days under the local rule.

Trigger date
:   Date of service, 2026-09-28.

Computation
:   21 + 3 = 24 days, rolled forward past weekends.

```
deadline = service_date + 21 + 3
```

- First item
    - Nested item one
    - Nested item two
- Second item
MD
  )

(define letter-html #<<HTML
<html><body>
<p style="text-align:center"><b>PRIVILEGED &amp; CONFIDENTIAL</b></p>
<p style="text-align:justify;line-height:200%">The <b>Company</b> shall <u>indemnify</u>, <s>defend</s> and hold harmless each <i>Affiliate</i> from any claim, see note<sup>2</sup> and H<sub>2</sub>O. Caf&eacute; &mdash; &ldquo;quoted&rdquo; &sect; 1.01.</p>
<p style="margin-left:36pt;text-indent:-18pt">(a) An indented paragraph with a hanging indent.</p>
<ul><li>One</li><li>Two</li></ul>
<ol><li>First</li><li>Second</li></ol>
<table border="1"><tr><td>Plaintiff</td><td>Defendant</td></tr><tr><td>Roe</td><td>Doe Corp.</td></tr></table>
<p style="text-align:right">Signed, <span style="font-variant:small-caps">A. Doe</span></p>
</body></html>
HTML
  )

(define rtf-source #<<RTF
{\rtf1\ansi\deff0{\fonttbl{\f0 Times New Roman;}{\f1 Courier;}}{\colortbl;\red200\green0\blue0;}
\pard\qj\sl480\slmult1 This paragraph is justified and double spaced.\tab A tab follows.\par
\pard\ql\cf1\strike Struck text in red\strike0\cf0 and \ul underlined\ulnone text.\par
\pard\f1 Monospaced line.\f0\par
\pard\page\par
After a page break.\par}
RTF
  )

(define (run! exe . args)
  (define path (find-executable-path exe))
  (unless path (error 'make-corpus "~a is not installed" exe))
  (unless (apply system* path args) (error 'make-corpus "~a failed" exe)))

(define (with-source name ext text proc)
  (define tmp (make-temporary-file (string-append "rackmac-corpus-~a." ext)))
  (call-with-output-file tmp #:exists 'truncate (lambda (o) (write-string text o)))
  (proc tmp)
  (delete-file tmp))

(define (out name) (path->string (build-path corpus-dir name)))

(module+ main
  (make-directory* corpus-dir)
  (for ([doc (list (list "pandoc-contract.docx" contract-md)
                   (list "pandoc-redline.docx" redline-md)
                   (list "pandoc-memo.docx" memo-md))])
    (with-source (car doc) "md" (cadr doc)
      (lambda (src) (run! "pandoc" "-f" "markdown" (path->string src) "-o" (out (car doc))))))
  (with-source "letter" "html" letter-html
    (lambda (src) (run! "textutil" "-convert" "docx" (path->string src) "-output" (out "textutil-letter.docx"))))
  (with-source "rtf" "rtf" rtf-source
    (lambda (src) (run! "textutil" "-convert" "docx" (path->string src) "-output" (out "textutil-rtf.docx"))))
  (for ([f (in-list (directory-list corpus-dir))] #:when (regexp-match? #rx"[.]docx$" (path->string f)))
    (printf "~a ~a bytes\n" f (file-size (build-path corpus-dir f)))))
