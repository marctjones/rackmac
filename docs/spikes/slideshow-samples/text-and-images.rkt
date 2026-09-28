#lang slideshow
;; Spike #425 sample 1: text, fonts, paragraphs and a bitmap image (logo.png, beside this file).

(slide
 #:title "Rackmac Slides"
 (t "A plain line of text with t")
 (bt "Bold with bt, italic with it:")
 (it "an italic line")
 (tt "(tt \"monospace code\")"))

(slide
 #:title "A paragraph and an image"
 (para "A paragraph made with para wraps to the slide's paragraph width,"
       "so long sentences of a note flow onto several lines without any manual breaks.")
 (bitmap "logo.png")
 (scale (bitmap "logo.png") 0.5))

(slide
 #:title "Shapes and colour"
 (hc-append 20
            (colorize (filled-rectangle 120 80) "firebrick")
            (colorize (disk 80) "seagreen")
            (colorize (filled-rounded-rectangle 120 80) "royalblue"))
 (frame (inset (t "A framed, inset label") 10)))

;; A slide with no title: its title comes back as #f.
(slide
 (text "Untitled slide, big text" (current-main-font) 60)
 (text "and small text" (current-main-font) 18))
