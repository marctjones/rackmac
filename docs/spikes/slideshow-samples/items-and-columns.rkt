#lang slideshow
;; Spike #425 sample 2: slide-level item/subitem, 'next steps, 'alts, and a two-column layout.

(slide
 #:title "Agenda"
 (item "First point")
 (subitem "a detail under it")
 (subitem "another detail")
 (item "Second point")
 (item "Third point, long enough to wrap onto a second line when the column is narrow"))

;; 'next makes one slide per step (three slides here), unless condensed.
(slide
 #:title "Build-up"
 (item "Shown first")
 'next
 (item "Then this")
 'next
 (item "Finally this"))

(define (column . items)
  (apply vl-append 10 items))

(slide
 #:title "Two columns"
 (ht-append 60
            (column (bt "Pros")
                    (item #:width 400 "Native thumbnails")
                    (item #:width 400 "Present mode in the app"))
            (column (bt "Cons")
                    (item #:width 400 "Runs the file's code")
                    (subitem #:width 360 "so it must be sandboxed"))))

;; 'alts: one slide per alternative (two slides).
(slide
 #:title "Alternatives"
 'alts
 (list (list (t "Version A"))
       (list (t "Version B"))))

;; The file's own hooks must keep working under capture: a custom slide assembler (title in red),
;; and the viewer requests start-at-recent-slide and set-page-numbers-visible!, which the capture
;; viewer accepts and ignores.
(parameterize ([current-slide-assembler
                (lambda (title sep content)
                  (vc-append sep (colorize (text (or title "") (current-main-font) 40) "red") content))])
  (slide #:title "Custom assembler" (t "Title drawn in red by the file's own assembler")))
(set-page-numbers-visible! #f)
(start-at-recent-slide)

;; slide/name-style naming: #:name gives the slide a name different from its title.
(slide
 #:name "Closing (named)"
 #:title "Thank you"
 (t "Questions?"))
