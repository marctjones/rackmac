#lang racket/base
;; Signs from the fonts that have no letters: Symbol, Wingdings and Wingdings 2. A document names such a font and a place in it, and the same
;; place is another sign in each of them, so what stands there is only known by both.
;;
;; Symbol is as Adobe's table at unicode.org has it. Of the other two there are the signs that lists, forms and arrows use, by the names that
;; Unicode gave them. A sign that few fonts have is shown as its nearest common one.
(require racket/contract/base racket/list racket/string)
(provide (contract-out
          ;; The sign for a character that this font has at that place, or #f: for a font that is none of these, and for a place that is not in the table.
          [font-sign (-> (or/c #f string?) char? (or/c #f char?))]
          ;; Whether a character is a place in such a font, and no sign of its own.
          [place-in-font? (-> char? boolean?)]))

(define (place-in-font? c) (char<=? #\uF000 c #\uF0FF))

(define (font-sign font c)
  (define table (and font (hash-ref tables (string-foldcase (string-trim font)) #f)))
  (define code (char->integer c))
  (and table (hash-ref table (if (place-in-font? c) (- code #xF000) code) #f)))

;; from: the place of the first of the signs; the others follow it. A dot is a place that is left out.
(define (signs . from+signs)
  (let loop ([l from+signs] [table (hasheqv)])
    (if (null? l)
        table
        (loop (cddr l) (for/fold ([table table]) ([c (in-string (second l))] [i (in-naturals (first l))] #:unless (char=? c #\.)) (hash-set table i c))))))

(define symbol-signs
  (hash-set
   (signs #x20 " !∀#∃%&∋()∗+,−" #x2F "/0123456789:;<=>?"
          #x40 "≅ΑΒΧΔΕΦΓΗΙϑΚΛΜΝΟΠΘΡΣΤΥςΩΞΨΖ[∴]⊥_" #x61 "αβχδεφγηιϕκλμνοπθρστυϖωξψζ{|}∼"
          #xA0 "€ϒ′≤⁄∞ƒ♣♦♥♠↔←↑→↓" #xB0 "°±″≥×∝∂•÷≠≡≈….." #xBF "↵"
          #xC0 "ℵℑℜ℘⊗⊕∅∩∪⊃⊇⊄⊂⊆∈∉" #xD0 "∠∇®©™∏√⋅¬∧∨⇔⇐⇑⇒⇓" #xE0 "◊〈®©™∑" #xF1 "〉∫")
   #x2E #\.))
(define wingdings-signs
  (signs #x20 " ✎✂✁" #x28 "☎" #x2A "✉" #x3F "✍" #x41 "✌" #x45 "☜☞☝☟" #x4A "☺" #x4C "☹" #x52 "☼"
         #x6C "●" #x6E "■□□" #x71 "❑❒◆◆◆❖◆" #x80 "⓪➀➁➂➃➄➅➆➇➈➉⓿➊➋➌➍➎➏➐➑➒➓" #x9E "·•▪○○○◉◎" #xA7 "▪□" #xAB "★" #xB5 "✪✰"
         #xD5 "⌫⌦" #xD8 "➢" #xDF "←→↑↓↖↗↙↘←➔↑↓↖↗↙↘⇦⇨⇧⇩" #xFB "✗✓☒☑"))
(define wingdings-2-signs
  (signs #x20 " " #x4F "✗✓☒☑☒☒" #x69 "⓪①②③④⑤⑥⑦⑧⑨⑩⓿❶❷❸❹❺❻❼❽❾❿" #x95 "·••●○○○○◉◉▪▪■■□□□□" #xA8 "▣▣" #xAD "◆◆◇" #xB8 "◊" #xF8 "※"))
(define tables (hash "symbol" symbol-signs "wingdings" wingdings-signs "wingdings 2" wingdings-2-signs))
