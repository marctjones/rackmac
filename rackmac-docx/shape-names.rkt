#lang racket/base
;; The shapes that Office has had since 97, which its older files and VML name by number (MSOSPT, [MS-ODRAW] 2.4.24), by the names that DrawingML gave them.
(require racket/contract/base)
(provide (contract-out [office-shape-name (-> exact-integer? (or/c #f string?))]))

(define names
  (hasheqv 1 "rect" 2 "roundRect" 3 "ellipse" 4 "diamond" 5 "triangle" 6 "rtTriangle" 7 "parallelogram" 8 "flowChartManualOperation" 9 "hexagon" 10 "octagon" 11 "plus" 12 "star5" 13 "rightArrow"
           15 "homePlate" 16 "cube" 19 "arc" 20 "line" 21 "plaque" 22 "can" 23 "donut" 32 "straightConnector1" 33 "bentConnector2" 34 "bentConnector3" 35 "bentConnector4" 36 "bentConnector5"
           37 "curvedConnector2" 38 "curvedConnector3" 39 "curvedConnector4" 40 "curvedConnector5" 55 "chevron" 56 "pentagon" 57 "noSmoking" 58 "star8" 59 "star16" 60 "star32"
           61 "wedgeRectCallout" 62 "wedgeRoundRectCallout" 63 "wedgeEllipseCallout" 65 "foldedCorner" 66 "leftArrow" 67 "downArrow" 68 "upArrow" 69 "leftRightArrow" 70 "upDownArrow" 71 "irregularSeal1"
           72 "irregularSeal2" 74 "heart" 75 "rect" 84 "bevel" 85 "leftBracket" 86 "rightBracket" 87 "leftBrace" 88 "rightBrace" 92 "star24" 93 "stripedRightArrow" 94 "notchedRightArrow" 95 "blockArc" 96 "smileyFace" 106 "cloudCallout" 109 "flowChartProcess"
           110 "flowChartDecision" 111 "flowChartInputOutput" 114 "flowChartDocument" 116 "flowChartTerminator" 117 "flowChartPreparation" 118 "flowChartManualInput" 119 "flowChartManualOperation"
           120 "flowChartConnector" 127 "flowChartExtract" 128 "flowChartMerge" 132 "flowChartMagneticDisk" 135 "flowChartDelay" 176 "flowChartAlternateProcess" 177 "flowChartOffpageConnector"
           183 "sun" 184 "moon" 185 "bracketPair" 186 "bracePair" 187 "star4" 201 "rect" 202 "rect"))
(define (office-shape-name n) (hash-ref names n #f))
