#lang rackmac/part
;; Characters, names and addresses as LaTeX takes them. It knows nothing of Org or Rackmac.
(require racket/list racket/string)
(provide plain->latex named->latex command->latex address->latex)

;; dots?: whether "..." is a sign of its own and \- a place to part a word.
(define (plain->latex text #:dots? [dots? #f])
  (regexp-replace* (if dots? #px"\\\\-|[.]{3}|[\\\\&%$#_{}~^]" #px"[\\\\&%$#_{}~^]") text
                   (lambda (c) (case c
                                 [("\\-") "\\-"] [("...") "\\ldots{}"] [("\\") "\\textbackslash{}"] [("~") "\\textasciitilde{}"] [("^") "\\textasciicircum{}"]
                                 [else (string-append "\\" c)]))))

;; What Org writes as \name{}, by its name and the character that the name means, if there is one. -> LaTeX, or #f
(define (named->latex name character)
  (define sign (or (hash-ref signs name #f) (and character (hash-ref by-character character #f))))
  (cond [sign sign]
        [(command->latex name) => values]
        [character (plain->latex character)]
        [else #f]))
;; A command of LaTeX that stands in the text but is one for formulas
(define (command->latex name) (and (member name mathematical) (string-append "\\(\\" name "\\)")))
(define mathematical
  (string-split
   (string-append
    "Gamma Delta Theta Lambda Xi Pi Sigma Upsilon Phi Psi Omega alpha beta gamma delta epsilon varepsilon zeta eta theta vartheta iota kappa lambda mu nu xi pi varpi rho varrho sigma varsigma tau upsilon phi varphi chi psi omega "
    "partial aleph Im Re wp hbar ell mho nabla infty propto neg land lor wedge vee cap cup int oint sum prod therefore because sim cong simeq asymp approx ne neq equiv triangleq le leq ge geq ll lll gg ggg lessgtr "
    "prec preceq succ succeq subset supset subseteq supseteq setminus forall exists nexists emptyset in notin ni angle perp parallel cdot cdots times pm mp div star ast odot oplus otimes langle rangle lceil rceil lfloor rfloor "
    "gets to leftarrow rightarrow uparrow downarrow leftrightarrow Leftarrow Rightarrow Uparrow Downarrow Leftrightarrow hookleftarrow hookrightarrow mapsto longrightarrow implies iff "
    "arccos arcsin arctan arg cos cosh cot coth csc deg det dim exp gcd hom inf ker lg lim liminf limsup ln log max min Pr sec sin sinh sup tan tanh smile frown spadesuit clubsuit heartsuit diamondsuit checkmark lozenge prime")))
;; A name for a sign of the text, or one that means something else in a formula or has another name there
(define signs
  (hash "nbsp" "~" "ensp" "\\hspace*{.5em}" "emsp" "\\hspace*{1em}" "thinsp" "\\hspace*{.2em}" "zwnj" "\\/{}" "zwj" "" "lrm" "" "rlm" "" "shy" "\\-"
        "times" "\\texttimes{}" "pm" "\\textpm{}" "div" "\\textdiv{}" "deg" "\\textdegree{}" "sup" "\\(\\supset\\)" "S" "\\S{}" "P" "\\P{}" "copy" "\\textcopyright{}" "dag" "\\dag{}" "ddag" "\\ddag{}"
        "EUR" "\\texteuro{}" "euro" "\\texteuro{}" "dots" "\\dots{}" "hellip" "\\dots{}" "slash" "/" "under" "\\_" "lt" "\\textless{}" "gt" "\\textgreater{}" "vbar" "|" "vert" "\\(\\vert\\)" "circ" "\\^{}"
        "quot" "\\textquotedbl{}" "mdash" "---" "ndash" "--" "smiley" "\\(\\ddot\\smile\\)" "sad" "\\(\\ddot\\frown\\)" "check" "\\(\\checkmark\\)" "to" "\\(\\to\\)"))
;; What pdflatex has no letter for in its usual type
(define by-character
  (for/hash ([p (in-list '(("\u0391" "A") ("\u0392" "B") ("\u0393" "Gamma") ("\u0394" "Delta") ("\u0395" "E") ("\u0396" "Z") ("\u0397" "H") ("\u0398" "Theta") ("\u0399" "I") ("\u039A" "K") ("\u039B" "Lambda") ("\u039C" "M") ("\u039D" "N")
                           ("\u039E" "Xi") ("\u039F" "O") ("\u03A0" "Pi") ("\u03A1" "P") ("\u03A3" "Sigma") ("\u03A4" "T") ("\u03A5" "Upsilon") ("\u03A6" "Phi") ("\u03A7" "X") ("\u03A8" "Psi") ("\u03A9" "Omega") ("\u03BF" "o")
                           ("\u03C2" "varsigma") ("\u03D1" "vartheta") ("\u03D6" "varpi") ("\u2111" "Im") ("\u211C" "Re") ("\u2118" "wp") ("\u2135" "aleph") ("\u2190" "leftarrow") ("\u2191" "uparrow") ("\u2192" "rightarrow")
                           ("\u2193" "downarrow") ("\u2194" "leftrightarrow") ("\u21B5" "hookleftarrow") ("\u21D0" "Leftarrow") ("\u21D1" "Uparrow") ("\u21D2" "Rightarrow") ("\u21D3" "Downarrow") ("\u21D4" "Leftrightarrow")
                           ("\u2200" "forall") ("\u2202" "partial") ("\u2203" "exists") ("\u2205" "emptyset") ("\u2207" "nabla") ("\u2208" "in") ("\u2209" "notin") ("\u220B" "ni") ("\u220F" "prod") ("\u2211" "sum") ("\u2217" "ast")
                           ("\u221D" "propto") ("\u221E" "infty") ("\u2220" "angle") ("\u2227" "wedge") ("\u2228" "vee") ("\u2229" "cap") ("\u222A" "cup") ("\u222B" "int") ("\u2234" "therefore") ("\u223C" "sim") ("\u2245" "cong")
                           ("\u2248" "approx") ("\u2260" "ne") ("\u2261" "equiv") ("\u2264" "le") ("\u2265" "ge") ("\u2282" "subset") ("\u2283" "supset") ("\u2286" "subseteq") ("\u2287" "supseteq") ("\u2295" "oplus") ("\u2297" "otimes")
                           ("\u22A5" "perp") ("\u22C5" "cdot") ("\u2308" "lceil") ("\u2309" "rceil") ("\u230A" "lfloor") ("\u230B" "rfloor") ("\u27E8" "langle") ("\u27E9" "rangle") ("\u25CA" "lozenge") ("\u2032" "prime")
                           ("\u2660" "spadesuit") ("\u2663" "clubsuit") ("\u2665" "heartsuit") ("\u2666" "diamondsuit") ("\u2033" "prime\\prime") ("\u203E" "overline{\\ }")
                           ("\u2204" "nexists") ("\u2212" "mathord{-}") ("\u221A" "surd") ("\u2284" "not\\subset") ("\u2285" "not\\supset") ("\u22D8" "lll") ("\u22D9" "ggg")))])
    (values (first p) (if (= 1 (string-length (second p))) (second p) (string-append "\\(\\" (second p) "\\)")))))

;; The words of an address or the name of a file inside \href{} or \url{}: what would end the braces or begin a command is written as an address has it.
(define (address->latex a)
  (regexp-replace* #px"[%#&_{}\\\\\\s^~]" a
                   (lambda (c) (case c [("%" "#" "&" "_") (string-append "\\" c)] [("{") "\\%7B"] [("}") "\\%7D"] [("\\") "\\%5C"] [("^") "\\%5E"] [("~") "\\string~"] [else "\\%20"]))))
