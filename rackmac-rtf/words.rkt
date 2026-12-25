#lang racket/base
;; What the control words of RTF are about, by the specification's own lists (Rich Text Format 1.9.1).
(require racket/contract/base)
(provide
 (contract-out
  ;; 'paragraph: until \pard. 'row: until \trowd. 'section: until \sectd. 'document: of all of the file. 'mark: stands in one place, such as a page's number.
  ;; 'letters: all others, until \plain.
  [scope-of (-> symbol? symbol?)]
  [same-look (-> symbol? symbol?)]             ; one name for words of which only the last counts, such as \ul and \uld
  [border-of (-> symbol? (or/c #f symbol?))]   ; what a word that begins a border is about: 'paragraph, 'row or 'letters
  [border-word? (-> symbol? boolean?)]         ; one that says something of the border begun last
  [special-letters (hash/c symbol? string?)]))

(define-syntax-rule (words name ...) (for/hasheq ([w (in-list '(name ...))]) (values w #t)))
(define paragraph-words
  (words s ql qr qc qj qd qk qt li ri fi lin rin culi curi cufi sb sa sbauto saauto lisb lisa sl slmult keep keepn widctlpar nowidctlpar widowctrlpar pagebb hyphpar noline contextualspace
         intbl itap ls ilvl level outlinelevel cbpat cfpat shading pardeftab partightenfactor pardirnatural adjustright aspalpha aspnum faauto fahang facenter faroman favar fafixed
         ltrpar rtlpar nocwrap nowwrap nooverflow wrapdefault pararsid collapsed box subdocument sbys indmirror txbxtwno txbxtwalways txbxtwfirstlast txbxtwfirst txbxtwlast
         prauth prdate dropcapli dropcapt absw absh absnoovrlp absxalign nosnaplinegrid overlay nowrap wraparound wraptight wrapthrough slleading lndscpparagraph jclisttab))
(define section-words
  (words sect sectd binfsxn binsxn endnhere sbknone sbkcol sbkpage sbkeven sbkodd cols colsx colno colsr colw linebetcol linemod linex linestarts linerestart lineppage linecont
         pgwsxn pghsxn marglsxn margrsxn margtsxn margbsxn guttersxn margmirsxn lndscpsxn titlepg headery footery pgnstarts pgncont pgnrestart pgnx pgny pgndec pgnucrm pgnlcrm pgnucltr pgnlcltr
         pgnhn pgnhnsh pgnhnsp pgnhnsc pgnhnsm pgnhnsn pgnid pgnhindia vertalt vertalb vertalc vertalj vertal ltrsect rtlsect stextflow sectexpand sectlinegrid sectdefaultcl sectspecifycl
         sectspecifyl sectspecifygen sectunlocked sectrsid sftnbj sftntj sftnrestart sftnrstpg sftnrstcont sftnstart sftnnar sftnnalc sftnnauc sftnnrlc sftnnruc sftnnchi saftnrstcont
         saftnrestart saftnstart saftnnar saftnnalc saftnnauc saftnnrlc saftnnruc saftnnchi rtlgutter dntblnsbdb ds pgbrdrhead pgbrdrfoot pgbrdropt pgbrdrsnap))
(define document-words
  (words paperw paperh margl margr margt margb gutter landscape facingp margmirror pgnstart widowctrl deftab deflang deflangfe adeflang revisions revprop revbar hyphhotz hyphauto hyphconsec
         hyphcaps formshade viewkind viewscale viewzk viewh vieww viewbksp linkstyles formprot allprot annotprot readprot enforceprot protlevel revprot nouicompat aenddoc aendnotes ftnbj ftntj enddoc
         endnotes ftnstart aftnstart ftnrestart aftnrestart ftnnar aftnnar aftnnrlc fet jexpand dghspace dgvspace dghorigin dgvorigin dghshow dgvshow dgmargin doctemp trackmoves
         trackformatting validatexml showxmlerrors horzdoc rempersonalinfo notabind splytwnine ftnlytwnine htmautsp useltbaln alntblind lytcalctblwd lyttblrtgr lnbrkrule rsidroot
         cocoatextscaling cocoaplatform cocoartf cocoasubrtf ignoremixedcontent saveinvalidxml showplaceholdtext donotembedsysfont donotembedlingdata noqfpromote ansi mac pc pca ansicpg
         deff adeff stshfdbch stshfloch stshfhich stshfbi fromtext fromhtml
         ;; how old programs broke lines and pages, and what a program is to do with the file
         allowfieldendsel asianbrkrule bookfold bookfoldrev bookfoldsheets brkfrm cachedcolbal cvmme defformat dgsnap expshrtn felnbrelev forceupgrade ftnrstcont ftnrstpg aftnrstcont
         grfdocevents gutterprl hwelev ilfomacatclnup indrlsweleven jcompress jsksu krnprsnet lnongrid ltrdoc lytexcttp lytprtmet makebackup msmcap newtblstyruls noafcnsttbl nobrkwrptbl nocolbal
         nocompatoptions nocxsptable noextrasprl nofeaturethrottle nogrowautofit noindnmbrts nojkernpunct nolead nolnhtadjtbl nospaceforul notbrkcnstfrctbl notcvasp notvatxbx noultrlspc
         noxlattoyen ogutter oldas oldlinewrap otblrul prcolbl printdata private psover psz readonlyrecommended relyonvml rtldoc saveprevpict snaptogridincell spltpgpar sprsbsp sprslnsp sprsspbf
         sprstsm sprstsp stylelock stylelockbackcomp stylelockenforced stylelockqfset stylelocktheme subfontbysize swpbdr themelang themelangcs themelangfe transmf truncatefontheight truncex
         ttlnbrk usenormstyforlist usexform utinl viewnobound windowcaption wpjst wpsp wraptrsp wrppunct))
(define mark-words (words chpgn chdate chtime chdpl chdpa sectnum chftn chatn chftnsep chftnsepc column softpage softcol softline softlheight lbr nestrow nestcell))
;; These have capitals in them too: trwWidth, clftsWidth, clNoWrap.
(define row-names #px"^(tr|cl|ts(r|bg|br|c|n|p|v)|tb[lh]|td|tab(ind|sind)|taflags|tc(el|ft))[a-zA-Z]*$")
(define row-words (words cellx ts lastrow irow irowband gaph rawclbgdkbdiag rtlrow ltrrow tblind tblindtype taflags rowoverlap tphcol tphmrg tphpg tposnegx tposnegy tposx tposy tposxc tposxi
                         tposxl tposxo tposxr tposyb tposyc tposyil tposyin tposyt tpvmrg tpvpara tpvpg tdfrmtxtLeft tdfrmtxtRight tdfrmtxtTop tdfrmtxtBottom tabsnoovrlp))
(define paragraph-names #px"^(pos(neg|x|y)|pv(mrg|pg|para)|ph(mrg|pg|col)|abs|dfrmtxt|dxfrtext|frm|bg(horiz|vert|fdiag|bdiag|cross|dcross|dk)|brdr|t(x|b|qr|qc|qdec|l(dot|mdot|hyph|ul|th|eq))$|pn)")
(define section-names #px"^pgbrdr")
(define scopes (make-weak-hasheq))
(define (scope-of w)
  (define (find)
    (define s (symbol->string w))
    (cond [(hash-ref paragraph-words w #f) 'paragraph]
          [(hash-ref section-words w #f) 'section]
          [(hash-ref document-words w #f) 'document]
          [(hash-ref mark-words w #f) 'mark]
          [(or (hash-ref row-words w #f) (regexp-match? row-names s)) 'row]
          [(regexp-match? section-names s) 'section]
          [(regexp-match? paragraph-names s) 'paragraph]
          [else 'letters]))
  (or (hash-ref scopes w #f) (let ([its (find)]) (hash-set! scopes w its) its)))

(define (same-look w)
  (case w
    [(ql qr qc qj qd qk qt) 'q]
    [(ul uld uldb ulnone ulw ulth uldash uldashd uldashdd ulhwave ulldash ulthd ulthdash ulthdashd ulthdashdd ulthldash ululdbwave ulwave) 'ul]
    [(super sub nosupersub up dn) 'super]
    [(strike striked) 'strike]
    [(caps scaps) 'caps]
    [(ltrch rtlch) 'ltrch]
    [(sbknone sbkcol sbkpage sbkeven sbkodd) 'sbk]
    [(pgnrestart pgncont) 'pgnrestart]
    [(keep) 'keep]
    [(widctlpar nowidctlpar) 'widctlpar]
    [else w]))

(define borders (make-weak-hasheq))    ; word -> what border-of gives, or 'word for one of border-word?
(define (border-kind w) (hash-ref borders w (lambda () (let ([its (or (find-border w) (and (regexp-match? #px"^(brdr|brsp)" (symbol->string w)) 'word))]) (hash-set! borders w its) its))))
(define (border-of w) (let ([k (border-kind w)]) (and (not (eq? k 'word)) k)))
(define (border-word? w) (eq? (border-kind w) 'word))
(define (find-border w)
  (define s (symbol->string w))
  (cond [(memq w '(brdrt brdrb brdrl brdrr brdrbtw brdrbar box)) 'paragraph]
        [(regexp-match? #px"^(tr|cl|ts)brdr" s) 'row]
        [(eq? w 'chbrdr) 'letters]
        [(regexp-match? #px"^pgbrdr[tblr]$" s) 'section]
        [else #f]))

(define special-letters
  (hasheq 'emdash "\u2014" 'endash "\u2013" 'emspace "\u2003" 'enspace "\u2002" 'qmspace "\u2005" 'bullet "\u2022" 'lquote "\u2018" 'rquote "\u2019" 'ldblquote "\u201C" 'rdblquote "\u201D"
          'zwj "\u200D" 'zwnj "\u200C" 'ltrmark "\u200E" 'rtlmark "\u200F" 'zwbo "\u200B" 'zwnbo "\u2060"))
