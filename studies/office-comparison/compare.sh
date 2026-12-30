#!/bin/bash
# compare.sh FILES OUT ROUNDS all|typing: versions of Rackmac, LibreOffice and Emacs, in turn on one machine. One line of JSON for each run goes to OUT/runs.txt.
# typing types many letters into the long text and the long Word file, to see how often one is late; all does the rest.
#   VERSIONS  the names of the Rackmacs, such as "0.8.0 now"     PROGRAMS  a folder with a folder for each, which has bin/cl.skpt.rackmac
#   EMACS     Emacs's program     WARM  a home folder in which Emacs has compiled what it loads
files=$(cd "$1" && pwd); mkdir -p "$2"; out=$(cd "$2" && pwd); rounds=$3; what=$4; here=$(cd "$(dirname "$0")" && pwd); h=$(mktemp -d); export SHOTS=$out/pictures
{ lscpu | grep -E "Model name|^CPU\(s\)|MHz|L3"; free -m | head -2; soffice --version; "$EMACS" --version | head -1
  for v in $VERSIONS; do du -sm --apparent-size "$PROGRAMS/$v"; done
  du -sm --apparent-size "$(dirname "$(dirname "$EMACS")")" "$(dirname "$(dirname "$(readlink -f "$(command -v soffice)")")")"; } > "$out/machine.txt" 2>&1
one() { # LABEL FILE STEPS [SECOND]
  local app=rackmac; case $1 in libreoffice|emacs) app=$1;; emacs-daemon) app=emacs;; esac
  local file=$2; [ "$file" = - ] || file=$files/$file
  HOMES=${homes:-$h/$1} RACKMAC=$PROGRAMS/$1/bin/cl.skpt.rackmac EMACS=${client:-$EMACS} timeout -k 5 240 sh "$here/run.sh" "$app" "$file" --label "$1" --shots "$SHOTS" --steps "$3" ${4:+--second "$files/$4"} > "$h/said"
  if [ -s "$h/said" ]; then cat "$h/said" >> "$out/runs.txt"; else echo "no figures: $*" >> "$out/runs.txt"; fi
}
# 0.3.0 has no Office files
can() { case $1:$2 in emacs:*.docx|emacs:*.xlsx|emacs:*.pptx|emacs:*.pdf|0.3.0:*.docx|0.3.0:*.xlsx|0.3.0:*.pptx|0.3.0:*.pdf|libreoffice:note) return 1;; esac; }
# the first start ever, whose home folder is what the others begin with
programs="$VERSIONS libreoffice emacs"; mkdir -p "$h/empty"/{rackmac,libreoffice,emacs}
for p in $programs; do
  app=$p; case $p in libreoffice|emacs) ;; *) app=rackmac;; esac
  mkdir -p "$h/$p"; homes=$h/empty KEEP=$h/$p/$app one $p - idle; tail -1 "$out/runs.txt" | sed 's/"file": "none"/"file": "first ever"/' > "$h/line"; sed -i '$d' "$out/runs.txt"; cat "$h/line" >> "$out/runs.txt"
  rm -rf "${h:?}/${p:?}"/rackmac/.local/share/cl.skpt.rackmac/{Session,Running}*
done
rm -rf "${h:?}/emacs/emacs"; cp -a "$WARM" "$h/emacs/emacs"; mkdir -p "$h/emacs-daemon"; cp -a "$WARM" "$h/emacs-daemon/emacs"
# no tip of the day, and Save in Microsoft's formats without asking
sed -i 's#</oor:items>#<item oor:path="/org.openoffice.Office.Common/Misc"><prop oor:name="ShowTipOfTheDay" oor:op="fuse"><value>false</value></prop></item><item oor:path="/org.openoffice.Office.Common/Save/Document"><prop oor:name="WarnAlienFormat" oor:op="fuse"><value>false</value></prop></item></oor:items>#' \
  "$h"/libreoffice/libreoffice/.config/libreoffice/4/user/registrymodifications.xcu
backwards=$(echo $programs | tr ' ' '\n' | tac | tr '\n' ' ')
for round in $(seq "$rounds"); do
  order=$programs; [ $((round % 2)) = 0 ] && order=$backwards
  if [ "$what" = typing ]; then
    for file in long.txt long.docx; do for p in $order; do can $p $file && one $p $file long; done; done
    continue
  fi
  for file in - long.txt note long.docx large.xlsx deck.pptx long.pdf; do for p in $order; do
    can $p $file || continue
    f=$file; [ $file = note ] && { f=long.md; [ $p = emacs ] && f=long.org; }
    case $f in -) one $p - idle; one $p - idle;; long.pdf) one $p $f idle;; *) one $p $f idle,type,save,scroll;; esac
    case $f in -|long.txt|long.md|long.org) ;; *) one $p - openin $f;; esac      # texts open at once, and take no reading
  done; done
  FIRST="$EMACS --daemon" client="$(dirname "$EMACS")/emacsclient -c" one emacs-daemon - idle; pkill -x emacs
done
rm -rf "${h:?}"
