#!/bin/bash
# compare.sh FILES OUT ROUNDS: two versions of Rackmac, LibreOffice and Emacs, in turn on one machine. One line of JSON for each run goes to OUT/runs.txt.
#   BEFORE, NOW  the two Rackmacs' programs     EMACS  Emacs's program     WARM  a home folder in which Emacs has compiled what it loads
files=$(cd "$1" && pwd); mkdir -p "$2"; out=$(cd "$2" && pwd); rounds=$3; here=$(cd "$(dirname "$0")" && pwd); h=$(mktemp -d); export SHOTS=$out/pictures
{ lscpu | grep -E "Model name|^CPU\(s\)|MHz|L3"; free -m | head -2; soffice --version; "$EMACS" --version | head -1
  du -sm --apparent-size "$(dirname "$(dirname "$BEFORE")")" "$(dirname "$(dirname "$NOW")")" "$(dirname "$(dirname "$EMACS")")" "$(dirname "$(dirname "$(readlink -f "$(command -v soffice)")")")"; } > "$out/machine.txt" 2>&1
one() { # LABEL FILE STEPS [SECOND]
  local app=$1; case $1 in before|now) app=rackmac;; emacs-daemon) app=emacs;; esac
  local program=$NOW; [ "$1" = before ] && program=$BEFORE
  local file=$2; [ "$file" = - ] || file=$files/$file
  HOMES=${homes:-$h/$1} RACKMAC=$program EMACS=${client:-$EMACS} timeout -k 5 240 sh "$here/run.sh" "$app" "$file" --label "$1" --shots "$SHOTS" --steps "$3" ${4:+--second "$files/$4"} >> "$out/runs.txt" || echo "no figures: $*" >> "$out/runs.txt"
}
# the first start ever, whose home folder is what the others begin with
mkdir -p "$h/empty"/{rackmac,libreoffice,emacs}
for p in before now libreoffice emacs; do
  app=$p; [ $p = before ] || [ $p = now ] && app=rackmac
  mkdir -p "$h/$p"; homes=$h/empty KEEP=$h/$p/$app one $p - idle; tail -1 "$out/runs.txt" | sed 's/"file": "none"/"file": "first ever"/' > "$h/line"; sed -i '$d' "$out/runs.txt"; cat "$h/line" >> "$out/runs.txt"
done
rm -rf "$h"/{before,now}/rackmac/.local/share/cl.skpt.rackmac/{Session,Running}* "$h/emacs/emacs"; cp -a "$WARM" "$h/emacs/emacs"; mkdir -p "$h/emacs-daemon"; cp -a "$WARM" "$h/emacs-daemon/emacs"
# no tip of the day, and Save in Microsoft's formats without asking
sed -i 's#</oor:items>#<item oor:path="/org.openoffice.Office.Common/Misc"><prop oor:name="ShowTipOfTheDay" oor:op="fuse"><value>false</value></prop></item><item oor:path="/org.openoffice.Office.Common/Save/Document"><prop oor:name="WarnAlienFormat" oor:op="fuse"><value>false</value></prop></item></oor:items>#' \
  "$h"/libreoffice/libreoffice/.config/libreoffice/4/user/registrymodifications.xcu
all=idle,type,save,scroll
for round in $(seq "$rounds"); do
  order="before now libreoffice emacs"; [ $((round % 2)) = 0 ] && order="emacs libreoffice now before"
  for file in - long.txt note long.docx large.xlsx deck.pptx long.pdf; do for p in $order; do
    f=$file
    case $p:$file in emacs:note) f=long.org;; before:note|now:note) f=long.md;; libreoffice:note|emacs:*.docx|emacs:*.xlsx|emacs:*.pptx|emacs:*.pdf) continue;; esac
    case $f in -) one $p - idle; one $p - idle;; long.pdf) one $p $f idle; one $p - openin $f;; *) one $p $f $all; one $p - openin $f;; esac
  done; done
  FIRST="$EMACS --daemon" client="$(dirname "$EMACS")/emacsclient -c" one emacs-daemon - idle; pkill -x emacs
done
rm -rf "$h"
