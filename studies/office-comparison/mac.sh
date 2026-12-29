#!/bin/sh
# Rackmac beside Pages, Numbers, Keynote and LibreOffice on a Mac: start, opening a file, memory, processor at rest and size on disk.
# IT OPENS WINDOWS, so only the person at the Mac starts it. It quits each program it started, needs no permission, and changes copies only.
#   sh mac.sh FOLDER-WITH-FILES [ROUNDS]      the files of make_files.py
# There is no picture of the screen here, so "at rest" stands for "open": the program has used under a twentieth of a processor for a whole second.
# A key's time on the screen needs the permission to record the screen, and is not measured.
files=$1; rounds=${2:-3}; work=$(mktemp -d)
[ -d "$files" ] || { echo "say where the files are: sh mac.sh FOLDER [ROUNDS]"; exit 2; }
now() { perl -MTime::HiRes=time -e 'printf "%d\n", time*1000'; }
# processor time of a process and its children, in ms: ps says [hours:]minutes:seconds.hundredths
used() { ps -A -o pid=,ppid=,time= | awk -v root="$1" '{ n=split($3,t,":"); s=0; for(i=1;i<=n;i++) s=s*60+t[i]; time[$1]=s; up[$1]=$2 }
  END { for (p in time) { q=p; while (q!=root && (q in up) && q!=0) q=up[q]; if (q==root) sum+=time[p] } printf "%d\n", sum*1000 }'; }
memory() { footprint -p "$1" 2>/dev/null | awk '/Footprint:/ { for(i=1;i<=NF;i++) if ($i=="Footprint:") { print $(i+1) $(i+2); exit } }'; }
find_app() { for d in /Applications "$HOME/Applications"; do for n in "$@"; do [ -d "$d/$n.app" ] && { echo "$d/$n.app"; return; }; done; done; }
pid_of() { pgrep -f "^$1/Contents/MacOS/" | head -1; }
one() {   # program, file or nothing
  app=$1; file=$2; name=$(basename "$app" .app)
  [ -n "$(pid_of "$app")" ] && { echo "$name is running: quit it first"; return; }
  if [ -n "$file" ]; then cp "$file" "$work/"; set -- -a "$app" "$work/$(basename "$file")"; else set -- -a "$app"; fi
  start=$(now); open "$@"
  pid=; while [ -z "$pid" ]; do pid=$(pid_of "$app"); [ $(($(now)-start)) -gt 60000 ] && { echo "$name did not start"; return; }; done
  # each look at ps takes some 20 ms, and a second at rest is taken off again
  mark=$(now); before=$(used "$pid"); sleep .5
  while :; do t=$(now); u=$(used "$pid"); if [ $((u-before)) -gt 50 ]; then before=$u; mark=$t; elif [ $((t-mark)) -ge 1000 ]; then break; fi; sleep .05; [ $((t-start)) -gt 120000 ] && break; done
  opened=$((mark-start)); work_done=$(used "$pid"); sleep 3; held=$(memory "$pid")
  a=$(used "$pid"); sleep 15; b=$(used "$pid")
  echo "$name | ${file:+$(basename "$file")} | at rest after $opened ms | processor $work_done ms | memory $held | at rest it uses $(((b-a)*100/150))/100 percent"
  kill "$pid"; i=0; while kill -0 "$pid" 2>/dev/null && [ $i -lt 50 ]; do sleep .2; i=$((i+1)); done
}
system=$(sw_vers -productVersion); echo "macOS $system, $(sysctl -n machdep.cpu.brand_string), $(($(sysctl -n hw.memsize)/1073741824)) GB"
rackmac=$(find_app Rackmac); libre=$(find_app LibreOffice); pages=$(find_app Pages "Pages Creator Studio"); numbers=$(find_app Numbers "Numbers Creator Studio"); keynote=$(find_app Keynote "Keynote Creator Studio")
for a in "$rackmac" "$libre" "$pages" "$numbers" "$keynote"; do [ -n "$a" ] && echo "$(basename "$a" .app) $(defaults read "$a/Contents/Info" CFBundleShortVersionString): $(du -sm "$a" | cut -f1) MB on disk"; done
round=1
while [ "$round" -le "$rounds" ]; do
  echo "round $round"
  for a in "$rackmac" "$libre" "$pages" "$numbers" "$keynote"; do [ -n "$a" ] && one "$a" ""; done
  for f in short.docx long.docx large.xlsx deck.pptx; do
    case $f in *.docx) own=$pages;; *.xlsx) own=$numbers;; *.pptx) own=$keynote;; esac
    for a in "$rackmac" "$libre" "$own"; do [ -n "$a" ] && one "$a" "$files/$f"; done
  done
  round=$((round+1))
done
echo "The copies are in $work"
