#!/bin/bash
# Orca reads Rackmac (rackmac #967), on a display and a D-Bus session of their own:
#   dbus-run-session -- xvfb-run -a -s "-screen 0 1280x1024x24" rackmac-shell/tests/screen-readers/orca.sh OUT [document ...]
# The documents are those of steps.rkt. As Rally's rally-tests/screen-readers/orca.sh, which has this for a window of its own. It makes no sound.
set -u
here=$(cd "$(dirname "$0")" && pwd)
out=$(realpath "$1"); shift; [ $# -gt 0 ] || set -- note word sheet slides pdf settings permission picture
export LANG=${LANG:-C.UTF-8} RALLY_HOST=gtk GTK_IM_MODULE=gtk-im-context-simple
work=$(mktemp -d); trap 'kill $(jobs -p) 2>/dev/null; rm -rf "$work"' EXIT
python=$(command -v python3.12 || command -v python3)
export PLTADDONDIR=${PLTADDONDIR:-$(racket -e "(display (find-system-path 'addon-dir))")}
export HOME=$work XDG_RUNTIME_DIR=$work RACKMAC_TEST_PERSON=$work/person
mkdir "$RACKMAC_TEST_PERSON"
/usr/libexec/at-spi-bus-launcher --launch-immediately >/dev/null 2>&1 & sleep 1
for what in IsEnabled ScreenReaderEnabled; do
  gdbus call --session --dest org.a11y.Bus --object-path /org/a11y/bus --method org.freedesktop.DBus.Properties.Set org.a11y.Status $what '<true>' >/dev/null
done
# no speech server: what Orca says is only written down, and a machine without sound can't hold it up
mkdir -p "$work/.local/share/orca"
printf 'from orca import speech, braille, debug\ndebug.debugFile.reconfigure(line_buffering=True)\nspeech.init = lambda: None\nbraille.init = lambda *args: False\n' >"$work/.local/share/orca/orca-customizations.py"
export XDG_DATA_HOME=$work/.local/share
openbox >/dev/null 2>&1 &
sleep 1
"$python" "$(command -v orca)" --debug-file="$work/orca.txt" --replace >"$work/orca.log" 2>&1 &
for _ in $(seq 60); do [ -s "$work/orca.txt" ] && break; sleep 0.5; done
sleep 4
for document in "$@"; do racket "$here/rackmac.rkt" orca "$work/orca.txt" "$out" "$document"; done
cp "$work/orca.txt" "$out.debug"; tail -20 "$work/orca.log"
