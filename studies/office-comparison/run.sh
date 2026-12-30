#!/bin/sh
# run.sh rackmac|libreoffice|emacs FILE|- [options of measure.py]: one run with a fresh copy of that program's home folder, on a display of its own.
#   HOMES    a folder with rackmac/, libreoffice/ and emacs/, each the home folder as the program leaves it after a first start, without a session (README.md)
#   RACKMAC  how Rackmac is started, such as dist/Rackmac/bin/cl.skpt.rackmac; EMACS the same for Emacs
#   FIRST    a command to run before, in that home folder and on that display
#   READER   set to anything: the desktop says that assistive technology is there, and every program describes its window to it, which takes time with each key.
#            Otherwise it says that none is, whatever this machine's own settings are: they are neither read nor changed
#   KEEP     where the home folder goes afterwards; otherwise it is deleted
here=$(cd "$(dirname "$0")" && pwd); app=$1; file=$2; shift 2
[ -e "$here/libscreen.so" ] || gcc -O2 -shared -fPIC -o "$here/libscreen.so" "$here/screen.c" -lX11 -lXext -l:libXtst.so.6
home=$(mktemp -d); lower=/tmp/$(date +%s%N); mv "$home" "$lower"; cp -a "$HOMES/$app/." "$lower/"      # typed into a dialog later, so no capitals
export FIRST lower
GSETTINGS_BACKEND=memory dbus-run-session -- xvfb-run -a -s "-screen 0 1280x1024x24" sh -c '[ -z "$READER" ] || gdbus call --session --dest org.a11y.Bus --object-path /org/a11y/bus --method org.freedesktop.DBus.Properties.Set org.a11y.Status IsEnabled "<true>" >/dev/null 2>&1; openbox >/dev/null 2>&1 & [ -z "$FIRST" ] || HOME=$lower $FIRST >/dev/null 2>&1; sleep 1; exec "$@"' sh \
  python3 "$here/measure.py" "$app" "$file" "$lower" "$@" 2>/dev/null | grep '^{'
if [ -n "$KEEP" ]; then rm -rf "$KEEP"; mv "$lower" "$KEEP"; else rm -rf "$lower"; fi
