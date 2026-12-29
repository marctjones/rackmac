#!/bin/sh
# run.sh rackmac|libreoffice FILE|- [options of measure.py]: one run with a fresh copy of that program's home folder, on a display of its own.
#   HOMES    a folder with rackmac/ and libreoffice/, each the home folder as the program leaves it after a first start, without a session (README.md)
#   RACKMAC  how Rackmac is started, such as dist/Rackmac/bin/cl.skpt.rackmac
here=$(cd "$(dirname "$0")" && pwd); app=$1; file=$2; shift 2
[ -e "$here/libscreen.so" ] || gcc -O2 -shared -fPIC -o "$here/libscreen.so" "$here/screen.c" -lX11 -lXext -l:libXtst.so.6
home=$(mktemp -d); lower=/tmp/$(date +%s%N); mv "$home" "$lower"; cp -a "$HOMES/$app/." "$lower/"      # typed into a dialog later, so no capitals
dbus-run-session -- xvfb-run -a -s "-screen 0 1280x1024x24" sh -c 'openbox >/dev/null 2>&1 & sleep 1; exec "$@"' sh \
  python3 "$here/measure.py" "$app" "$file" "$lower" "$@" 2>/dev/null | grep '^{'
