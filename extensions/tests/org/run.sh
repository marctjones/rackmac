#!/bin/sh
# Makes Emacs's trees of tests/files again, and compares. ENTITIES is a file of names, one in a line, that Emacs wrote.
cd "$(dirname "$0")" || exit 2
if [ "$1" = trees ]; then
  set --; for f in files/*.org; do set -- "$@" "$f" "trees/$(basename "$f" .org).tree"; done
  emacs -Q --batch -l dump.el -f dump-files "$@" || exit 2
fi
set --; for f in files/*.org; do set -- "$@" "$f" "trees/$(basename "$f" .org).tree"; done
racket compare.rkt -v "${N:-6}" "${ENTITIES:-none}" "$@"
