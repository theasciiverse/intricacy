#!/bin/sh
# The release build of Intricacy's curses client, into stage/ with the
# tutorial and initiation levels, licence, readme and news. $FLAGS are the
# cabal flags (the release workflow sets them).
#   Linux: against the system's ncursesw
#   macOS: against the system's ncurses (asciiverse/mac-ncurses-pc.sh)
#   Windows: not yet (PATCHES.md says what was tried)
set -eu
root=$(cd "$(dirname "$0")/.." && pwd)
cd "$root"
jobs=${JOBS:-4}
case "$(uname -s)" in
  Linux) cabal build $FLAGS -j"$jobs" exe:intricacy ;;
  Darwin)
    sh asciiverse/mac-ncurses-pc.sh
    PKG_CONFIG_PATH="$root/av-build/pkgconfig" cabal build $FLAGS -j"$jobs" exe:intricacy ;;
  *) echo "build.sh: no Windows build yet (PATCHES.md)" >&2; exit 1 ;;
esac
rm -rf stage
mkdir -p stage
cp "$(cabal list-bin $FLAGS exe:intricacy)" stage/
for b in stage/intricacy stage/intricacy.exe; do [ -f "$b" ] && command -v strip >/dev/null && strip "$b"; done; true
cp -r tutorial initiation stage/
cp COPYING README.md NEWS.md stage/
if [ "$(uname -s)" = Darwin ]; then
  otool -L stage/intricacy
  if otool -L stage/intricacy | tail -n +2 | grep -v -E "^\s*/(usr/lib|System/Library)/"; then
    echo "intricacy links a library outside the system" >&2; exit 1
  fi
fi
ls -la stage
