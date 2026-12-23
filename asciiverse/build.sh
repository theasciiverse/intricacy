#!/bin/sh
# The release build of Intricacy's curses client, into stage/ with the
# tutorial and initiation levels, licence, readme and news. $FLAGS are the
# cabal flags (the release workflow sets them).
#   Linux: against the system's ncursesw
#   macOS: against the system's ncurses (asciiverse/mac-ncurses-pc.sh)
#   Windows (x64; GHC has no Windows ARM64): intricacy.exe with MSYS2's
#       UCRT64 ncurses linked in (asciiverse/win-ncurses.sh)
set -eu
root=$(cd "$(dirname "$0")/.." && pwd)
cd "$root"
jobs=${JOBS:-4}
case "$(uname -s)" in
  Linux) cabal build $FLAGS -j"$jobs" exe:intricacy ;;
  Darwin)
    sh asciiverse/mac-ncurses-pc.sh
    PKG_CONFIG_PATH="$root/av-build/pkgconfig" cabal build $FLAGS -j"$jobs" exe:intricacy ;;
  *)
    sh asciiverse/win-ncurses.sh
    PATH="$root/av-build/ncurses/bin:$PATH" PKG_CONFIG_PATH="$root/av-build/ncurses/pkgconfig" cabal build $FLAGS -j"$jobs" exe:intricacy ;;
esac
rm -rf stage
mkdir -p stage
cp "$(cabal list-bin $FLAGS exe:intricacy)" stage/
# the .exe first: Windows shells answer [ -f stage/intricacy ] for it too
for b in stage/intricacy.exe stage/intricacy; do
  if [ -f "$b" ]; then command -v strip >/dev/null && strip "$b"; break; fi
done
cp -r tutorial initiation stage/
cp COPYING README.md NEWS.md stage/
if [ "$(uname -s)" = Darwin ]; then
  otool -L stage/intricacy
  if otool -L stage/intricacy | tail -n +2 | grep -v -E "^\s*/(usr/lib|System/Library)/"; then
    echo "intricacy links a library outside the system" >&2; exit 1
  fi
fi
ls -la stage
