#!/bin/sh
# Windows only, for hscurses: MSYS2's UCRT64 ncurses (it draws in the
# Windows console), static, in av-build/ncurses/, named the way hscurses
# asks for it (extra-libraries: ncurses), with an ncursesw.pc for the
# game's pkgconfig-depends and MSYS2's pkg-config to read it (in
# av-build/ncurses/bin, which the caller puts first on PATH). Writes
# cabal.project.local pointing every package (hscurses is a dependency, so
# command-line options would not reach it) at the headers and library. The runner's MSYS2
# is at C:\msys64.
set -eu
msys=${MSYS2_ROOT:-/c/msys64}
"$msys/usr/bin/pacman" -S --noconfirm --needed mingw-w64-ucrt-x86_64-ncurses mingw-w64-ucrt-x86_64-pkgconf mingw-w64-ucrt-x86_64-gcc >/dev/null
d="$PWD/av-build/ncurses"
rm -rf "$d" && mkdir -p "$d/bin" "$d/lib" "$d/include/ncursesw" "$d/pkgconfig"
cp "$msys"/ucrt64/bin/pkg-config.exe "$msys"/ucrt64/bin/pkgconf.exe "$msys"/ucrt64/bin/libpkgconf*.dll "$d/bin/" 2>/dev/null || true
[ -f "$d/bin/pkg-config.exe" ] || cp "$d/bin/pkgconf.exe" "$d/bin/pkg-config.exe"
# asciiverse/win-compat.c added to it: what ncurses needs from MSYS2's C
# library that GHC's toolchain lacks
cp "$msys/ucrt64/lib/libncursesw.a" "$d/lib/libncursesw.a"
# ncurses' intrflush() steps aside for win-compat.c's (it always fails
# without termios)
PATH="$msys/ucrt64/bin:$PATH" objcopy --redefine-sym intrflush=_nc_av_unused_intrflush "$d/lib/libncursesw.a"
PATH="$msys/ucrt64/bin:$PATH" gcc -O2 -fno-stack-protector -c asciiverse/win-compat.c -o "$d/win-compat.o"
PATH="$msys/ucrt64/bin:$PATH" ar rs "$d/lib/libncursesw.a" "$d/win-compat.o"
cp "$d/lib/libncursesw.a" "$d/lib/libncurses.a"
cp "$d/lib/libncursesw.a" "$d/lib/libcurses.a"
cp -r "$msys/ucrt64/include/ncursesw/." "$d/include/"
cp -r "$msys/ucrt64/include/ncursesw/." "$d/include/ncursesw/"
# static: every file that includes curses (hsc2hs's too) must say so, or
# the functions are looked for in a DLL
for h in "$d"/include/curses.h "$d"/include/ncurses.h "$d"/include/ncursesw/curses.h "$d"/include/ncursesw/ncurses.h; do
  [ -f "$h" ] || continue
  { echo '#ifndef NCURSES_STATIC'; echo '#define NCURSES_STATIC'; echo '#endif'; cat "$h"; } > "$h.tmp" && mv "$h.tmp" "$h"
done
w=$(cygpath -m "$d")
cat > "$d/pkgconfig/ncursesw.pc" <<PC
Name: ncursesw
Description: MSYS2 UCRT64 ncurses, static
Version: 6.5
Libs: -L$w/lib -lncursesw
Cflags: -I$w/include -DNCURSES_STATIC
PC
cat > "${PROJECT_LOCAL:-cabal.project.local}" <<CP
-- written by asciiverse/win-ncurses.sh
package *
  extra-include-dirs: $w/include
  extra-lib-dirs: $w/lib
  ghc-options: -optc-DNCURSES_STATIC
CP
cat "${PROJECT_LOCAL:-cabal.project.local}"
