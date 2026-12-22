#!/bin/sh
# macOS only: an ncursesw.pc for the game's pkgconfig-depends, pointing at
# the system's ncurses (/usr/lib/libncurses, wide characters included);
# macOS ships none, and Homebrew's would not be on players' machines.
# Writes av-build/pkgconfig/ncursesw.pc; the caller sets PKG_CONFIG_PATH.
set -eu
mkdir -p av-build/pkgconfig
cat > av-build/pkgconfig/ncursesw.pc <<PC
Name: ncursesw
Description: macOS system ncurses
Version: 6.0
Libs: -lncurses
Cflags:
PC
