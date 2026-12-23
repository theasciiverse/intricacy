# Changes from upstream

This is the Asciiverse packaging of [Intricacy](https://mbays.sdf.org/intricacy/)
by Martin Bays (GPL-3.0-or-later), built from upstream's `master` at
`212b125` (0.9.1.1, 6 September 2026; upstream tags releases on Hackage, not
in git). Upstream is the `upstream` remote
(https://thegonz.net/~intricacy/intricacy.git); the `asciiverse` branch
carries the changes below.

The catalog builds the curses edition only (`-f curses -f -sdl2 -f -sound
-f -embed`). Online play uses Martin's server at i.thegonz.net, unchanged.

## Ours

- **Data beside the binary.** The tutorial and initiation locks were found
  through cabal's data path only, so a binary unpacked anywhere else could
  not start a lock. `getDataPath` now looks beside the executable first and
  falls back to the cabal path (`Mundanities.hs`).
- **The player's files in the state folder.** Settings, solutions, cached
  locks and the player's own locks went to `~/.intricacy`. A new player's
  now go to `$XDG_STATE_HOME/intricacy`, else `~/.local/state/intricacy`
  (Linux), `~/Library/Application Support/intricacy` (macOS) or
  `%LocalAppData%\intricacy` (Windows). An existing `~/.intricacy` is still
  used, and `--datadir` and `INTRICACY_PATH` still override both
  (`Mundanities.hs`).

## Packaging

- `.github/workflows/asciiverse-release.yml`: builds the curses edition
  for Linux (x86-64 and ARM64), macOS (Intel and ARM) and Windows
  (x86-64) with GHC 9.8.2 (`asciiverse/build.sh`), smoke-tests it from
  another folder (all but Windows), and attaches archives and SHA256SUMS
  to the release.
- macOS Intel and ARM (from the av.2 release on), each on its own
  runner (GHC builds no cross compilers), against the system's ncurses:
  `asciiverse/mac-ncurses-pc.sh` writes the `ncursesw.pc` the cabal file
  asks pkg-config for, pointing at `/usr/lib/libncurses` (wide characters
  included), so nothing from Homebrew is linked; the build fails if the
  binary links anything outside the system.
- Windows x86-64 (from v0.9.1.1-av.3), `intricacy-x86_64-pc-windows-gnu.zip`
  with `intricacy.exe`, `tutorial` and `initiation`: GHC 9.8.2 on
  windows-2025 with MSYS2's UCRT64 ncurses, whose console driver draws in
  the Windows console, linked in statically (`asciiverse/win-ncurses.sh`:
  the library under the names hscurses and the cabal file ask for, an
  `ncursesw.pc`, MSYS2's pkg-config, `cabal.project.local` so hscurses
  sees them, and the headers marked `NCURSES_STATIC`). MSYS2 builds that
  library with its own gcc and a newer mingw-w64 than the one inside GHC,
  which links the game: it calls gcc's stack-protector and fortify hooks
  (`__stack_chk_fail`, `__stack_chk_guard`, `__chk_fail`) and newer
  mingw-w64's `stat64` and `fstat64`, which GHC's toolchain lacks. That
  stopped the first attempt (2026-12-22). `asciiverse/win-compat.c`
  (ours, as in theasciiverse/fear-of-view) gives them, added to the
  ncurses archive: the hooks abort, as gcc's own do, and the two stat
  calls are UCRT's `_stat64` and `_fstat64`, the same functions under
  their UCRT names. It also gives `intrflush()`, in place of ncurses'
  own, which `win-ncurses.sh` renames in the archive: ncurses sets a
  termios flag there and without termios, as on Windows, always fails
  (its code is a FIXME), and hscurses stops on that failure while
  starting curses (fear-of-view's first Windows archive did); there is
  nothing to set in the Windows console, so it succeeds. No Windows
  ARM64: GHC has no Windows ARM64 build.
  Not smoke-tested by the workflow (its test needs a pty); the catalog's
  smoke test runs it.
- `asciiverse/build.sh`: strips `intricacy.exe` by its full name on
  Windows, whose shells also answer `[ -f intricacy ]` for it.
- The macOS archives of v0.9.1.1-av.3 are those of v0.9.1.1-av.2,
  unchanged: GitHub's Mac runners were oversubscribed and the release
  changes nothing on the Mac side (`macos-carry` in the workflow).
- `asciiverse/smoke.py`: the smoke test.
- `asciiverse/intricacy.cast`: the catalog preview, the first six tutorial
  locks picked one after another.
