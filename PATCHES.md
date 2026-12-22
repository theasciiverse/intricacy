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
  for Linux (x86-64 and ARM64) and macOS (Intel and ARM) with GHC 9.8.2
  (`asciiverse/build.sh`), smoke-tests it from another folder, and
  attaches archives and SHA256SUMS to the release.
- macOS Intel and ARM (from the av.2 release on), each on its own
  runner (GHC builds no cross compilers), against the system's ncurses:
  `asciiverse/mac-ncurses-pc.sh` writes the `ncursesw.pc` the cabal file
  asks pkg-config for, pointing at `/usr/lib/libncurses` (wide characters
  included), so nothing from Homebrew is linked; the build fails if the
  binary links anything outside the system.
- Windows (tried 2026-12-22, not shipped): GHC 9.8.2 on windows-2025 with
  MSYS2's UCRT64 ncurses, static (`asciiverse/win-ncurses.sh`: the
  library under the names hscurses and the cabal file ask for, an
  `ncursesw.pc`, MSYS2's pkg-config, `cabal.project.local` so hscurses
  sees them, and the headers marked `NCURSES_STATIC`). hscurses then
  builds, but the link fails: MSYS2's current ncurses calls `fstat64` and
  other UCRT functions that the older mingw-w64 import libraries shipped
  inside GHC 9.8.2 do not have. Next: build ncurses (or PDCurses) from
  source with GHC's own bundled clang, or a newer GHC. GHC has no Windows
  ARM64 build, so ARM64 would run the x64 one.
- `asciiverse/smoke.py`: the smoke test.
- `asciiverse/intricacy.cast`: the catalog preview, the first six tutorial
  locks picked one after another.
