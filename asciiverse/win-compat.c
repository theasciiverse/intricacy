/* Asciiverse, Windows only: what MSYS2's static ncurses needs from the C
 * library it was built with (MSYS2's gcc and mingw-w64) that GHC's own
 * mingw-w64 toolchain, which links the game, does not have. Linked into
 * the ncurses archive by asciiverse/win-ncurses.sh. No headers: theirs
 * would declare some of these differently.
 *   __stack_chk_*, __chk_fail: gcc's stack protector and fortify hooks
 *   stat64, fstat64: newer mingw-w64's names for UCRT's _stat64 and
 *   _fstat64 (the same struct)
 * And intrflush(), in place of ncurses' own (renamed in the archive by
 * win-ncurses.sh): that one sets a termios flag and, without termios, as
 * on Windows, always fails (its code there is a FIXME). hscurses calls it
 * while starting curses and stops on the failure; there is nothing to
 * set in the Windows console, so it succeeds here. */
struct _stat64;
extern void abort(void);
extern int __cdecl _stat64(const char *, struct _stat64 *);
extern int __cdecl _fstat64(int, struct _stat64 *);

void *__stack_chk_guard = (void *) 0x2f8a9b5c4e3d1a07ULL;
void __stack_chk_fail(void) { abort(); }
void __chk_fail(void) { abort(); }
int stat64(const char *path, struct _stat64 *buf) { return _stat64(path, buf); }
int fstat64(int fd, struct _stat64 *buf) { return _fstat64(fd, buf); }
int intrflush(void *win, _Bool flag) { (void) win; (void) flag; return 0; }
