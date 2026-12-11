/* Native helpers for the rich Lean package. */
#include <stdint.h>
#ifdef _WIN32
#include <windows.h>
#else
#include <sys/ioctl.h>
#include <unistd.h>
#endif

/* Terminal size of file descriptor `fd`, packed as (columns << 32) | rows; 0 if unknown.
   `nonce` is unused: it only keeps the Lean compiler from treating calls as constants. */
uint64_t rich_terminal_size(uint32_t fd, uint64_t nonce) {
  (void)nonce;
#ifdef _WIN32
  HANDLE h = GetStdHandle(fd == 2 ? STD_ERROR_HANDLE : (fd == 0 ? STD_INPUT_HANDLE : STD_OUTPUT_HANDLE));
  CONSOLE_SCREEN_BUFFER_INFO info;
  if (GetConsoleScreenBufferInfo(h, &info)) {
    uint64_t cols = (uint64_t)(info.srWindow.Right - info.srWindow.Left + 1);
    uint64_t rows = (uint64_t)(info.srWindow.Bottom - info.srWindow.Top + 1);
    return (cols << 32) | rows;
  }
  return 0;
#else
  struct winsize ws;
  if (ioctl((int)fd, TIOCGWINSZ, &ws) == 0 && ws.ws_col > 0) {
    return ((uint64_t)ws.ws_col << 32) | (uint64_t)ws.ws_row;
  }
  return 0;
#endif
}
