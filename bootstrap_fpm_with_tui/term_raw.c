#if defined(_WIN32) && !defined(__CYGWIN__)
/* ============================================================================
 * Native Windows Console Implementation (Windows 10/11 Virtual Terminal Mode)
 * ============================================================================ */
#define WIN32_LEAN_AND_MEAN
#include <windows.h>

static HANDLE hIn  = INVALID_HANDLE_VALUE;
static HANDLE hOut = INVALID_HANDLE_VALUE;
static DWORD origInMode  = 0;
static DWORD origOutMode = 0;
static UINT  origOutCP   = 0;
static UINT  origInCP    = 0;
static int   lastRows    = 24;
static int   lastCols    = 80;

#ifndef ENABLE_VIRTUAL_TERMINAL_PROCESSING
#define ENABLE_VIRTUAL_TERMINAL_PROCESSING 0x0004
#endif
#ifndef ENABLE_VIRTUAL_TERMINAL_INPUT
#define ENABLE_VIRTUAL_TERMINAL_INPUT 0x0200
#endif

void get_term_size(int *rows, int *cols) {
    CONSOLE_SCREEN_BUFFER_INFO csbi;
    HANDLE out = GetStdHandle(STD_OUTPUT_HANDLE);
    if (GetConsoleScreenBufferInfo(out, &csbi)) {
        *cols = (int)(csbi.srWindow.Right - csbi.srWindow.Left + 1);
        *rows = (int)(csbi.srWindow.Bottom - csbi.srWindow.Top + 1);
    } else {
        *rows = 24;
        *cols = 80;
    }
}

void enable_raw_mode(void) {
    hIn  = GetStdHandle(STD_INPUT_HANDLE);
    hOut = GetStdHandle(STD_OUTPUT_HANDLE);

    GetConsoleMode(hIn, &origInMode);
    GetConsoleMode(hOut, &origOutMode);
    origOutCP = GetConsoleOutputCP();
    origInCP  = GetConsoleCP();

    /* Enable UTF-8 codepage for ISO_10646 output */
    SetConsoleOutputCP(CP_UTF8);
    SetConsoleCP(CP_UTF8);

    /* Enable ANSI VT sequences on stdout */
#ifndef DISABLE_NEWLINE_AUTO_RETURN
#define DISABLE_NEWLINE_AUTO_RETURN 0x0008
#endif
    DWORD outMode = origOutMode | ENABLE_VIRTUAL_TERMINAL_PROCESSING | DISABLE_NEWLINE_AUTO_RETURN;
    SetConsoleMode(hOut, outMode);

    /* Raw input + VT input sequences (converts arrows & SGR mouse to ESC[...) */
    DWORD inMode = (origInMode & ~(ENABLE_ECHO_INPUT | ENABLE_LINE_INPUT | ENABLE_PROCESSED_INPUT))

                   | ENABLE_VIRTUAL_TERMINAL_INPUT | ENABLE_WINDOW_INPUT | ENABLE_MOUSE_INPUT;
    SetConsoleMode(hIn, inMode);

    get_term_size(&lastRows, &lastCols);
}

void disable_raw_mode(void) {
    if (hIn != INVALID_HANDLE_VALUE)  SetConsoleMode(hIn, origInMode);
    if (hOut != INVALID_HANDLE_VALUE) SetConsoleMode(hOut, origOutMode);
    if (origOutCP != 0) SetConsoleOutputCP(origOutCP);
    if (origInCP != 0)  SetConsoleCP(origInCP);
}

int read_key_byte(int timeout_ms) {
    static unsigned char pending_buf[32];
    static int pending_len = 0;
    static int pending_pos = 0;

    if (pending_pos < pending_len) {
        return (int)pending_buf[pending_pos++];
    }
    pending_len = 0;
    pending_pos = 0;

    DWORD wait_ms = (timeout_ms < 0) ? INFINITE : (DWORD)timeout_ms;

    for (;;) {
        int curRows, curCols;
        get_term_size(&curRows, &curCols);
        if (curRows != lastRows || curCols != lastCols) {
            lastRows = curRows;
            lastCols = curCols;
            return -2; /* KEY_RESIZE */
        }

        DWORD res = WaitForSingleObject(hIn, wait_ms);
        if (res != WAIT_OBJECT_0) return -1;

        INPUT_RECORD rec;
        DWORD numRead = 0;
        if (!PeekConsoleInputW(hIn, &rec, 1, &numRead) || numRead == 0) return -1;

        if (rec.EventType == WINDOW_BUFFER_SIZE_EVENT) {
            ReadConsoleInputW(hIn, &rec, 1, &numRead);
            get_term_size(&lastRows, &lastCols);
            return -2; /* KEY_RESIZE */
        }

        if (rec.EventType == KEY_EVENT) {
            /* With ENABLE_VIRTUAL_TERMINAL_INPUT, ReadFile reads UTF-8 & VT sequences directly */
            if (!rec.Event.KeyEvent.bKeyDown) {
                ReadConsoleInputW(hIn, &rec, 1, &numRead);
                if (timeout_ms >= 0) return -1;
                continue;
            }
            DWORD bytesRead = 0;
            if (ReadFile(hIn, pending_buf, sizeof(pending_buf), &bytesRead, NULL) && bytesRead > 0) {
                pending_len = (int)bytesRead;
                pending_pos = 1;
                return (int)pending_buf[0];
            }
            return -1;
        }

        /* Discard other unhandled console events and continue waiting */
        ReadConsoleInputW(hIn, &rec, 1, &numRead);
        if (timeout_ms >= 0) return -1;
    }
}

#else
/* ============================================================================
 * POSIX / Linux / macOS / Cygwin Implementation
 * ============================================================================ */
#include <termios.h>
#include <unistd.h>
#include <sys/select.h>
#include <sys/ioctl.h>
#include <signal.h>
#include <errno.h>

static struct termios orig_termios;
static volatile sig_atomic_t resized_flag = 0;

static void handle_sigwinch(int sig) {
    (void)sig;
    resized_flag = 1;
}

void enable_raw_mode(void) {
    tcgetattr(STDIN_FILENO, &orig_termios);
    struct termios raw = orig_termios;

    /* Disable flow control (Ctrl+S / Ctrl+Q) and CR->NL translation */
    raw.c_iflag &= ~(IXON | IXOFF | ICRNL);

    /* Disable echo, canonical line buffering, signals, and extended input processing (Ctrl+V/Ctrl+S) */
    raw.c_lflag &= ~(ECHO | ICANON | ISIG | IEXTEN);

    raw.c_cc[VMIN]  = 1;
    raw.c_cc[VTIME] = 0;
    tcsetattr(STDIN_FILENO, TCSAFLUSH, &raw);

    struct sigaction sa;
    sa.sa_handler = handle_sigwinch;
    sigemptyset(&sa.sa_mask);
    sa.sa_flags = 0;
    sigaction(SIGWINCH, &sa, NULL);
}

void disable_raw_mode(void) {
    tcsetattr(STDIN_FILENO, TCSAFLUSH, &orig_termios);
}

void get_term_size(int *rows, int *cols) {
    struct winsize ws;
    if (ioctl(STDOUT_FILENO, TIOCGWINSZ, &ws) == 0 && ws.ws_row > 0 && ws.ws_col > 0) {
        *rows = (int)ws.ws_row;
        *cols = (int)ws.ws_col;
    } else {
        *rows = 24;
        *cols = 80;
    }
}

int read_key_byte(int timeout_ms) {
    if (resized_flag) {
        resized_flag = 0;
        return -2;
    }

    fd_set fds;
    FD_ZERO(&fds);
    FD_SET(STDIN_FILENO, &fds);

    struct timeval tv;
    struct timeval *tv_ptr = NULL;
    if (timeout_ms >= 0) {
        tv.tv_sec = timeout_ms / 1000;
        tv.tv_usec = (timeout_ms % 1000) * 1000;
        tv_ptr = &tv;
    }

    int ret = select(STDIN_FILENO + 1, &fds, NULL, NULL, tv_ptr);
    if (ret < 0) {
        if (errno == EINTR && resized_flag) {
            resized_flag = 0;
            return -2;
        }
        return -1;
    }
    if (ret == 0) return -1;

    unsigned char c;
    if (read(STDIN_FILENO, &c, 1) == 1) return (int)c;
    return -1;
}
#endif
