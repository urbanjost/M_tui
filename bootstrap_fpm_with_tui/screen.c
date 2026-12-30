#if defined(_WIN32) && !defined(__CYGWIN__)
/* ============================================================================
 * Native Windows Console Implementation (Windows 10/11 Virtual Terminal Mode)
 * ============================================================================ */
#define WIN32_LEAN_AND_MEAN
#include <windows.h>
#include <io.h>
#include <stdio.h>

static HANDLE hIn  = INVALID_HANDLE_VALUE;
static HANDLE hOut = INVALID_HANDLE_VALUE;
static int    opened_conin  = 0;
static int    opened_conout = 0;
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
#ifndef DISABLE_NEWLINE_AUTO_RETURN
#define DISABLE_NEWLINE_AUTO_RETURN 0x0008
#endif

int stdout_is_tty(void) {
    return _isatty(_fileno(stdout)) ? 1 : 0;
}

int stdin_is_tty(void) {
    return _isatty(_fileno(stdin)) ? 1 : 0;
}

static HANDLE active_out_handle(void) {
    if (hOut != INVALID_HANDLE_VALUE) return hOut;
    if (stdout_is_tty()) return GetStdHandle(STD_OUTPUT_HANDLE);
    if (_isatty(_fileno(stderr))) return GetStdHandle(STD_ERROR_HANDLE);
    HANDLE h = CreateFileA("CONOUT$", GENERIC_READ | GENERIC_WRITE,
                           FILE_SHARE_READ | FILE_SHARE_WRITE, NULL, OPEN_EXISTING, 0, NULL);
    return (h != INVALID_HANDLE_VALUE) ? h : GetStdHandle(STD_ERROR_HANDLE);
}

void get_term_size(int *rows, int *cols) {
    CONSOLE_SCREEN_BUFFER_INFO csbi;
    HANDLE out = active_out_handle();
    if (GetConsoleScreenBufferInfo(out, &csbi)) {
        *cols = (int)(csbi.srWindow.Right - csbi.srWindow.Left + 1);
        *rows = (int)(csbi.srWindow.Bottom - csbi.srWindow.Top + 1);
    } else {
        *rows = 24;
        *cols = 80;
    }
    if (hOut == INVALID_HANDLE_VALUE && out != GetStdHandle(STD_OUTPUT_HANDLE) &&
        out != GetStdHandle(STD_ERROR_HANDLE)) {
        CloseHandle(out);
    }
}

void enable_raw_mode(void) {
    if (_isatty(_fileno(stdin))) {
        hIn = GetStdHandle(STD_INPUT_HANDLE);
        opened_conin = 0;
    } else {
        hIn = CreateFileA("CONIN$", GENERIC_READ | GENERIC_WRITE,
                          FILE_SHARE_READ | FILE_SHARE_WRITE, NULL, OPEN_EXISTING, 0, NULL);
        opened_conin = (hIn != INVALID_HANDLE_VALUE);
    }

    if (stdout_is_tty()) {
        hOut = GetStdHandle(STD_OUTPUT_HANDLE);
        opened_conout = 0;
    } else if (_isatty(_fileno(stderr))) {
        hOut = GetStdHandle(STD_ERROR_HANDLE);
        opened_conout = 0;
    } else {
        hOut = CreateFileA("CONOUT$", GENERIC_READ | GENERIC_WRITE,
                           FILE_SHARE_READ | FILE_SHARE_WRITE, NULL, OPEN_EXISTING, 0, NULL);
        opened_conout = (hOut != INVALID_HANDLE_VALUE);
        if (!opened_conout) hOut = GetStdHandle(STD_ERROR_HANDLE);
    }

    GetConsoleMode(hIn, &origInMode);
    GetConsoleMode(hOut, &origOutMode);
    origOutCP = GetConsoleOutputCP();
    origInCP  = GetConsoleCP();

    /* Enable UTF-8 codepage for ISO_10646 output */
    SetConsoleOutputCP(CP_UTF8);
    SetConsoleCP(CP_UTF8);

    /* Enable ANSI VT sequences on console output handle */
    DWORD outMode = origOutMode | ENABLE_VIRTUAL_TERMINAL_PROCESSING | DISABLE_NEWLINE_AUTO_RETURN;
    SetConsoleMode(hOut, outMode);

    /* Raw input + VT input sequences (converts arrows & SGR mouse to ESC[...) */
    DWORD inMode = (origInMode & ~(ENABLE_ECHO_INPUT | ENABLE_LINE_INPUT | ENABLE_PROCESSED_INPUT))

                   | ENABLE_VIRTUAL_TERMINAL_INPUT | ENABLE_WINDOW_INPUT | ENABLE_MOUSE_INPUT;
    SetConsoleMode(hIn, inMode);

    get_term_size(&lastRows, &lastCols);
}

void disable_raw_mode(void) {
    if (hIn != INVALID_HANDLE_VALUE) {
        SetConsoleMode(hIn, origInMode);
        if (opened_conin) {
            CloseHandle(hIn);
            opened_conin = 0;
        }
        hIn = INVALID_HANDLE_VALUE;
    }
    if (hOut != INVALID_HANDLE_VALUE) {
        SetConsoleMode(hOut, origOutMode);
        if (opened_conout) {
            CloseHandle(hOut);
            opened_conout = 0;
        }
        hOut = INVALID_HANDLE_VALUE;
    }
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
#include <fcntl.h>
#include <sys/select.h>
#include <sys/ioctl.h>
#include <signal.h>
#include <errno.h>

static struct termios orig_termios;
static volatile sig_atomic_t resized_flag = 0;
static int tty_in_fd  = -1;
static int tty_out_fd = -1;

static void handle_sigwinch(int sig) {
    (void)sig;
    resized_flag = 1;
}

static int get_tty_in(void) {
    if (tty_in_fd >= 0) return tty_in_fd;
    if (isatty(STDIN_FILENO)) return STDIN_FILENO;
    tty_in_fd = open("/dev/tty", O_RDWR);
    return (tty_in_fd >= 0) ? tty_in_fd : STDIN_FILENO;
}

static int get_tty_out(void) {
    if (tty_out_fd >= 0) return tty_out_fd;
    if (isatty(STDOUT_FILENO)) return STDOUT_FILENO;
    if (isatty(STDERR_FILENO)) return STDERR_FILENO;
    tty_out_fd = open("/dev/tty", O_WRONLY);
    return (tty_out_fd >= 0) ? tty_out_fd : STDERR_FILENO;
}

int stdout_is_tty(void) {
    return isatty(STDOUT_FILENO) ? 1 : 0;
}

int stdin_is_tty(void) {
   return isatty(STDIN_FILENO) ? 1 : 0;
}

void enable_raw_mode(void) {
    int in_fd = get_tty_in();
    (void)get_tty_out();

    tcgetattr(in_fd, &orig_termios);
    struct termios raw = orig_termios;

    /* Disable flow control (Ctrl+S / Ctrl+Q) and CR->NL translation */
    raw.c_iflag &= ~(IXON | IXOFF | ICRNL);

    /* Disable echo, canonical line buffering, signals, and extended input processing (Ctrl+V/Ctrl+S) */
    raw.c_lflag &= ~(ECHO | ICANON | ISIG | IEXTEN);

    raw.c_cc[VMIN]  = 1;
    raw.c_cc[VTIME] = 0;
    tcsetattr(in_fd, TCSAFLUSH, &raw);

    struct sigaction sa;
    sa.sa_handler = handle_sigwinch;
    sigemptyset(&sa.sa_mask);
    sa.sa_flags = 0;
    sigaction(SIGWINCH, &sa, NULL);
}

void disable_raw_mode(void) {
    int in_fd = get_tty_in();
    tcsetattr(in_fd, TCSAFLUSH, &orig_termios);

    if (tty_in_fd >= 0) {
        close(tty_in_fd);
        tty_in_fd = -1;
    }
    if (tty_out_fd >= 0) {
        close(tty_out_fd);
        tty_out_fd = -1;
    }
}

void get_term_size(int *rows, int *cols) {
    struct winsize ws;
    int fd = get_tty_out();
    if (ioctl(fd, TIOCGWINSZ, &ws) == 0 && ws.ws_row > 0 && ws.ws_col > 0) {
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

    int in_fd = get_tty_in();
    fd_set fds;
    FD_ZERO(&fds);
    FD_SET(in_fd, &fds);

    struct timeval tv;
    struct timeval *tv_ptr = NULL;
    if (timeout_ms >= 0) {
        tv.tv_sec = timeout_ms / 1000;
        tv.tv_usec = (timeout_ms % 1000) * 1000;
        tv_ptr = &tv;
    }

    int ret = select(in_fd + 1, &fds, NULL, NULL, tv_ptr);
    if (ret < 0) {
        if (errno == EINTR && resized_flag) {
            resized_flag = 0;
            return -2;
        }
        return -1;
    }
    if (ret == 0) return -1;

    unsigned char c;
    if (read(in_fd, &c, 1) == 1) return (int)c;
    return -1;
}
#endif
/* ============================================================================
 * Cross-Platform Directory Enumeration (POSIX & Native Windows)
 * ============================================================================ */
#if defined(_WIN32) && !defined(__CYGWIN__)
int list_dir_entries(const char *path, char *buf, int buf_size) {
    char pattern[MAX_PATH];
    WIN32_FIND_DATAA ffd;
    HANDLE hFind;
    int pos = 0;

    if (!path || !*path) path = ".";
    snprintf(pattern, sizeof(pattern), "%s\\*", path);
    hFind = FindFirstFileA(pattern, &ffd);
    if (hFind == INVALID_HANDLE_VALUE) return -1;

    do {
        if (ffd.cFileName[0] == '.' &&
           (ffd.cFileName[1] == '\0' || (ffd.cFileName[1] == '.' && ffd.cFileName[2] == '\0'))) {
            continue;
        }
        int is_dir = (ffd.dwFileAttributes & FILE_ATTRIBUTE_DIRECTORY) ? 1 : 0;
        int n = snprintf(buf + pos, (size_t)(buf_size - pos), "%s%s\n",
                         ffd.cFileName, is_dir ? "/" : "");
        if (n < 0 || pos + n >= buf_size) break;
        pos += n;
    } while (FindNextFileA(hFind, &ffd));

    FindClose(hFind);
    if (pos < buf_size) buf[pos] = '\0';
    return pos;
}
#else
#include <dirent.h>
#include <sys/stat.h>
#include <stdio.h>
#include <string.h>

int list_dir_entries(const char *path, char *buf, int buf_size) {
    DIR *d;
    struct dirent *ent;
    struct stat st;
    char full[4096];
    int pos = 0;

    if (!path || !*path) path = ".";
    d = opendir(path);
    if (!d) return -1;

    while ((ent = readdir(d)) != NULL) {
        if (ent->d_name[0] == '.' &&
           (ent->d_name[1] == '\0' || (ent->d_name[1] == '.' && ent->d_name[2] == '\0'))) {
            continue;
        }
        int is_dir = 0;
#ifdef DT_DIR
        if (ent->d_type == DT_DIR) {
            is_dir = 1;
        } else if (ent->d_type == DT_REG) {
            is_dir = 0;
        } else
#endif
        {
            snprintf(full, sizeof(full), "%s/%s", path, ent->d_name);
            is_dir = (stat(full, &st) == 0 && S_ISDIR(st.st_mode)) ? 1 : 0;
        }
        int n = snprintf(buf + pos, (size_t)(buf_size - pos), "%s%s\n",
                         ent->d_name, is_dir ? "/" : "");
        if (n < 0 || pos + n >= buf_size) break;
        pos += n;
    }

    closedir(d);
    if (pos < buf_size) buf[pos] = '\0';
    return pos;
}
#endif
