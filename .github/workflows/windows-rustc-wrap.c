/* cargo RUSTC_WRAPPER. Forwards one rustc invocation. When that invocation
 * compiles the oxrocksdb_sys crate and emits a link product, hide the
 * duplicate std::exception_ptr definitions in the rlib it just wrote.
 * A metadata-only rustc (cargo pipelining) does not write the rlib.
 * The crate name uses an underscore; the package directory uses a hyphen.
 */
#include <windows.h>
#include <shellapi.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <wchar.h>

#pragma comment(lib, "shell32.lib")

#define MAX_RESP (64 * 1024 * 1024)
#define MAX_TOK 32768

static int saw_crate = 0;
static int saw_emit = 0;
static int saw_link_emit = 0;
static int pending_emit = 0;
static int pending_out_dir = 0;
static wchar_t out_dir[MAX_TOK];

static void append(wchar_t **buf, size_t *len, size_t *cap, const wchar_t *s) {
    size_t n = wcslen(s);
    if (*len + n + 1 > *cap) {
        size_t ncap = *cap ? *cap * 2 : 4096;
        while (*len + n + 1 > ncap) {
            ncap *= 2;
        }
        wchar_t *grown = (wchar_t *)realloc(*buf, ncap * sizeof(wchar_t));
        if (!grown) {
            fwprintf(stderr, L"rustc-wrap: out of memory\n");
            exit(2);
        }
        *buf = grown;
        *cap = ncap;
    }
    memcpy(*buf + *len, s, (n + 1) * sizeof(wchar_t));
    *len += n;
}

static int needs_quote(const wchar_t *s) {
    if (*s == L'\0') {
        return 1;
    }
    for (; *s; s++) {
        if (*s == L' ' || *s == L'\t' || *s == L'"') {
            return 1;
        }
    }
    return 0;
}

static void append_arg(wchar_t **buf, size_t *len, size_t *cap, const wchar_t *arg) {
    const wchar_t *p;
    if (*len > 0) {
        append(buf, len, cap, L" ");
    }
    if (!needs_quote(arg)) {
        append(buf, len, cap, arg);
        return;
    }
    append(buf, len, cap, L"\"");
    for (p = arg; *p; p++) {
        wchar_t tmp[2];
        if (*p == L'"') {
            append(buf, len, cap, L"\\\"");
            continue;
        }
        tmp[0] = *p;
        tmp[1] = L'\0';
        append(buf, len, cap, tmp);
    }
    append(buf, len, cap, L"\"");
}

static int run_command(wchar_t *cmd) {
    STARTUPINFOW si;
    PROCESS_INFORMATION pi;
    DWORD code = 1;
    ZeroMemory(&si, sizeof si);
    si.cb = sizeof si;
    ZeroMemory(&pi, sizeof pi);
    if (!CreateProcessW(NULL, cmd, NULL, NULL, TRUE, 0, NULL, NULL, &si, &pi)) {
        fwprintf(stderr, L"rustc-wrap: CreateProcess failed (%lu)\n", GetLastError());
        return 2;
    }
    WaitForSingleObject(pi.hProcess, INFINITE);
    if (!GetExitCodeProcess(pi.hProcess, &code)) {
        code = 1;
    }
    CloseHandle(pi.hProcess);
    CloseHandle(pi.hThread);
    return (int)code;
}

static int emit_has_link(const wchar_t *value) {
    const wchar_t *p = value;
    while (*p) {
        const wchar_t *start = p;
        while (*p && *p != L',') {
            p++;
        }
        if ((size_t)(p - start) == 4 && wcsncmp(start, L"link", 4) == 0) {
            return 1;
        }
        if (*p == L',') {
            p++;
        }
    }
    return 0;
}

static void copy_out_dir(const wchar_t *value) {
    wcsncpy(out_dir, value, MAX_TOK - 1);
    out_dir[MAX_TOK - 1] = L'\0';
}

static void note_token(const wchar_t *tok) {
    /* Cargo's cwd for rustc is not the workspace root, so the hide script
     * cannot find the rlib with a relative target/ path. --out-dir is absolute. */
    if (pending_out_dir) {
        pending_out_dir = 0;
        copy_out_dir(tok);
        return;
    }
    if (pending_emit) {
        pending_emit = 0;
        saw_emit = 1;
        if (emit_has_link(tok)) {
            saw_link_emit = 1;
        }
        return;
    }
    if (wcscmp(tok, L"oxrocksdb_sys") == 0 || wcscmp(tok, L"--crate-name=oxrocksdb_sys") == 0) {
        saw_crate = 1;
    }
    if (wcscmp(tok, L"--out-dir") == 0) {
        pending_out_dir = 1;
        return;
    }
    if (wcsncmp(tok, L"--out-dir=", 10) == 0) {
        copy_out_dir(tok + 10);
    }
    if (wcscmp(tok, L"--emit") == 0) {
        pending_emit = 1;
        return;
    }
    if (wcsncmp(tok, L"--emit=", 7) == 0) {
        saw_emit = 1;
        if (emit_has_link(tok + 7)) {
            saw_link_emit = 1;
        }
    }
}

static int scan_response(const wchar_t *path, int depth);

static int scan_units(const wchar_t *units, size_t nunits, int depth) {
    size_t i = 0;
    wchar_t *tok = (wchar_t *)malloc(MAX_TOK * sizeof(wchar_t));
    if (!tok) {
        return 2;
    }
    while (i < nunits) {
        size_t t = 0;
        int quoted = 0;
        while (i < nunits && (units[i] == L' ' || units[i] == L'\t' || units[i] == L'\n' || units[i] == L'\r')) {
            i++;
        }
        if (i >= nunits) {
            break;
        }
        if (units[i] == L'"') {
            quoted = 1;
            i++;
        }
        while (i < nunits) {
            wchar_t ch = units[i];
            if (quoted) {
                if (ch == L'"') {
                    i++;
                    break;
                }
                if (ch == L'\\' && i + 1 < nunits && units[i + 1] == L'"') {
                    i++;
                    ch = units[i];
                }
            } else if (ch == L' ' || ch == L'\t' || ch == L'\n' || ch == L'\r') {
                break;
            }
            if (t + 1 < MAX_TOK) {
                tok[t++] = ch;
            }
            i++;
        }
        tok[t] = L'\0';
        if (t == 0) {
            continue;
        }
        if (tok[0] == L'@') {
            int rc = scan_response(tok + 1, depth + 1);
            if (rc != 0) {
                free(tok);
                return rc;
            }
            continue;
        }
        note_token(tok);
    }
    free(tok);
    return 0;
}

static int scan_response(const wchar_t *path, int depth) {
    FILE *file;
    unsigned char *buf;
    long size;
    size_t n;
    int rc;
    if (depth > 3) {
        fwprintf(stderr, L"rustc-wrap: response file nested too deep\n");
        return 2;
    }
    if (!path[0]) {
        return 2;
    }
    file = _wfopen(path, L"rb");
    if (!file) {
        fwprintf(stderr, L"rustc-wrap: cannot read response file %ls\n", path);
        return 2;
    }
    if (fseek(file, 0, SEEK_END) != 0) {
        fclose(file);
        return 2;
    }
    size = ftell(file);
    if (size < 0 || size > MAX_RESP) {
        fclose(file);
        fwprintf(stderr, L"rustc-wrap: response file is too large\n");
        return 2;
    }
    if (fseek(file, 0, SEEK_SET) != 0) {
        fclose(file);
        return 2;
    }
    buf = (unsigned char *)malloc((size_t)size + 2);
    if (!buf) {
        fclose(file);
        return 2;
    }
    n = fread(buf, 1, (size_t)size, file);
    fclose(file);
    buf[n] = 0;
    buf[n + 1] = 0;
    if (n >= 2 && buf[0] == 0xFF && buf[1] == 0xFE) {
        rc = scan_units((const wchar_t *)(buf + 2), (n - 2) / 2, depth);
    } else {
        wchar_t *wide = (wchar_t *)malloc((n + 1) * sizeof(wchar_t));
        size_t i;
        if (!wide) {
            free(buf);
            return 2;
        }
        for (i = 0; i < n; i++) {
            wide[i] = (wchar_t)buf[i];
        }
        wide[n] = L'\0';
        rc = scan_units(wide, n, depth);
        free(wide);
    }
    free(buf);
    return rc;
}

static int should_hide(void) {
    /* Cargo's default emit includes the link product. A metadata-only
     * invocation passes --emit without "link" and does not write the rlib. */
    if (!saw_crate) {
        return 0;
    }
    if (!saw_emit) {
        return 1;
    }
    return saw_link_emit;
}

int main(void) {
    int argc = 0;
    int i;
    wchar_t **argv = CommandLineToArgvW(GetCommandLineW(), &argc);
    wchar_t *cmd = NULL;
    size_t len = 0;
    size_t cap = 0;
    const wchar_t *script;
    int code;

    if (!argv || argc < 2) {
        fwprintf(stderr, L"rustc-wrap: missing rustc command\n");
        return 2;
    }
    for (i = 1; i < argc; i++) {
        int rc;
        append_arg(&cmd, &len, &cap, argv[i]);
        if (argv[i][0] == L'@') {
            rc = scan_response(argv[i] + 1, 1);
            if (rc != 0) {
                free(cmd);
                LocalFree(argv);
                return rc;
            }
            continue;
        }
        note_token(argv[i]);
    }
    code = run_command(cmd);
    free(cmd);
    if (code != 0 || !should_hide()) {
        LocalFree(argv);
        return code;
    }
    fwprintf(stderr, L"rustc-wrap: oxrocksdb_sys link product, hiding duplicate symbols\n");
    script = _wgetenv(L"WINB_ROCKSDB_HIDE");
    if (!script || !script[0]) {
        fwprintf(stderr, L"rustc-wrap: WINB_ROCKSDB_HIDE is not set\n");
        LocalFree(argv);
        return 2;
    }
    cmd = NULL;
    len = 0;
    cap = 0;
    if (!out_dir[0]) {
        fwprintf(stderr, L"rustc-wrap: rustc command had no --out-dir\n");
        LocalFree(argv);
        return 2;
    }
    append_arg(&cmd, &len, &cap, L"python.exe");
    append_arg(&cmd, &len, &cap, script);
    append_arg(&cmd, &len, &cap, L"--require");
    append_arg(&cmd, &len, &cap, L"--out-dir");
    append_arg(&cmd, &len, &cap, out_dir);
    code = run_command(cmd);
    free(cmd);
    LocalFree(argv);
    return code;
}
