/* Log link.exe stdout and stderr, then return its exit code.
 *
 * rustc drops linker diagnostics when the link succeeds (the linker_messages
 * lint is allow-by-default), so a /FORCE:MULTIPLE link hides every LNK4006.
 * This program is the -C linker for the final binaries: it forwards the
 * arguments to link.exe and appends both streams to the file in LINK_LOG.
 */
#include <shellapi.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <wchar.h>
#include <windows.h>

/* wmain is not the default CRT entry. CommandLineToArgvW keeps the real
 * arguments, including an @response file rustc passes to link.exe. */
#pragma comment(lib, "shell32.lib")

static void append(wchar_t **buf, size_t *len, size_t *cap, const wchar_t *s) {
    size_t n = wcslen(s);
    if (*len + n + 1 > *cap) {
        size_t ncap = *cap ? *cap * 2 : 4096;
        while (*len + n + 1 > ncap) {
            ncap *= 2;
        }
        wchar_t *grown = (wchar_t *)realloc(*buf, ncap * sizeof(wchar_t));
        if (!grown) {
            fwprintf(stderr, L"link-log: out of memory\n");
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

int main(void) {
    const wchar_t *log_path = _wgetenv(L"LINK_LOG");
    wchar_t *cmd = NULL;
    size_t len = 0;
    size_t cap = 0;
    int argc = 0;
    int i;
    wchar_t **argv = CommandLineToArgvW(GetCommandLineW(), &argc);
    SECURITY_ATTRIBUTES sa;
    HANDLE log;
    STARTUPINFOW si;
    PROCESS_INFORMATION pi;
    DWORD code = 1;
    DWORD wrote = 0;
    const char *mark = "\r\n===== link.exe =====\r\n";

    if (!argv) {
        fprintf(stderr, "link-log: CommandLineToArgvW failed\n");
        return 2;
    }
    if (!log_path || !log_path[0]) {
        fwprintf(stderr, L"link-log: LINK_LOG is not set\n");
        LocalFree(argv);
        return 2;
    }

    append_arg(&cmd, &len, &cap, L"link.exe");
    for (i = 1; i < argc; i++) {
        append_arg(&cmd, &len, &cap, argv[i]);
    }

    ZeroMemory(&sa, sizeof sa);
    sa.nLength = sizeof sa;
    sa.bInheritHandle = TRUE;
    log = CreateFileW(log_path, FILE_APPEND_DATA | FILE_GENERIC_READ, FILE_SHARE_READ,
                      &sa, OPEN_ALWAYS, FILE_ATTRIBUTE_NORMAL, NULL);
    if (log == INVALID_HANDLE_VALUE) {
        fwprintf(stderr, L"link-log: cannot open %ls (%lu)\n", log_path, GetLastError());
        free(cmd);
        LocalFree(argv);
        return 2;
    }
    WriteFile(log, mark, (DWORD)strlen(mark), &wrote, NULL);

    ZeroMemory(&si, sizeof si);
    si.cb = sizeof si;
    si.dwFlags = STARTF_USESTDHANDLES;
    si.hStdInput = GetStdHandle(STD_INPUT_HANDLE);
    si.hStdOutput = log;
    si.hStdError = log;
    ZeroMemory(&pi, sizeof pi);

    if (!CreateProcessW(NULL, cmd, NULL, NULL, TRUE, 0, NULL, NULL, &si, &pi)) {
        fwprintf(stderr, L"link-log: CreateProcess link.exe failed (%lu)\n", GetLastError());
        CloseHandle(log);
        free(cmd);
        LocalFree(argv);
        return 2;
    }
    WaitForSingleObject(pi.hProcess, INFINITE);
    if (!GetExitCodeProcess(pi.hProcess, &code)) {
        code = 1;
    }
    CloseHandle(pi.hProcess);
    CloseHandle(pi.hThread);
    CloseHandle(log);
    free(cmd);
    LocalFree(argv);
    return (int)code;
}
