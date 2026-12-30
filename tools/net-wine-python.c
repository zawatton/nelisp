/* A python3.exe for wine which runs the host's python3, for the loopback
   servers of the tests that tools/net-wine-rows.sh runs.  Arguments which
   are Windows paths are passed on as host paths.  Never shipped. */
#include <windows.h>
#include <wchar.h>
#include <string.h>

typedef char *(CDECL *unix_name_fn)(LPCWSTR);

int wmain(int argc, wchar_t **argv)
{
    static wchar_t line[32768];
    unix_name_fn unix_name = (unix_name_fn)(void *)GetProcAddress(
        GetModuleHandleW(L"kernel32.dll"), "wine_get_unix_file_name");
    wcscpy(line, L"python3");
    for (int i = 1; i < argc; i++) {
        static wchar_t converted[4096];
        const wchar_t *arg = argv[i];
        if (unix_name && arg[0] && arg[1] == L':') {
            char *path = unix_name(arg);
            if (path && MultiByteToWideChar(CP_UTF8, 0, path, -1,
                                            converted, 4096))
                arg = converted;
        }
        if (wcslen(line) + wcslen(arg) + 4 >= 32768) return 2;
        wcscat(line, L" \"");
        wcscat(line, arg);
        wcscat(line, L"\"");
    }
    STARTUPINFOW si;
    PROCESS_INFORMATION pi;
    memset(&si, 0, sizeof si);
    si.cb = sizeof si;
    if (!CreateProcessW(L"Z:\\usr\\bin\\python3", line, NULL, NULL, FALSE, 0,
                        NULL, NULL, &si, &pi))
        return 127;
    return 0;
}
