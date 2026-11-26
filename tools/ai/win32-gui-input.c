#include <windows.h>
#include <stdint.h>
#include <stdlib.h>

int wmain(int argc, wchar_t **argv)
{
    HWND window = FindWindowW(NULL, L"NeLisp (Win32)");
    int i;
    if (!window || argc < 2)
        return 2;
    for (i = 1; i < argc; ++i) {
        wchar_t *end = NULL;
        unsigned long scalar = wcstoul(argv[i], &end, 16);
        if (!end || *end || scalar > 0x10ffff ||
            (scalar >= 0xd800 && scalar <= 0xdfff))
            return 3;
        if (scalar <= 0xffff) {
            if (!PostMessageW(window, WM_CHAR, (WPARAM)scalar, 1))
                return 4;
        } else {
            scalar -= 0x10000;
            if (!PostMessageW(window, WM_CHAR,
                              (WPARAM)(0xd800 + (scalar >> 10)), 1) ||
                !PostMessageW(window, WM_CHAR,
                              (WPARAM)(0xdc00 + (scalar & 0x3ff)), 1))
                return 5;
        }
    }
    return 0;
}
