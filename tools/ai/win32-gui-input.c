#include <windows.h>
#include <stdint.h>
#include <stdlib.h>
#include <wchar.h>
#include <stdio.h>

static int send_clipboard_sequence(HWND window, const wchar_t *name)
{
    if (!SetForegroundWindow(window)) return 20;
    Sleep(100);
    if (wcscmp(name, L"--clipboard-prepare-copy") == 0) {
        return PostMessageW(window, WM_SYSCHAR, L'x', (LPARAM)0x20000001) ? 0 : 23;
    } else if (wcscmp(name, L"--clipboard-copy") == 0) {
        if (!PostMessageW(window, WM_CHAR, 0x18, 1)) return 23;
        Sleep(100);
        if (!PostMessageW(window, WM_CHAR, L'h', 1)) return 23;
        Sleep(100);
        return PostMessageW(window, WM_SYSCHAR, L'w', (LPARAM)0x20000001) ? 0 : 23;
    } else if (wcscmp(name, L"--clipboard-yank") == 0) {
        return PostMessageW(window, WM_CHAR, 0x19, 1) ? 0 : 23;
    } else if (wcscmp(name, L"--clipboard-save") == 0 ||
               wcscmp(name, L"--clipboard-quit") == 0) {
        WPARAM final_char = wcscmp(name, L"--clipboard-save") == 0 ? 0x13 : 0x03;
        if (!PostMessageW(window, WM_CHAR, 0x18, 1)) return 23;
        Sleep(100);
        return PostMessageW(window, WM_CHAR, final_char, 1) ? 0 : 23;
    } else {
        return 21;
    }
}

int wmain(int argc, wchar_t **argv)
{
    HWND window = FindWindowW(NULL, L"NeLisp (Win32)");
    int i;
    if (!window || argc < 2)
        return 2;
    if (argc == 2 && wcsncmp(argv[1], L"--clipboard-", 12) == 0)
        return send_clipboard_sequence(window, argv[1]);
    if (argc == 4 && wcscmp(argv[1], L"--resize") == 0) {
        RECT bounds;
        RECT client;
        DWORD style;
        DWORD extended_style;
        wchar_t *width_end = NULL;
        wchar_t *height_end = NULL;
        unsigned long width = wcstoul(argv[2], &width_end, 10);
        unsigned long height = wcstoul(argv[3], &height_end, 10);
        if (!width_end || *width_end || !height_end || *height_end ||
            width < 320 || width > 4096 || height < 240 || height > 4096 ||
            !GetWindowRect(window, &bounds))
            return 6;
        style = (DWORD)GetWindowLongPtrW(window, GWL_STYLE);
        extended_style = (DWORD)GetWindowLongPtrW(window, GWL_EXSTYLE);
        SetRect(&client, 0, 0, (LONG)width, (LONG)height);
        if (!AdjustWindowRectEx(&client, style, GetMenu(window) != NULL,
                                extended_style) ||
            !SetWindowPos(window, NULL, bounds.left, bounds.top,
                          client.right - client.left,
                          client.bottom - client.top,
                          SWP_NOZORDER | SWP_NOACTIVATE) ||
            !GetClientRect(window, &client) ||
            client.right - client.left != (LONG)width ||
            client.bottom - client.top != (LONG)height)
            return 7;
        return 0;
    }
    if (argc == 2 && wcscmp(argv[1], L"--dpi") == 0) {
        HDC dc = GetDC(window);
        int xdpi, ydpi;
        if (!dc) return 11;
        xdpi = GetDeviceCaps(dc, LOGPIXELSX);
        ydpi = GetDeviceCaps(dc, LOGPIXELSY);
        ReleaseDC(window, dc);
        wprintf(L"%d %d\n", xdpi, ydpi);
        return xdpi > 0 && ydpi > 0 ? 0 : 12;
    }
    if (argc == 2 && wcscmp(argv[1], L"--redraw") == 0) {
        return RedrawWindow(window, NULL, NULL,
                            RDW_INVALIDATE | RDW_UPDATENOW | RDW_ALLCHILDREN)
                   ? 0 : 13;
    }
    if (argc == 4 && wcscmp(argv[1], L"--click-client") == 0) {
        RECT client;
        POINT point;
        INPUT input[2];
        wchar_t *x_end = NULL;
        wchar_t *y_end = NULL;
        long x = wcstol(argv[2], &x_end, 10);
        long y = wcstol(argv[3], &y_end, 10);
        if (!x_end || *x_end || !y_end || *y_end ||
            !GetClientRect(window, &client) || x < 0 || y < 0 ||
            x >= client.right || y >= client.bottom)
            return 8;
        point.x = (LONG)x;
        point.y = (LONG)y;
        if (!ClientToScreen(window, &point) || !SetCursorPos(point.x, point.y))
            return 9;
        ZeroMemory(input, sizeof(input));
        input[0].type = INPUT_MOUSE;
        input[0].mi.dwFlags = MOUSEEVENTF_LEFTDOWN;
        input[1].type = INPUT_MOUSE;
        input[1].mi.dwFlags = MOUSEEVENTF_LEFTUP;
        if (SendInput(2, input, sizeof(INPUT)) != 2)
            return 10;
        return 0;
    }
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
