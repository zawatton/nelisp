#ifndef UNICODE
#define UNICODE
#endif
#ifndef _UNICODE
#define _UNICODE
#endif
#include <windows.h>
#include <stdint.h>
#include <stdio.h>
#include <string.h>
#include <wchar.h>

static const WCHAR peer_text[] = L"peer line one\r\n日本語🙂\r\npeer line three";
static const WCHAR app_text[] = L"copy line one\r\n日本語🙂\r\ncopy line three";
static const WCHAR bridge_text[] = L"bridge line one\n日本語🙂\nbridge line three";
static const WCHAR bridge_clipboard_text[] = L"bridge line one\r\n日本語🙂\r\nbridge line three";

typedef void *(__cdecl *open_fn)(void);
typedef int32_t(__cdecl *clipboard_get_fn)(void *, WCHAR *, int32_t);
typedef int32_t(__cdecl *clipboard_set_fn)(void *, const WCHAR *, int32_t);
typedef void(__cdecl *close_fn)(void *);

static int set_clipboard(const WCHAR *text) {
  HWND owner = CreateWindowExW(0, L"STATIC", L"NeLisp clipboard peer", 0,
                               0, 0, 1, 1, NULL, NULL,
                               GetModuleHandleW(NULL), NULL);
  HGLOBAL block;
  WCHAR *locked;
  size_t bytes = (wcslen(text) + 1) * sizeof(WCHAR);
  int ok = 0;
  if (owner == NULL || !OpenClipboard(owner)) goto done;
  block = GlobalAlloc(GMEM_MOVEABLE | GMEM_ZEROINIT, bytes);
  if (block == NULL) goto close_clipboard;
  locked = (WCHAR *)GlobalLock(block);
  if (locked == NULL) {
    GlobalFree(block);
    goto close_clipboard;
  }
  memcpy(locked, text, bytes);
  GlobalUnlock(block);
  if (!EmptyClipboard()) {
    GlobalFree(block);
    goto close_clipboard;
  }
  if (SetClipboardData(CF_UNICODETEXT, block) != NULL) {
    ok = 1;
  } else {
    GlobalFree(block);
  }
close_clipboard:
  CloseClipboard();
done:
  if (owner != NULL) DestroyWindow(owner);
  return ok;
}

static int check_clipboard(const WCHAR *expected) {
  HANDLE data;
  const WCHAR *text;
  size_t units;
  int ok = 0;
  if (!OpenClipboard(NULL)) return 0;
  data = GetClipboardData(CF_UNICODETEXT);
  if (data == NULL) goto done;
  text = (const WCHAR *)GlobalLock(data);
  if (text == NULL) goto done;
  units = wcslen(expected);
  ok = GlobalSize(data) >= (units + 1) * sizeof(WCHAR) &&
       wmemcmp(text, expected, units + 1) == 0;
  GlobalUnlock(data);
done:
  CloseClipboard();
  return ok;
}

static int dump_clipboard(void) {
  HANDLE data;
  const WCHAR *text;
  if (!OpenClipboard(NULL)) return 0;
  data = GetClipboardData(CF_UNICODETEXT);
  if (data == NULL) {
    CloseClipboard();
    return 0;
  }
  text = (const WCHAR *)GlobalLock(data);
  if (text == NULL) {
    CloseClipboard();
    return 0;
  }
  wprintf(L"CLIPBOARD_DUMP|%ls|\n", text);
  GlobalUnlock(data);
  CloseClipboard();
  return 1;
}

static int clear_clipboard(void) {
  int ok = 0;
  if (!OpenClipboard(NULL)) return 0;
  ok = EmptyClipboard() != 0;
  CloseClipboard();
  return ok;
}

static int bridge_failure_probe(const WCHAR *dll_path) {
  HMODULE dll = LoadLibraryW(dll_path);
  open_fn open_bridge;
  close_fn close_bridge;
  clipboard_get_fn get_clipboard;
  FARPROC procedure;
  void *state;
  int ok = 0;
  if (dll == NULL) return 20;
  procedure = GetProcAddress(dll, "nelisp_win32_open");
  memcpy(&open_bridge, &procedure, sizeof(open_bridge));
  procedure = GetProcAddress(dll, "nelisp_win32_close");
  memcpy(&close_bridge, &procedure, sizeof(close_bridge));
  procedure = GetProcAddress(dll, "nelisp_win32_clipboard_get");
  memcpy(&get_clipboard, &procedure, sizeof(get_clipboard));
  if (open_bridge == NULL || close_bridge == NULL || get_clipboard == NULL) {
    FreeLibrary(dll);
    return 21;
  }
  state = open_bridge();
  if (state == NULL) {
    FreeLibrary(dll);
    return 22;
  }
  if (!clear_clipboard() || get_clipboard(state, NULL, 0) != -1) goto done;
  wprintf(L"CLIPBOARD_EMPTY_READ_NEGATIVE_PASS\n");
  if (!set_clipboard(peer_text) || !OpenClipboard(NULL)) goto done;
  if (get_clipboard(state, NULL, 0) != -1) {
    CloseClipboard();
    goto done;
  }
  CloseClipboard();
  wprintf(L"CLIPBOARD_LOCKED_READ_NEGATIVE_PASS\n");
  ok = 1;
done:
  close_bridge(state);
  FreeLibrary(dll);
  return ok ? 0 : 23;
}

static int bridge_roundtrip(const WCHAR *dll_path, int publish) {
  HMODULE dll = LoadLibraryW(dll_path);
  open_fn open_bridge;
  close_fn close_bridge;
  clipboard_get_fn get_clipboard;
  clipboard_set_fn set_bridge_clipboard;
  FARPROC procedure;
  void *state;
  int ok = 0;
  if (dll == NULL) return 10;
  procedure = GetProcAddress(dll, "nelisp_win32_open");
  memcpy(&open_bridge, &procedure, sizeof(open_bridge));
  procedure = GetProcAddress(dll, "nelisp_win32_close");
  memcpy(&close_bridge, &procedure, sizeof(close_bridge));
  procedure = GetProcAddress(dll, "nelisp_win32_clipboard_get");
  memcpy(&get_clipboard, &procedure, sizeof(get_clipboard));
  procedure = GetProcAddress(dll, "nelisp_win32_clipboard_set");
  memcpy(&set_bridge_clipboard, &procedure, sizeof(set_bridge_clipboard));
  if (open_bridge == NULL || close_bridge == NULL || get_clipboard == NULL ||
      set_bridge_clipboard == NULL) {
    FreeLibrary(dll);
    return 11;
  }
  state = open_bridge();
  if (state == NULL) {
    FreeLibrary(dll);
    return 12;
  }
  if (publish) {
    ok = set_bridge_clipboard(state, bridge_text, (int32_t)wcslen(bridge_text)) == 1;
  } else {
    int32_t count = get_clipboard(state, NULL, 0);
    WCHAR *text = count >= 0 ? (WCHAR *)HeapAlloc(GetProcessHeap(), 0,
                                                  ((SIZE_T)count + 1) * sizeof(WCHAR))
                             : NULL;
    if (text != NULL && get_clipboard(state, text, count + 1) == count) {
      ok = wmemcmp(text, peer_text, (size_t)count + 1) == 0;
    }
    if (text != NULL) HeapFree(GetProcessHeap(), 0, text);
  }
  close_bridge(state);
  FreeLibrary(dll);
  return ok ? 0 : 13;
}

int wmain(int argc, WCHAR **argv) {
  if (argc == 2 && wcscmp(argv[1], L"--set-peer") == 0) {
    if (!set_clipboard(peer_text)) return 2;
    wprintf(L"CLIPBOARD_PEER_SET_PASS\n");
    return 0;
  }
  if (argc == 2 && wcscmp(argv[1], L"--check-bridge") == 0) {
    if (!check_clipboard(bridge_clipboard_text)) return 3;
    wprintf(L"CLIPBOARD_PEER_CHECK_BRIDGE_PASS\n");
    return 0;
  }
  if (argc == 2 && wcscmp(argv[1], L"--check-peer") == 0) {
    if (!check_clipboard(peer_text)) return 4;
    wprintf(L"CLIPBOARD_PEER_CHECK_PEER_PASS\n");
    return 0;
  }
  if (argc == 2 && wcscmp(argv[1], L"--check-app") == 0) {
    if (!check_clipboard(app_text)) return 5;
    wprintf(L"CLIPBOARD_PEER_CHECK_APP_PASS\n");
    return 0;
  }
  if (argc == 2 && wcscmp(argv[1], L"--dump") == 0) {
    if (!dump_clipboard()) return 6;
    return 0;
  }
  if (argc == 3 && wcscmp(argv[1], L"--bridge-failure-probe") == 0) {
    return bridge_failure_probe(argv[2]);
  }
  if (argc == 3 && wcscmp(argv[1], L"--bridge-get") == 0) {
    int result = bridge_roundtrip(argv[2], 0);
    if (result == 0) wprintf(L"CLIPBOARD_BRIDGE_GET_PASS\n");
    return result;
  }
  if (argc == 3 && wcscmp(argv[1], L"--bridge-set") == 0) {
    int result = bridge_roundtrip(argv[2], 1);
    if (result == 0) wprintf(L"CLIPBOARD_BRIDGE_SET_PASS\n");
    return result;
  }
  fwprintf(stderr, L"usage: clipboard-peer --set-peer|--check-bridge|--check-peer|--bridge-get DLL|--bridge-set DLL\n");
  return 1;
}
