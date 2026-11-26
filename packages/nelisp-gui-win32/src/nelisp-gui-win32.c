#define WINVER 0x0600
#define _WIN32_WINNT 0x0600
#define UNICODE
#define _UNICODE

#include <windows.h>
#include <stdint.h>
#include <limits.h>
#include <stddef.h>

#ifndef WM_DPICHANGED
#define WM_DPICHANGED 0x02e0
#endif

#define NELISP_WIN32_CLASS L"NeLispWin32Window"
#define NELISP_WIN32_TITLE L"NeLisp (Win32)"
#define NELISP_WIN32_QUEUE_CAPACITY 16
#define NELISP_WIN32_LEFT 0x200001
#define NELISP_WIN32_RIGHT 0x200002
#define NELISP_WIN32_UP 0x200003
#define NELISP_WIN32_DOWN 0x200004
#define NELISP_WIN32_HOME 0x200005
#define NELISP_WIN32_END 0x200006
#define NELISP_WIN32_DELETE 0x200007
#define NELISP_WIN32_PAGEUP 0x200008
#define NELISP_WIN32_PAGEDOWN 0x200009
#define NELISP_WIN32_MOD_META 0x08000000
#define NELISP_WIN32_MOD_SHIFT 0x02000000
#define NELISP_WIN32_MOD_CONTROL 0x04000000

#define NELISP_WIN32_EXPORT __declspec(dllexport)
#define NELISP_WIN32_CALL __cdecl

typedef struct nelisp_win32_state {
  HWND window;
  HINSTANCE instance;
  DWORD owner_thread;
  HFONT font;
  WCHAR *text;
  int32_t text_units;
  int32_t point_char_index;
  int32_t events[NELISP_WIN32_QUEUE_CAPACITY];
  unsigned int event_head;
  unsigned int event_count;
  WCHAR pending_high_surrogate;
  BOOL pending_high_surrogate_meta;
  BOOL class_live;
  BOOL repaint_pending;
  BOOL rendering;
  BOOL closed;
} nelisp_win32_state;

static HINSTANCE nelisp_win32_module_instance;
static volatile LONG nelisp_win32_live_windows;
static BOOL nelisp_win32_class_registered;

BOOL WINAPI DllMain(HINSTANCE instance, DWORD reason, LPVOID reserved) {
  (void)reserved;
  if (reason == DLL_PROCESS_ATTACH) {
    nelisp_win32_module_instance = instance;
  }
  return TRUE;
}

static LRESULT CALLBACK nelisp_win32_window_proc(HWND window, UINT message,
                                                  WPARAM wparam, LPARAM lparam);
static void nelisp_win32_unregister_class_if_unused(void);

static void nelisp_win32_push_event(nelisp_win32_state *state, int32_t event) {
  unsigned int tail;
  if (state == NULL || event == 0 ||
      state->event_count >= NELISP_WIN32_QUEUE_CAPACITY) {
    return;
  }
  tail = (state->event_head + state->event_count) % NELISP_WIN32_QUEUE_CAPACITY;
  state->events[tail] = event;
  state->event_count++;
}

static int32_t nelisp_win32_pop_event(nelisp_win32_state *state) {
  int32_t event;
  if (state->event_count == 0) {
    return 0;
  }
  event = state->events[state->event_head];
  state->event_head = (state->event_head + 1) % NELISP_WIN32_QUEUE_CAPACITY;
  state->event_count--;
  return event;
}

static void nelisp_win32_flush_pending_surrogate(nelisp_win32_state *state) {
  if (state->pending_high_surrogate != 0) {
    state->pending_high_surrogate = 0;
    if (state->pending_high_surrogate_meta) {
      nelisp_win32_push_event(state, 27);
      state->pending_high_surrogate_meta = FALSE;
    }
    nelisp_win32_push_event(state, 0xfffd);
  }
}

static void nelisp_win32_accept_code_unit(nelisp_win32_state *state,
                                           WCHAR code_unit, BOOL meta) {
  if (code_unit == 0) {
    return;
  }
  if (code_unit >= 0xd800 && code_unit <= 0xdbff) {
    nelisp_win32_flush_pending_surrogate(state);
    state->pending_high_surrogate = code_unit;
    state->pending_high_surrogate_meta = meta;
    return;
  }
  if (code_unit >= 0xdc00 && code_unit <= 0xdfff) {
    if (state->pending_high_surrogate != 0) {
      uint32_t scalar = 0x10000u +
                        (((uint32_t)state->pending_high_surrogate - 0xd800u) << 10) +
                        ((uint32_t)code_unit - 0xdc00u);
      BOOL pending_meta = state->pending_high_surrogate_meta;
      state->pending_high_surrogate = 0;
      state->pending_high_surrogate_meta = FALSE;
      if (pending_meta) {
        nelisp_win32_push_event(state, 27);
      }
      nelisp_win32_push_event(state, (int32_t)scalar);
    } else {
      if (meta) {
        nelisp_win32_push_event(state, 27);
      }
      nelisp_win32_push_event(state, 0xfffd);
    }
    return;
  }
  nelisp_win32_flush_pending_surrogate(state);
  if (meta) {
    nelisp_win32_push_event(state, 27);
  }
  nelisp_win32_push_event(state, (int32_t)code_unit);
}

static void nelisp_win32_accept_scalar(nelisp_win32_state *state,
                                        uint32_t scalar) {
  nelisp_win32_flush_pending_surrogate(state);
  if (scalar == 0) {
    return;
  }
  if (scalar > 0x10ffffu || (scalar >= 0xd800u && scalar <= 0xdfffu)) {
    scalar = 0xfffdu;
  }
  nelisp_win32_push_event(state, (int32_t)scalar);
}

static int32_t nelisp_win32_key_event(WPARAM key) {
  switch (key) {
  case VK_LEFT:
    return NELISP_WIN32_LEFT;
  case VK_RIGHT:
    return NELISP_WIN32_RIGHT;
  case VK_UP:
    return NELISP_WIN32_UP;
  case VK_DOWN:
    return NELISP_WIN32_DOWN;
  case VK_HOME:
    return NELISP_WIN32_HOME;
  case VK_END:
    return NELISP_WIN32_END;
  case VK_DELETE:
    return NELISP_WIN32_DELETE;
  case VK_PRIOR:
    return NELISP_WIN32_PAGEUP;
  case VK_NEXT:
    return NELISP_WIN32_PAGEDOWN;
  default:
    return 0;
  }
}

static BOOL nelisp_win32_altgr_active(void) {
  return (GetAsyncKeyState(VK_RMENU) & 0x8000) != 0 &&
         (GetAsyncKeyState(VK_CONTROL) & 0x8000) != 0;
}

static BOOL nelisp_win32_character_key(WPARAM key) {
  return (key >= '0' && key <= '9') || (key >= 'A' && key <= 'Z') ||
         (key >= VK_NUMPAD0 && key <= VK_NUMPAD9) ||
         (key >= VK_OEM_1 && key <= VK_OEM_102);
}

static int32_t nelisp_win32_keyboard_modifiers(BOOL include_meta, BOOL altgr) {
  int32_t modifiers = 0;
  if ((GetKeyState(VK_SHIFT) & 0x8000) != 0) {
    modifiers |= NELISP_WIN32_MOD_SHIFT;
  }
  if (!altgr && (GetKeyState(VK_CONTROL) & 0x8000) != 0) {
    modifiers |= NELISP_WIN32_MOD_CONTROL;
  }
  if (include_meta && (GetKeyState(VK_MENU) & 0x8000) != 0) {
    modifiers |= NELISP_WIN32_MOD_META;
  }
  return modifiers;
}

static HFONT nelisp_win32_create_font(HWND window) {
  HDC dc = GetDC(window);
  int dpi = 96;
  int height;
  HFONT font;
  if (dc != NULL) {
    int observed = GetDeviceCaps(dc, LOGPIXELSY);
    if (observed > 0) {
      dpi = observed;
    }
    ReleaseDC(window, dc);
  }
  height = -MulDiv(11, dpi, 72);
  font = CreateFontW(height, 0, 0, 0, FW_NORMAL, FALSE, FALSE, FALSE,
                     DEFAULT_CHARSET, OUT_DEFAULT_PRECIS, CLIP_DEFAULT_PRECIS,
                     CLEARTYPE_QUALITY, FIXED_PITCH | FF_MODERN, L"Consolas");
  return font;
}

static void nelisp_win32_draw_line(HDC dc, const RECT *client, int margin,
                                    int line_height, int y, const WCHAR *text,
                                    int start, int units) {
  if (units > 0 && y < client->bottom && y + line_height > client->top) {
    TextOutW(dc, margin, y, text + start, units);
  }
}

static int nelisp_win32_cursor_y(HDC dc, const WCHAR *text, int text_units,
                                  int32_t target_index, int content_width,
                                  int margin, int line_height,
                                  int average_char_width) {
  int i = 0;
  int y = margin;
  int line_units = 0;
  int line_width = 0;
  int32_t scalar_index = 0;
  BOOL previous_was_cr = FALSE;

  while (i < text_units) {
    int units = 1;
    int width = 0;
    SIZE extent;
    WCHAR current = text[i];
    if (current >= 0xd800 && current <= 0xdbff && i + 1 < text_units &&
        text[i + 1] >= 0xdc00 && text[i + 1] <= 0xdfff) {
      units = 2;
    }
    if (current == L'\r' || current == L'\n') {
      if (scalar_index == target_index) {
        return y;
      }
      if (current == L'\r' || !previous_was_cr) {
        y += line_height;
        line_units = 0;
        line_width = 0;
      }
      previous_was_cr = current == L'\r';
      scalar_index++;
      i += units;
      continue;
    }
    previous_was_cr = FALSE;
    if (GetTextExtentPoint32W(dc, text + i, units, &extent)) {
      width = extent.cx;
    } else {
      width = average_char_width;
    }
    if (line_units > 0 && line_width + width > content_width) {
      y += line_height;
      line_units = 0;
      line_width = 0;
    }
    if (scalar_index == target_index) {
      return y;
    }
    line_units += units;
    line_width += width;
    scalar_index++;
    i += units;
  }
  return y;
}

static void nelisp_win32_paint(nelisp_win32_state *state, HDC dc) {
  RECT client;
  HGDIOBJ previous_font = NULL;
  TEXTMETRICW metrics;
  int margin = 12;
  int line_height = 18;
  int line_start = 0;
  int line_units = 0;
  int line_width = 0;
  int content_width;
  int y;
  int scroll_y = 0;
  int average_char_width = 8;
  int cursor_bottom;
  int i = 0;
  int32_t scalar_index = 0;
  int32_t target_index = state->point_char_index < 0 ? 0 : state->point_char_index;
  int caret_x = margin;
  int caret_y = margin;
  BOOL caret_set = FALSE;
  BOOL previous_was_cr = FALSE;
  HBRUSH background = (HBRUSH)GetStockObject(WHITE_BRUSH);

  if (!GetClientRect(state->window, &client)) {
    return;
  }
  ZeroMemory(&metrics, sizeof(metrics));
  FillRect(dc, &client, background);
  SetBkMode(dc, TRANSPARENT);
  SetTextColor(dc, RGB(24, 24, 24));
  if (state->font != NULL) {
    previous_font = SelectObject(dc, state->font);
  }
  if (GetTextMetricsW(dc, &metrics)) {
    line_height = metrics.tmHeight + max(2, metrics.tmExternalLeading);
    if (metrics.tmAveCharWidth > 0) {
      average_char_width = metrics.tmAveCharWidth;
    }
  }
  content_width = client.right - client.left - 2 * margin;
  if (content_width < 1) {
    content_width = 1;
  }
  caret_y = nelisp_win32_cursor_y(dc, state->text, state->text_units,
                                  target_index, content_width, margin,
                                  line_height, average_char_width);
  cursor_bottom = client.bottom - margin;
  if (cursor_bottom < margin + line_height) {
    cursor_bottom = margin + line_height;
  }
  if (caret_y + line_height > cursor_bottom) {
    int overflow = caret_y + line_height - cursor_bottom;
    scroll_y = ((overflow + line_height - 1) / line_height) * line_height;
  }
  y = margin - scroll_y;

  while (i < state->text_units) {
    int units = 1;
    int width = 0;
    SIZE extent;
    WCHAR current = state->text[i];

    if (current >= 0xd800 && current <= 0xdbff && i + 1 < state->text_units &&
        state->text[i + 1] >= 0xdc00 && state->text[i + 1] <= 0xdfff) {
      units = 2;
    }
    if (current == L'\r' || current == L'\n') {
      if (!caret_set && scalar_index == target_index) {
        caret_x = margin + line_width;
        caret_y = y;
        caret_set = TRUE;
      }
      if (current == L'\r' || !previous_was_cr) {
        nelisp_win32_draw_line(dc, &client, margin, line_height, y,
                               state->text, line_start, line_units);
        y += line_height;
        line_start = i + units;
        line_units = 0;
        line_width = 0;
      } else {
        line_start = i + units;
      }
      previous_was_cr = current == L'\r';
      scalar_index++;
      i += units;
      continue;
    }
    previous_was_cr = FALSE;

    if (GetTextExtentPoint32W(dc, state->text + i, units, &extent)) {
      width = extent.cx;
    } else {
      width = average_char_width;
    }
    if (line_units > 0 && line_width + width > content_width) {
      nelisp_win32_draw_line(dc, &client, margin, line_height, y,
                             state->text, line_start, line_units);
      y += line_height;
      line_start = i;
      line_units = 0;
      line_width = 0;
    }
    if (!caret_set && scalar_index == target_index) {
      caret_x = margin + line_width;
      caret_y = y;
      caret_set = TRUE;
    }
    line_units += units;
    line_width += width;
    scalar_index++;
    i += units;
  }

  if (!caret_set && scalar_index == target_index) {
    caret_x = margin + line_width;
    caret_y = y;
    caret_set = TRUE;
  }
  if (target_index > scalar_index) {
    caret_x = margin + line_width;
    caret_y = y;
  }
  nelisp_win32_draw_line(dc, &client, margin, line_height, y,
                         state->text, line_start, line_units);
  if (caret_y < client.bottom - 1 && caret_y + line_height > client.top) {
    HPEN pen = (HPEN)GetStockObject(BLACK_PEN);
    HGDIOBJ previous_pen = SelectObject(dc, pen);
    int bottom = caret_y + line_height - 2;
    if (bottom >= client.bottom) {
      bottom = client.bottom - 1;
    }
    MoveToEx(dc, caret_x, caret_y + 1, NULL);
    LineTo(dc, caret_x, bottom);
    if (previous_pen != NULL) {
      SelectObject(dc, previous_pen);
    }
  }
  if (previous_font != NULL) {
    SelectObject(dc, previous_font);
  }
}

static LRESULT CALLBACK nelisp_win32_window_proc(HWND window, UINT message,
                                                  WPARAM wparam, LPARAM lparam) {
  nelisp_win32_state *state =
      (nelisp_win32_state *)GetWindowLongPtrW(window, GWLP_USERDATA);

  if (message == WM_NCCREATE) {
    CREATESTRUCTW *creation = (CREATESTRUCTW *)lparam;
    state = (nelisp_win32_state *)creation->lpCreateParams;
    SetWindowLongPtrW(window, GWLP_USERDATA, (LONG_PTR)state);
    state->window = window;
  }
  if (state == NULL) {
    return DefWindowProcW(window, message, wparam, lparam);
  }

  switch (message) {
  case WM_CREATE:
    state->font = nelisp_win32_create_font(window);
    return 0;
  case WM_SIZE:
    state->repaint_pending = TRUE;
    InvalidateRect(window, NULL, FALSE);
    return 0;
  case WM_DPICHANGED: {
    const RECT *suggested = (const RECT *)lparam;
    HFONT replacement = nelisp_win32_create_font(window);
    if (replacement != NULL) {
      if (state->font != NULL) {
        DeleteObject(state->font);
      }
      state->font = replacement;
    }
    SetWindowPos(window, NULL, suggested->left, suggested->top,
                 suggested->right - suggested->left,
                 suggested->bottom - suggested->top,
                 SWP_NOZORDER | SWP_NOACTIVATE);
    state->repaint_pending = TRUE;
    InvalidateRect(window, NULL, FALSE);
    return 0;
  }
  case WM_GETMINMAXINFO: {
    MINMAXINFO *limits = (MINMAXINFO *)lparam;
    limits->ptMinTrackSize.x = 360;
    limits->ptMinTrackSize.y = 240;
    return 0;
  }
  case WM_ERASEBKGND:
    return 1;
  case WM_PAINT: {
    PAINTSTRUCT paint;
    HDC dc = BeginPaint(window, &paint);
    if (dc != NULL) {
      nelisp_win32_paint(state, dc);
      EndPaint(window, &paint);
    }
    if (!state->rendering) {
      state->repaint_pending = TRUE;
    }
    return 0;
  }
  case WM_KEYDOWN:
  case WM_SYSKEYDOWN: {
    int32_t event = nelisp_win32_key_event(wparam);
    BOOL altgr = nelisp_win32_altgr_active();
    if (event != 0) {
      nelisp_win32_push_event(
          state, event | nelisp_win32_keyboard_modifiers(
                              message == WM_SYSKEYDOWN && !altgr, altgr));
      return 0;
    }
    if (message == WM_SYSKEYDOWN &&
        (GetKeyState(VK_MENU) & 0x8000) != 0 &&
        nelisp_win32_character_key(wparam)) {
      /* Let TranslateMessage produce WM_SYSCHAR, but keep DefWindowProc
         from consuming ordinary Alt+character as a menu mnemonic. */
      return 0;
    }
    break;
  }
  case WM_CHAR:
    nelisp_win32_accept_code_unit(state, (WCHAR)wparam, FALSE);
    return 0;
  case WM_SYSCHAR:
    if (wparam == VK_SPACE) {
      break;
    }
    nelisp_win32_accept_code_unit(state, (WCHAR)wparam,
                                  !nelisp_win32_altgr_active());
    return 0;
  case WM_UNICHAR:
    if (wparam == UNICODE_NOCHAR) {
      return TRUE;
    }
    nelisp_win32_accept_scalar(state, (uint32_t)wparam);
    return 0;
  case WM_CLOSE:
    DestroyWindow(window);
    return 0;
  case WM_DESTROY:
    state->closed = TRUE;
    state->window = NULL;
    if (state->class_live) {
      state->class_live = FALSE;
      InterlockedDecrement(&nelisp_win32_live_windows);
    }
    return 0;
  case WM_NCDESTROY:
    SetWindowLongPtrW(window, GWLP_USERDATA, 0);
    state->window = NULL;
    break;
  default:
    break;
  }
  return DefWindowProcW(window, message, wparam, lparam);
}

static BOOL nelisp_win32_register_class(HINSTANCE instance) {
  WNDCLASSEXW klass;
  ATOM atom;
  if (nelisp_win32_class_registered) {
    return TRUE;
  }
  ZeroMemory(&klass, sizeof(klass));
  klass.cbSize = sizeof(klass);
  klass.style = CS_HREDRAW | CS_VREDRAW;
  klass.lpfnWndProc = nelisp_win32_window_proc;
  klass.hInstance = instance;
  klass.hCursor = LoadCursorW(NULL, IDC_IBEAM);
  klass.hIcon = LoadIconW(NULL, IDI_APPLICATION);
  klass.hbrBackground = (HBRUSH)GetStockObject(WHITE_BRUSH);
  klass.lpszClassName = NELISP_WIN32_CLASS;
  atom = RegisterClassExW(&klass);
  if (atom != 0) {
    nelisp_win32_class_registered = TRUE;
    return TRUE;
  }
  if (GetLastError() == ERROR_CLASS_ALREADY_EXISTS) {
    WNDCLASSEXW existing;
    ZeroMemory(&existing, sizeof(existing));
    existing.cbSize = sizeof(existing);
    if (GetClassInfoExW(instance, NELISP_WIN32_CLASS, &existing) &&
        existing.hInstance == instance &&
        existing.lpfnWndProc == nelisp_win32_window_proc) {
      nelisp_win32_class_registered = TRUE;
      return TRUE;
    }
    SetLastError(ERROR_CLASS_ALREADY_EXISTS);
  }
  return FALSE;
}

static void nelisp_win32_unregister_class_if_unused(void) {
  if (nelisp_win32_class_registered &&
      InterlockedCompareExchange(&nelisp_win32_live_windows, 0, 0) == 0 &&
      UnregisterClassW(NELISP_WIN32_CLASS, nelisp_win32_module_instance)) {
    nelisp_win32_class_registered = FALSE;
  }
}

NELISP_WIN32_EXPORT void *NELISP_WIN32_CALL nelisp_win32_open(void) {
  nelisp_win32_state *state = (nelisp_win32_state *)HeapAlloc(
      GetProcessHeap(), HEAP_ZERO_MEMORY, sizeof(nelisp_win32_state));
  RECT bounds;
  DWORD error;

  if (state == NULL) {
    SetLastError(ERROR_NOT_ENOUGH_MEMORY);
    return NULL;
  }
  state->instance = nelisp_win32_module_instance;
  state->owner_thread = GetCurrentThreadId();
  if (state->instance == NULL || !nelisp_win32_register_class(state->instance)) {
    HeapFree(GetProcessHeap(), 0, state);
    return NULL;
  }
  bounds.left = 0;
  bounds.top = 0;
  bounds.right = 900;
  bounds.bottom = 640;
  AdjustWindowRect(&bounds, WS_OVERLAPPEDWINDOW, FALSE);
  state->window = CreateWindowExW(
      WS_EX_APPWINDOW, NELISP_WIN32_CLASS, NELISP_WIN32_TITLE,
      WS_OVERLAPPEDWINDOW, CW_USEDEFAULT, CW_USEDEFAULT,
      bounds.right - bounds.left, bounds.bottom - bounds.top,
      NULL, NULL, state->instance, state);
  if (state->window == NULL) {
    error = GetLastError();
    if (state->font != NULL) {
      DeleteObject(state->font);
    }
    nelisp_win32_unregister_class_if_unused();
    HeapFree(GetProcessHeap(), 0, state);
    SetLastError(error);
    return NULL;
  }
  state->class_live = TRUE;
  InterlockedIncrement(&nelisp_win32_live_windows);
  ShowWindow(state->window, SW_SHOW);
  UpdateWindow(state->window);
  return state;
}

NELISP_WIN32_EXPORT int32_t NELISP_WIN32_CALL nelisp_win32_poll(
    void *opaque_state, int32_t timeout_ms) {
  nelisp_win32_state *state = (nelisp_win32_state *)opaque_state;
  ULONGLONG deadline = 0;
  if (state == NULL || GetCurrentThreadId() != state->owner_thread) {
    SetLastError(ERROR_INVALID_THREAD_ID);
    return -1;
  }
  if (timeout_ms >= 0) {
    deadline = GetTickCount64() + (ULONGLONG)timeout_ms;
  }

  for (;;) {
    MSG message;
    int32_t event;
    if (state->closed) {
      nelisp_win32_unregister_class_if_unused();
      return -1;
    }
    event = nelisp_win32_pop_event(state);
    if (event != 0) {
      return event;
    }
    if (state->repaint_pending) {
      state->repaint_pending = FALSE;
      return -2;
    }
    while (PeekMessageW(&message, NULL, 0, 0, PM_REMOVE)) {
      if (message.message == WM_QUIT) {
        state->closed = TRUE;
        return -1;
      }
      TranslateMessage(&message);
      DispatchMessageW(&message);
      if (state->closed) {
        nelisp_win32_unregister_class_if_unused();
        return -1;
      }
      event = nelisp_win32_pop_event(state);
      if (event != 0) {
        return event;
      }
      if (state->repaint_pending) {
        state->repaint_pending = FALSE;
        return -2;
      }
    }
    if (timeout_ms == 0) {
      return 0;
    }
    {
      DWORD remaining;
      DWORD wait_result;
      if (timeout_ms < 0) {
        remaining = INFINITE;
      } else {
        ULONGLONG now = GetTickCount64();
        if (now >= deadline) {
          return 0;
        }
        remaining = (DWORD)(deadline - now);
      }
      wait_result = MsgWaitForMultipleObjectsEx(0, NULL, remaining,
                                                QS_ALLINPUT,
                                                MWMO_INPUTAVAILABLE);
      if (wait_result == WAIT_TIMEOUT) {
        return 0;
      }
      if (wait_result == WAIT_FAILED) {
        return -1;
      }
    }
  }
}

NELISP_WIN32_EXPORT int32_t NELISP_WIN32_CALL nelisp_win32_render(
    void *opaque_state, const char *utf8, int32_t bytes,
    int32_t point_char_index) {
  nelisp_win32_state *state = (nelisp_win32_state *)opaque_state;
  WCHAR *replacement;
  int needed;
  int converted;
  if (state == NULL || bytes < 0 || (bytes > 0 && utf8 == NULL)) {
    SetLastError(ERROR_INVALID_PARAMETER);
    return 0;
  }
  if (GetCurrentThreadId() != state->owner_thread || state->closed ||
      state->window == NULL) {
    SetLastError(ERROR_INVALID_WINDOW_HANDLE);
    return 0;
  }
  if (bytes == 0) {
    needed = 0;
  } else {
    needed = MultiByteToWideChar(CP_UTF8, MB_ERR_INVALID_CHARS, utf8,
                                 bytes, NULL, 0);
    if (needed == 0) {
      return 0;
    }
  }
  if ((size_t)needed + 1 > SIZE_MAX / sizeof(WCHAR)) {
    SetLastError(ERROR_NOT_ENOUGH_MEMORY);
    return 0;
  }
  replacement = (WCHAR *)HeapAlloc(GetProcessHeap(), 0,
                                   ((size_t)needed + 1) * sizeof(WCHAR));
  if (replacement == NULL) {
    SetLastError(ERROR_NOT_ENOUGH_MEMORY);
    return 0;
  }
  if (needed > 0) {
    converted = MultiByteToWideChar(CP_UTF8, MB_ERR_INVALID_CHARS, utf8,
                                    bytes, replacement, needed);
    if (converted != needed) {
      DWORD error = GetLastError();
      HeapFree(GetProcessHeap(), 0, replacement);
      SetLastError(error);
      return 0;
    }
  }
  replacement[needed] = L'\0';
  if (state->text != NULL) {
    HeapFree(GetProcessHeap(), 0, state->text);
  }
  state->text = replacement;
  state->text_units = needed;
  state->point_char_index = point_char_index;
  state->rendering = TRUE;
  InvalidateRect(state->window, NULL, TRUE);
  UpdateWindow(state->window);
  state->rendering = FALSE;
  return 1;
}

NELISP_WIN32_EXPORT void NELISP_WIN32_CALL nelisp_win32_close(void *opaque_state) {
  nelisp_win32_state *state = (nelisp_win32_state *)opaque_state;
  if (state == NULL) {
    return;
  }
  if (GetCurrentThreadId() == state->owner_thread && state->window != NULL) {
    DestroyWindow(state->window);
  } else if (GetCurrentThreadId() != state->owner_thread) {
    SetLastError(ERROR_INVALID_THREAD_ID);
    return;
  }
  if (state->class_live) {
    state->class_live = FALSE;
    InterlockedDecrement(&nelisp_win32_live_windows);
  }
  nelisp_win32_unregister_class_if_unused();
  if (state->font != NULL) {
    DeleteObject(state->font);
  }
  if (state->text != NULL) {
    HeapFree(GetProcessHeap(), 0, state->text);
  }
  HeapFree(GetProcessHeap(), 0, state);
}
