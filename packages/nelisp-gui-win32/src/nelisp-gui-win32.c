#define WINVER 0x0600
#define _WIN32_WINNT 0x0600
#define UNICODE
#define _UNICODE

#include <windows.h>
#include <stdint.h>
#include <limits.h>
#include <stddef.h>
#include <string.h>
#include "nelisp-gui-win32-scrollbar.h"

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
#define NELISP_WIN32_MENU_EVENT 0x40000000
#define NELISP_WIN32_TOOLBAR_EVENT 0x20000000
#define NELISP_WIN32_MENU_MAX_ID 0xffff
#define NELISP_WIN32_MENU_MAX_ENTRIES 4096
#define NELISP_WIN32_TOOLBAR_MAGIC 0x3142544e /* "NTB1" */
#define NELISP_WIN32_TOOLBAR_MAX_ITEMS 16
#define NELISP_WIN32_TOOLBAR_MAX_BYTES (64 * 1024)
#define NELISP_WIN32_TOOLBAR_MAX_ICON_SIDE 64
#define NELISP_WIN32_TOOLBAR_MAX_ICON_BYTES 512
#define NELISP_WIN32_TOOLBAR_MAX_LABEL_BYTES 256
#define NELISP_WIN32_TOOLBAR_MAX_LABEL_UNITS 128
#define NELISP_WIN32_GLYPH_MAGIC_V1 0x31474c4e /* "NLG1", stock 20-byte runs */
#define NELISP_WIN32_GLYPH_MAGIC_V2 0x32474c4e /* "NLG2", 24-byte interim runs */
#define NELISP_WIN32_GLYPH_MAGIC_V3 0x33474c4e /* "NLG3", bounded mode-line bands */
#define NELISP_WIN32_GLYPH_MAGIC_V4 0x34474c4e /* "NLG4", explicit pixel Y */
#define NELISP_WIN32_GLYPH_MAGIC_V5 0x35474c4e /* "NLG5", explicit pixel X/Y */
#define NELISP_WIN32_GLYPH_MAX_BYTES (4 * 1024 * 1024)
#define NELISP_WIN32_GLYPH_MAX_RUNS 32768
#define NELISP_WIN32_GLYPH_MAX_CELL 4096
#define NELISP_WIN32_CLIPBOARD_MAX_UNITS (2 * 1024 * 1024)
#define NELISP_WIN32_SCROLL_MAGIC 0x3153424e /* NBS1 */
#define NELISP_WIN32_SCROLL_MAX 128
#define NELISP_WIN32_SCROLL_QUEUE 32
#define NELISP_WIN32_SCROLL_EVENT (-3)
#define NELISP_WIN32_MOUSE_EVENT (-4)
#define NELISP_WIN32_MOUSE_PRESS 1
#define NELISP_WIN32_MOUSE_RELEASE 2
#define NELISP_WIN32_MOUSE_CANCEL 3
#define NELISP_WIN32_MOUSE_QUEUE 16

typedef BOOL (WINAPI *nelisp_set_process_dpi_context_fn)(HANDLE);
typedef HANDLE (WINAPI *nelisp_set_thread_dpi_context_fn)(HANDLE);
typedef UINT (WINAPI *nelisp_get_dpi_for_system_fn)(void);
typedef UINT (WINAPI *nelisp_get_dpi_for_window_fn)(HWND);
typedef int (WINAPI *nelisp_get_system_metrics_for_dpi_fn)(int, UINT);

static UINT nelisp_win32_system_dpi = 96;
static UINT nelisp_win32_current_dpi = 96;

static UINT nelisp_win32_scale(int value, UINT dpi) {
  if (dpi == 0) dpi = 96;
  return (UINT)MulDiv(value, (int)dpi, 96);
}

static int nelisp_win32_metric_for_dpi(int index, UINT dpi) {
  HMODULE user32 = GetModuleHandleW(L"user32.dll");
  nelisp_get_system_metrics_for_dpi_fn for_dpi = NULL;
  if (user32 != NULL) {
    FARPROC proc = GetProcAddress(user32, "GetSystemMetricsForDpi");
    CopyMemory(&for_dpi, &proc, sizeof(for_dpi));
  }
  int metric;
  if (for_dpi != NULL) return for_dpi(index, dpi);
  metric = GetSystemMetrics(index);
  return MulDiv(metric, (int)dpi,
                (int)(nelisp_win32_system_dpi ? nelisp_win32_system_dpi : 96));
}

static UINT nelisp_win32_dpi_for_window(HWND window) {
  HMODULE user32 = GetModuleHandleW(L"user32.dll");
  nelisp_get_dpi_for_window_fn get_dpi = NULL;
  if (user32 != NULL) {
    FARPROC proc = GetProcAddress(user32, "GetDpiForWindow");
    CopyMemory(&get_dpi, &proc, sizeof(get_dpi));
  }
  UINT dpi = get_dpi != NULL ? get_dpi(window) : 0;
  return dpi != 0 ? dpi : (nelisp_win32_current_dpi ? nelisp_win32_current_dpi : 96);
}

static void nelisp_win32_enable_dpi_awareness(void) {
  static BOOL attempted;
  HMODULE user32;
  nelisp_set_process_dpi_context_fn set_process;
  nelisp_set_thread_dpi_context_fn set_thread;
  nelisp_get_dpi_for_system_fn get_system_dpi;
  if (attempted) return;
  attempted = TRUE;
  user32 = GetModuleHandleW(L"user32.dll");
  if (user32 == NULL) return;
  {
    FARPROC proc = GetProcAddress(user32, "SetProcessDpiAwarenessContext");
    CopyMemory(&set_process, &proc, sizeof(set_process));
  }
  if (set_process != NULL && set_process((HANDLE)(LONG_PTR)-4)) {
    goto awareness_set;
  }
  {
    FARPROC proc = GetProcAddress(user32, "SetThreadDpiAwarenessContext");
    CopyMemory(&set_thread, &proc, sizeof(set_thread));
  }
  if (set_thread != NULL && set_thread((HANDLE)(LONG_PTR)-4) != NULL) {
    goto awareness_set;
  }
  if (set_process != NULL && set_process((HANDLE)(LONG_PTR)-3)) {
    goto awareness_set;
  }
  {
    typedef BOOL (WINAPI *set_process_dpi_aware_fn)(void);
    set_process_dpi_aware_fn legacy = NULL;
    FARPROC proc = GetProcAddress(user32, "SetProcessDPIAware");
    CopyMemory(&legacy, &proc, sizeof(legacy));
    if (legacy != NULL) legacy();
  }
awareness_set:
  {
    FARPROC proc = GetProcAddress(user32, "GetDpiForSystem");
    CopyMemory(&get_system_dpi, &proc, sizeof(get_system_dpi));
  }
  if (get_system_dpi != NULL) {
    UINT dpi = get_system_dpi();
    if (dpi != 0) nelisp_win32_system_dpi = dpi;
  } else {
    HDC dc = GetDC(NULL);
    if (dc != NULL) {
      int dpi = GetDeviceCaps(dc, LOGPIXELSY);
      if (dpi > 0) nelisp_win32_system_dpi = (UINT)dpi;
      ReleaseDC(NULL, dc);
    }
  }
  nelisp_win32_current_dpi = nelisp_win32_system_dpi;
}

#define NELISP_WIN32_EXPORT __declspec(dllexport)
#define NELISP_WIN32_CALL __cdecl

typedef struct nelisp_win32_toolbar_item {
  uint32_t event_id;
  WCHAR label[NELISP_WIN32_TOOLBAR_MAX_LABEL_UNITS];
  int32_t label_units;
  int32_t icon_width;
  int32_t icon_height;
  int32_t left;
  int32_t width;
  BOOL enabled;
  uint8_t icon_bits[NELISP_WIN32_TOOLBAR_MAX_ICON_BYTES];
} nelisp_win32_toolbar_item;

typedef struct nelisp_win32_scrollbar {
  int32_t id;
  HWND hwnd;
  int32_t raw_minimum, raw_maximum, raw_page, raw_position;
  int32_t native_range, native_page;
} nelisp_win32_scrollbar;

typedef struct nelisp_win32_scroll_event {
  int32_t id, action, track, minimum, maximum, page, position;
} nelisp_win32_scroll_event;

typedef struct nelisp_win32_mouse_event {
  int32_t type, button, x, y, timestamp;
} nelisp_win32_mouse_event;

typedef struct nelisp_win32_state {
  HWND window;
  HMENU menu;
  HMENU menu_staging;
  unsigned int menu_staging_entries;
  HINSTANCE instance;
  DWORD owner_thread;
  HFONT font;
  HBRUSH toolbar_brush;
  WCHAR *text;
  int32_t text_units;
  struct nelisp_win32_glyph_run *glyph_runs;
  int32_t glyph_run_count;
  int32_t cursor_row;
  int32_t cursor_column;
  int32_t cursor_pixel_y;
  int32_t cursor_pixel_x;
  BOOL glyph_mode;
  int32_t point_char_index;
  int32_t events[NELISP_WIN32_QUEUE_CAPACITY];
  unsigned int event_head;
  unsigned int event_count;
  nelisp_win32_mouse_event mouse_events[NELISP_WIN32_MOUSE_QUEUE];
  unsigned int mouse_event_head, mouse_event_count;
  BOOL mouse_captured;
  WCHAR pending_high_surrogate;
  BOOL pending_high_surrogate_meta;
  BOOL class_live;
  BOOL repaint_pending;
  BOOL rendering;
  BOOL closed;
  BOOL menu_tracking;
  BOOL menu_exit_pending;
  BOOL menu_command_pending;
  ULONGLONG menu_exit_deadline;
  int32_t toolbar_height;
  int32_t toolbar_height_base;
  UINT dpi;
  int32_t toolbar_count;
  int32_t toolbar_style;
  nelisp_win32_toolbar_item toolbar_items[NELISP_WIN32_TOOLBAR_MAX_ITEMS];
  nelisp_win32_scrollbar scrollbars[NELISP_WIN32_SCROLL_MAX];
  int32_t scrollbar_count;
  nelisp_win32_scroll_event scroll_events[NELISP_WIN32_SCROLL_QUEUE];
  unsigned int scroll_event_head, scroll_event_count;
} nelisp_win32_state;

typedef struct nelisp_win32_glyph_run {
  int32_t text_start;
  int32_t text_units;
  int32_t row;
  int32_t column;
  uint32_t foreground;
  uint32_t background;
  int32_t background_width;
  int32_t pixel_y;
  int32_t pixel_x;
} nelisp_win32_glyph_run;

typedef struct nelisp_win32_glyph_wire_v2 {
  int32_t text_offset;
  int32_t text_bytes;
  int32_t row;
  int32_t column;
  uint32_t foreground;
  uint32_t background;
} nelisp_win32_glyph_wire_v2;

typedef struct nelisp_win32_glyph_wire {
  int32_t text_offset;
  int32_t text_bytes;
  int32_t row;
  int32_t column;
  uint32_t foreground;
  uint32_t background;
  int32_t background_width;
} nelisp_win32_glyph_wire;

typedef struct nelisp_win32_glyph_wire_v4 {
  int32_t text_offset;
  int32_t text_bytes;
  int32_t row;
  int32_t column;
  uint32_t foreground;
  uint32_t background;
  int32_t background_width;
  int32_t pixel_y;
} nelisp_win32_glyph_wire_v4;

typedef struct nelisp_win32_glyph_wire_v5 {
  int32_t text_offset;
  int32_t text_bytes;
  int32_t row;
  int32_t column;
  uint32_t foreground;
  uint32_t background;
  int32_t background_width;
  int32_t pixel_y;
  int32_t pixel_x;
} nelisp_win32_glyph_wire_v5;

typedef struct nelisp_win32_glyph_wire_v1 {
  int32_t text_offset;
  int32_t text_bytes;
  int32_t row;
  int32_t column;
  uint32_t foreground;
} nelisp_win32_glyph_wire_v1;

static HINSTANCE nelisp_win32_module_instance;
static volatile LONG nelisp_win32_live_windows;
static BOOL nelisp_win32_class_registered;

static size_t nelisp_win32_wide_length(const WCHAR *text, size_t limit) {
  size_t length = 0;
  if (text == NULL) {
    return limit + 1;
  }
  while (length <= limit && text[length] != L'\0') {
    length++;
  }
  return length;
}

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

static nelisp_win32_scrollbar *nelisp_win32_scrollbar_for_hwnd(
    nelisp_win32_state *state, HWND hwnd) {
  int32_t i;
  for (i = 0; i < state->scrollbar_count; ++i)
    if (state->scrollbars[i].hwnd == hwnd) return &state->scrollbars[i];
  return NULL;
}

static void nelisp_win32_push_scroll_event(nelisp_win32_state *state,
                                            const nelisp_win32_scroll_event *event) {
  unsigned int tail;
  if (event->action == SB_THUMBTRACK) {
    unsigned int i;
    for (i = 0; i < state->scroll_event_count; ++i) {
      unsigned int at = (state->scroll_event_head + i) % NELISP_WIN32_SCROLL_QUEUE;
      if (state->scroll_events[at].id == event->id &&
          state->scroll_events[at].action == SB_THUMBTRACK) {
        state->scroll_events[at] = *event;
        return;
      }
    }
  }
  if (state->scroll_event_count == NELISP_WIN32_SCROLL_QUEUE) {
    /* Keep terminal release/line/page actions by evicting the oldest track. */
    unsigned int i;
    for (i = 0; i < state->scroll_event_count; ++i) {
      unsigned int at = (state->scroll_event_head + i) % NELISP_WIN32_SCROLL_QUEUE;
      if (state->scroll_events[at].action == SB_THUMBTRACK) {
        unsigned int j;
        for (j = i; j + 1 < state->scroll_event_count; ++j) {
          unsigned int dst = (state->scroll_event_head + j) % NELISP_WIN32_SCROLL_QUEUE;
          unsigned int src = (state->scroll_event_head + j + 1) % NELISP_WIN32_SCROLL_QUEUE;
          state->scroll_events[dst] = state->scroll_events[src];
        }
        state->scroll_event_count--;
        break;
      }
    }
    if (state->scroll_event_count == NELISP_WIN32_SCROLL_QUEUE) return;
  }
  tail = (state->scroll_event_head + state->scroll_event_count) % NELISP_WIN32_SCROLL_QUEUE;
  state->scroll_events[tail] = *event;
  state->scroll_event_count++;
}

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

/* Mouse metadata and its FIFO token are published together on the window
   thread.  The shared event queue remains the single ordering authority for
   mouse and keyboard input. */
static int nelisp_win32_push_mouse_event(nelisp_win32_state *state,
                                          int32_t type, int32_t button,
                                          int32_t x, int32_t y) {
  unsigned int tail;
  nelisp_win32_mouse_event *event;
  if (state == NULL || state->event_count >= NELISP_WIN32_QUEUE_CAPACITY ||
      state->mouse_event_count >= NELISP_WIN32_MOUSE_QUEUE) return 0;
  tail = (state->mouse_event_head + state->mouse_event_count) % NELISP_WIN32_MOUSE_QUEUE;
  event = &state->mouse_events[tail];
  event->type = type;
  event->button = button;
  event->x = x;
  event->y = y;
  event->timestamp = (int32_t)GetMessageTime();
  state->mouse_event_count++;
  nelisp_win32_push_event(state, NELISP_WIN32_MOUSE_EVENT);
  return 1;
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

static HFONT nelisp_win32_create_font(UINT dpi) {
  int height;
  HFONT font;
  /* GNU Emacs' stock Win32 frame font is "Courier New-10".  Keep the
     request in points so Windows applies the active display DPI. */
  height = -MulDiv(10, dpi, 72);
  font = CreateFontW(height, 0, 0, 0, FW_NORMAL, FALSE, FALSE, FALSE,
                     DEFAULT_CHARSET, OUT_DEFAULT_PRECIS, CLIP_DEFAULT_PRECIS,
                     CLEARTYPE_QUALITY, FIXED_PITCH | FF_MODERN,
                     L"Courier New");
  return font;
}

/* Match the GNU Win32 frame cell metrics: average character width and the
   font ascent plus descent.  Keep the established fallback for unavailable
   metrics so startup and geometry remain usable. */
static void nelisp_win32_font_metrics(HDC dc, int *cell_width,
                                      int *line_height) {
  TEXTMETRICW metrics;
  ZeroMemory(&metrics, sizeof(metrics));
  if (GetTextMetricsW(dc, &metrics)) {
    int measured_height = metrics.tmAscent + metrics.tmDescent;
    if (measured_height > 0) {
      *line_height = measured_height;
    }
    if (metrics.tmAveCharWidth > 0) {
      *cell_width = metrics.tmAveCharWidth;
    }
  }
}

static void nelisp_win32_draw_line(HDC dc, const RECT *client, int margin,
                                    int line_height, int y, const WCHAR *text,
                                    int start, int units) {
  if (units > 0 && y < client->bottom && y + line_height > client->top) {
    TextOutW(dc, margin, y, text + start, units);
  }
}

static void nelisp_win32_paint_glyphs(nelisp_win32_state *state, HDC dc,
                                      const RECT *client) {
  HGDIOBJ previous_font = NULL;
  int left = 12;
  int top = 12;
  int line_height = (int)nelisp_win32_scale(18, state->dpi);
  int cell_width = 8;
  int i;
  if (state->font != NULL) {
    previous_font = SelectObject(dc, state->font);
  }
  nelisp_win32_font_metrics(dc, &cell_width, &line_height);
  for (i = 0; i < state->glyph_run_count; ++i) {
    const nelisp_win32_glyph_run *run = &state->glyph_runs[i];
    /* Shared window edges already include toolbar rows.  Keep the backend
       inset horizontal; adding toolbar pixels here would double the offset. */
    int y = run->pixel_y >= 0 ? run->pixel_y : top + run->row * line_height;
    int x = run->pixel_x >= 0 ? run->pixel_x
                              : left + run->column * cell_width;
    if (run->text_units > 0 && y < client->bottom && y + line_height > client->top) {
      RECT background;
      if (run->background_width != 0) {
        background.left = run->column * cell_width;
        background.top = y;
        background.right = run->background_width < 0
                               ? client->right
                               : background.left + run->background_width * cell_width;
        background.bottom = y + line_height;
        if (background.top < client->top) background.top = client->top;
        if (background.bottom > client->bottom) background.bottom = client->bottom;
      }
      if (run->background_width != 0 && background.right > background.left &&
          background.bottom > background.top) {
        HBRUSH brush = CreateSolidBrush(RGB((run->background >> 16) & 0xff,
                                            (run->background >> 8) & 0xff,
                                            run->background & 0xff));
        if (brush != NULL) {
          FillRect(dc, &background, brush);
          DeleteObject(brush);
        }
      }
      SetTextColor(dc, RGB((run->foreground >> 16) & 0xff,
                           (run->foreground >> 8) & 0xff,
                           run->foreground & 0xff));
      TextOutW(dc, x, y, state->text + run->text_start, run->text_units);
    }
  }
  if (state->cursor_row >= 0 && state->cursor_column >= 0) {
    int x = state->cursor_pixel_x >= 0
                ? state->cursor_pixel_x
                : left + state->cursor_column * cell_width;
    int y = state->cursor_pixel_y >= 0
                ? state->cursor_pixel_y
                : top + state->cursor_row * line_height;
    if (y < client->bottom && y + line_height > client->top) {
      HPEN pen = (HPEN)GetStockObject(BLACK_PEN);
      HGDIOBJ previous_pen = SelectObject(dc, pen);
      int bottom = y + line_height - 2;
      if (bottom >= client->bottom) {
        bottom = client->bottom - 1;
      }
      MoveToEx(dc, x, y + 1, NULL);
      LineTo(dc, x, bottom);
      if (previous_pen != NULL) {
        SelectObject(dc, previous_pen);
      }
    }
  }
  if (previous_font != NULL) {
    SelectObject(dc, previous_font);
  }
}

static int nelisp_win32_toolbar_icon_x(const nelisp_win32_state *state,
                                       const nelisp_win32_toolbar_item *item) {
  int icon_width = (int)nelisp_win32_scale(item->icon_width, state->dpi);
  if (state->toolbar_style == 2)
    return item->left + (int)nelisp_win32_scale(5, state->dpi);
  return state->toolbar_style == 0
             ? item->left + (item->width - icon_width) / 2
             : -1;
}

static int nelisp_win32_toolbar_label_x(const nelisp_win32_state *state,
                                        const nelisp_win32_toolbar_item *item) {
  if (state->toolbar_style == 0) return -1;
  return state->toolbar_style == 2 && item->icon_width > 0
             ? item->left + (int)nelisp_win32_scale(8 + item->icon_width, state->dpi)
             : item->left + (int)nelisp_win32_scale(7, state->dpi);
}

static void nelisp_win32_paint_toolbar(nelisp_win32_state *state, HDC dc,
                                       const RECT *client) {
  RECT band;
  HGDIOBJ previous_font = NULL;
  COLORREF previous_color;
  int i;
  if (state->toolbar_height <= 0) {
    return;
  }
  band.left = client->left;
  band.top = client->top;
  band.right = client->right;
  band.bottom = client->top + state->toolbar_height;
  FillRect(dc, &band, state->toolbar_brush != NULL
                           ? state->toolbar_brush
                           : GetSysColorBrush(COLOR_BTNFACE));
  if (state->font != NULL) {
    previous_font = SelectObject(dc, state->font);
  }
  previous_color = GetTextColor(dc);
  SetBkMode(dc, TRANSPARENT);
  for (i = 0; i < state->toolbar_count; ++i) {
    const nelisp_win32_toolbar_item *item = &state->toolbar_items[i];
    RECT button;
    RECT label;
    int button_height = (int)nelisp_win32_scale(
        state->toolbar_style == 0 ? 32 : 28, state->dpi);
    int top = client->top + (state->toolbar_height - button_height) / 2;
    int icon_width = (int)nelisp_win32_scale(item->icon_width, state->dpi);
    int icon_height = (int)nelisp_win32_scale(item->icon_height, state->dpi);
    int icon_x = nelisp_win32_toolbar_icon_x(state, item);
    int icon_y = top + (button_height - icon_height) / 2;
    int text_x = nelisp_win32_toolbar_label_x(state, item);
    UINT flags = DT_SINGLELINE | DT_VCENTER | DT_LEFT | DT_END_ELLIPSIS;
    button.left = item->left;
    button.top = top;
    button.right = item->left + item->width;
    button.bottom = top + button_height;
    if (state->toolbar_style != 0) DrawEdge(dc, &button, EDGE_RAISED, BF_RECT);
    if (state->toolbar_style != 1 && item->icon_width > 0 && item->icon_height > 0) {
      int row_bytes = (item->icon_width + 7) / 8;
      int y;
      for (y = 0; y < icon_height; ++y) {
        int x;
        int source_y = (int)MulDiv(y, item->icon_height, icon_height);
        for (x = 0; x < icon_width; ++x) {
          int source_x = (int)MulDiv(x, item->icon_width, icon_width);
          if ((item->icon_bits[source_y * row_bytes + source_x / 8] &
               (uint8_t)(0x80u >> (source_x % 8))) != 0) {
            SetPixelV(dc, icon_x + x, icon_y + y,
                      item->enabled ? GetSysColor(COLOR_BTNTEXT)
                                    : GetSysColor(COLOR_GRAYTEXT));
          }
        }
      }
    }
    if (state->toolbar_style == 0) continue;
    label.left = text_x;
    label.top = top;
    label.right = item->left + item->width - (int)nelisp_win32_scale(5, state->dpi);
    label.bottom = top + button_height;
    SetTextColor(dc, GetSysColor(item->enabled ? COLOR_BTNTEXT : COLOR_GRAYTEXT));
    DrawTextW(dc, item->label, item->label_units, &label, flags);
  }
  SetTextColor(dc, previous_color);
  if (previous_font != NULL) {
    SelectObject(dc, previous_font);
  }
}

static uint32_t nelisp_win32_read_u32_le(const uint8_t *bytes, size_t offset) {
  return (uint32_t)bytes[offset] | ((uint32_t)bytes[offset + 1] << 8) |
         ((uint32_t)bytes[offset + 2] << 16) |
         ((uint32_t)bytes[offset + 3] << 24);
}

static BOOL nelisp_win32_payload_range(size_t payload_bytes, uint32_t offset,
                                       uint32_t length) {
  return (size_t)offset <= payload_bytes &&
         (size_t)length <= payload_bytes - (size_t)offset;
}

static void nelisp_win32_measure_toolbar(nelisp_win32_state *state) {
  HDC dc = GetDC(state->window);
  HGDIOBJ previous_font = NULL;
  int left = (int)nelisp_win32_scale(4, state->dpi);
  int i;
  if (dc == NULL) {
    return;
  }
  if (state->font != NULL) {
    previous_font = SelectObject(dc, state->font);
  }
  for (i = 0; i < state->toolbar_count; ++i) {
    nelisp_win32_toolbar_item *item = &state->toolbar_items[i];
    SIZE extent;
    int width;
    if (state->toolbar_style == 0) {
      width = (int)nelisp_win32_scale(36, state->dpi);
    } else {
      int label_width = GetTextExtentPoint32W(dc, item->label,
                                               item->label_units, &extent)
                            ? extent.cx : 8 * item->label_units;
      int image_width = state->toolbar_style == 2 && item->icon_width > 0
                            ? (int)nelisp_win32_scale(item->icon_width + 8, state->dpi) : 0;
      width = (int)nelisp_win32_scale(16, state->dpi) + image_width + label_width;
      if (width < (int)nelisp_win32_scale(54, state->dpi))
        width = (int)nelisp_win32_scale(54, state->dpi);
    }
    item->left = left;
    item->width = width;
    left += width + (state->toolbar_style == 0 ? 0 : (int)nelisp_win32_scale(2, state->dpi));
  }
  if (previous_font != NULL) {
    SelectObject(dc, previous_font);
  }
  ReleaseDC(state->window, dc);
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
  int margin = (int)nelisp_win32_scale(12, state->dpi);
  int line_height = 18;
  int line_start = 0;
  int line_units = 0;
  int line_width = 0;
  int content_width;
  int y;
  int scroll_y = 0;
  int average_char_width = (int)nelisp_win32_scale(8, state->dpi);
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
  margin += state->toolbar_height;
  FillRect(dc, &client, background);
  SetBkMode(dc, TRANSPARENT);
  SetTextColor(dc, RGB(24, 24, 24));
  nelisp_win32_paint_toolbar(state, dc, &client);
  if (state->glyph_mode) {
    nelisp_win32_paint_glyphs(state, dc, &client);
    return;
  }
  if (state->font != NULL) {
    previous_font = SelectObject(dc, state->font);
  }
  nelisp_win32_font_metrics(dc, &average_char_width, &line_height);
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
    state->dpi = nelisp_win32_dpi_for_window(window);
    nelisp_win32_current_dpi = state->dpi;
    state->font = nelisp_win32_create_font(state->dpi);
    return 0;
  case WM_SIZE:
    state->repaint_pending = TRUE;
    InvalidateRect(window, NULL, FALSE);
    return 0;
  case WM_VSCROLL: {
    HWND control = (HWND)lparam;
    nelisp_win32_scrollbar *bar = nelisp_win32_scrollbar_for_hwnd(state, control);
    int action = LOWORD(wparam);
    if (bar != NULL) {
      SCROLLINFO info;
      nelisp_win32_scroll_event event;
      ZeroMemory(&info, sizeof(info));
      info.cbSize = sizeof(info);
      info.fMask = SIF_RANGE | SIF_PAGE | SIF_POS | SIF_TRACKPOS;
      GetScrollInfo(control, SB_CTL, &info);
      event.id = bar->id;
      event.action = action;
      event.track = (action == SB_THUMBTRACK || action == SB_THUMBPOSITION)
                    ? nelisp_win32_scrollbar_unscale_track(
                          info.nTrackPos,
                          bar->raw_maximum - bar->raw_minimum,
                          bar->raw_page, bar->native_range,
                          bar->native_page)
                    : info.nPos;
      event.minimum = info.nMin;
      event.maximum = info.nMax;
      event.page = (int32_t)info.nPage;
      event.position = info.nPos;
      if (action >= SB_LINEUP && action <= SB_ENDSCROLL) {
        nelisp_win32_push_scroll_event(state, &event);
        return 0;
      }
    }
    break;
  }
  case WM_DPICHANGED: {
    const RECT *suggested = (const RECT *)lparam;
    UINT dpi = HIWORD(wparam);
    HFONT replacement;
    if (dpi == 0) dpi = 96;
    state->dpi = dpi;
    nelisp_win32_current_dpi = dpi;
    state->toolbar_height = (int32_t)nelisp_win32_scale(
        state->toolbar_height_base, state->dpi);
    replacement = nelisp_win32_create_font(state->dpi);
    if (replacement != NULL) {
      HFONT old = state->font;
      state->font = replacement;
      if (old != NULL) DeleteObject(old);
    }
    nelisp_win32_measure_toolbar(state);
    if (suggested != NULL) {
      SetWindowPos(window, NULL, suggested->left, suggested->top,
                   suggested->right - suggested->left,
                   suggested->bottom - suggested->top,
                   SWP_NOZORDER | SWP_NOACTIVATE);
    }
    state->repaint_pending = TRUE;
    InvalidateRect(window, NULL, FALSE);
    return 0;
  }
  case WM_GETMINMAXINFO: {
    MINMAXINFO *limits = (MINMAXINFO *)lparam;
    limits->ptMinTrackSize.x = (LONG)nelisp_win32_scale(360, state->dpi);
    limits->ptMinTrackSize.y = (LONG)nelisp_win32_scale(240, state->dpi);
    return 0;
  }
  case WM_ERASEBKGND:
    return 1;
  case WM_PAINT: {
    PAINTSTRUCT paint;
    HDC dc = BeginPaint(window, &paint);
    if (dc != NULL) {
      FillRect(dc, &paint.rcPaint, (HBRUSH)GetStockObject(WHITE_BRUSH));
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
    if (message == WM_SYSKEYDOWN && wparam == VK_MENU && !altgr) {
      /* Alt is Emacs Meta, not the Win32 menu activation key.  The
         corresponding WM_SYSCHAR still enters the shared input queue. */
      return 0;
    }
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
  case WM_SYSKEYUP:
    if (wparam == VK_MENU && !nelisp_win32_altgr_active()) {
      return 0;
    }
    break;
  case WM_CHAR:
    nelisp_win32_accept_code_unit(state, (WCHAR)wparam, FALSE);
    return 0;
  case WM_LBUTTONDOWN:
    if (state->toolbar_height > 0 && (int)(short)HIWORD(lparam) >= 0 &&
        (int)(short)HIWORD(lparam) < state->toolbar_height) {
      int x = (int)(short)LOWORD(lparam);
      int i;
      SetFocus(window);
      for (i = 0; i < state->toolbar_count; ++i) {
        const nelisp_win32_toolbar_item *item = &state->toolbar_items[i];
        if (x >= item->left && x < item->left + item->width) {
          if (item->enabled) {
            nelisp_win32_push_event(
                state, NELISP_WIN32_TOOLBAR_EVENT |
                           (int32_t)item->event_id);
          }
          return 0;
        }
      }
      return 0;
    }
    if (!state->mouse_captured) {
      int x = (int)(short)LOWORD(lparam);
      int y = (int)(short)HIWORD(lparam);
      if (nelisp_win32_push_mouse_event(state, NELISP_WIN32_MOUSE_PRESS,
                                        1, x, y)) {
        state->mouse_captured = TRUE;
        SetFocus(window);
        SetCapture(window);
      }
      return 0;
    }
    break;
  case WM_LBUTTONUP:
    if (state->mouse_captured) {
      int x = (int)(short)LOWORD(lparam);
      int y = (int)(short)HIWORD(lparam);
      state->mouse_captured = FALSE;
      nelisp_win32_push_mouse_event(state, NELISP_WIN32_MOUSE_RELEASE, 1, x, y);
      if (GetCapture() == window) ReleaseCapture();
      return 0;
    }
    break;
  case WM_CAPTURECHANGED:
    if (state->mouse_captured) {
      POINT point;
      state->mouse_captured = FALSE;
      if (GetCursorPos(&point)) {
        ScreenToClient(window, &point);
        nelisp_win32_push_mouse_event(state, NELISP_WIN32_MOUSE_CANCEL, 1,
                                      point.x, point.y);
      }
      return 0;
    }
    break;
  case WM_COMMAND: {
    unsigned int command_id = LOWORD(wparam);
    if (HIWORD(wparam) == 0 && command_id > 0 && command_id <= NELISP_WIN32_MENU_MAX_ID) {
      state->menu_command_pending = TRUE;
      nelisp_win32_push_event(state,
                              NELISP_WIN32_MENU_EVENT | (int32_t)command_id);
      return 0;
    }
    break;
  }
  case WM_ENTERMENULOOP:
    state->menu_tracking = TRUE;
    state->menu_exit_pending = FALSE;
    return 0;
  case WM_EXITMENULOOP:
    state->menu_exit_pending = TRUE;
    state->menu_exit_deadline = GetTickCount64() + 100;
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
  typedef BOOL (WINAPI *adjust_window_rect_for_dpi_fn)(LPRECT, DWORD, BOOL,
                                                        DWORD, UINT);
  nelisp_win32_state *state = (nelisp_win32_state *)HeapAlloc(
      GetProcessHeap(), HEAP_ZERO_MEMORY, sizeof(nelisp_win32_state));
  RECT bounds;
  DWORD error;

  nelisp_win32_enable_dpi_awareness();
  if (state == NULL) {
    SetLastError(ERROR_NOT_ENOUGH_MEMORY);
    return NULL;
  }
  state->instance = nelisp_win32_module_instance;
  state->owner_thread = GetCurrentThreadId();
  state->dpi = nelisp_win32_current_dpi;
  state->toolbar_brush = CreateSolidBrush(RGB(191, 191, 191));
  if (state->toolbar_brush == NULL) {
    HeapFree(GetProcessHeap(), 0, state);
    SetLastError(ERROR_NOT_ENOUGH_MEMORY);
    return NULL;
  }
  if (state->instance == NULL || !nelisp_win32_register_class(state->instance)) {
    DeleteObject(state->toolbar_brush);
    HeapFree(GetProcessHeap(), 0, state);
    return NULL;
  }
  bounds.left = 0;
  bounds.top = 0;
  bounds.right = (LONG)nelisp_win32_scale(900, state->dpi);
  bounds.bottom = (LONG)nelisp_win32_scale(640, state->dpi);
  {
    HMODULE user32 = GetModuleHandleW(L"user32.dll");
    adjust_window_rect_for_dpi_fn adjust = NULL;
    if (user32 != NULL) {
      FARPROC proc = GetProcAddress(user32, "AdjustWindowRectExForDpi");
      CopyMemory(&adjust, &proc, sizeof(adjust));
    }
    if (adjust != NULL)
      adjust(&bounds, WS_OVERLAPPEDWINDOW, FALSE, 0, state->dpi);
    else
      AdjustWindowRect(&bounds, WS_OVERLAPPEDWINDOW, FALSE);
  }
  state->window = CreateWindowExW(
      WS_EX_APPWINDOW, NELISP_WIN32_CLASS, NELISP_WIN32_TITLE,
      WS_OVERLAPPEDWINDOW, CW_USEDEFAULT, CW_USEDEFAULT,
      bounds.right - bounds.left, bounds.bottom - bounds.top,
      NULL, NULL, state->instance, state);
  if (state->window == NULL) {
    error = GetLastError();
    DeleteObject(state->toolbar_brush);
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
    if (state->scroll_event_count != 0) return NELISP_WIN32_SCROLL_EVENT;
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
      if (state->scroll_event_count != 0) return NELISP_WIN32_SCROLL_EVENT;
      if (state->repaint_pending) {
        state->repaint_pending = FALSE;
        return -2;
      }
    }
    if (state->menu_exit_pending &&
        GetTickCount64() >= state->menu_exit_deadline) {
      state->menu_exit_pending = FALSE;
      state->menu_tracking = FALSE;
      state->repaint_pending = TRUE;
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

NELISP_WIN32_EXPORT int32_t NELISP_WIN32_CALL nelisp_win32_geometry(
    void *opaque_state, int32_t *geometry) {
  nelisp_win32_state *state = (nelisp_win32_state *)opaque_state;
  RECT client;
  HDC dc;
  HGDIOBJ previous_font = NULL;
  int cell_width = (int)nelisp_win32_scale(8, state->dpi);
  int line_height = (int)nelisp_win32_scale(18, state->dpi);
  if (state == NULL || geometry == NULL || GetCurrentThreadId() != state->owner_thread ||
      state->closed || state->window == NULL) {
    SetLastError(ERROR_INVALID_PARAMETER);
    return 0;
  }
  if (!GetClientRect(state->window, &client)) {
    return 0;
  }
  dc = GetDC(state->window);
  if (dc == NULL) {
    return 0;
  }
  if (state->font != NULL) {
    previous_font = SelectObject(dc, state->font);
  }
  nelisp_win32_font_metrics(dc, &cell_width, &line_height);
  if (previous_font != NULL) {
    SelectObject(dc, previous_font);
  }
  ReleaseDC(state->window, dc);
  geometry[0] = client.right - client.left;
  geometry[1] = client.bottom - client.top;
  geometry[2] = cell_width;
  geometry[3] = line_height;
  geometry[4] = state->toolbar_height;
  return (geometry[0] > 0 && geometry[1] > 0 && cell_width > 0 && line_height > 0)
             ? 1
             : 0;
}

/* NBS1: four-word header (magic,count,total,reserved), followed by ten
   signed words per bar: id,left,top,right,bottom,min,max,page,pos,flags.
   Flag bit 0 means visible; bit 1 means enabled. */
NELISP_WIN32_EXPORT int32_t NELISP_WIN32_CALL nelisp_win32_scrollbars_update(
    void *opaque_state, const int32_t *payload, int32_t payload_bytes) {
  nelisp_win32_state *state = (nelisp_win32_state *)opaque_state;
  RECT client;
  int32_t count, i, j, width;
  HWND staged_hwnd[NELISP_WIN32_SCROLL_MAX];
  int32_t staged_id[NELISP_WIN32_SCROLL_MAX], staged_count = 0;
  if (state == NULL || payload == NULL || payload_bytes < 16 ||
      GetCurrentThreadId() != state->owner_thread || state->window == NULL) {
    SetLastError(ERROR_INVALID_PARAMETER); return 0;
  }
  count = payload[1];
  if ((uint32_t)payload[0] != NELISP_WIN32_SCROLL_MAGIC || count < 0 ||
      count > NELISP_WIN32_SCROLL_MAX || payload[2] != payload_bytes ||
      payload_bytes != 16 + count * 40 || payload[3] != 0 ||
      !GetClientRect(state->window, &client)) {
    SetLastError(ERROR_INVALID_DATA); return 0;
  }
  width = nelisp_win32_metric_for_dpi(SM_CXVSCROLL, state->dpi);
  for (i = 0; i < count; ++i) {
    const int32_t *r = payload + 4 + i * 10;
    if (r[0] == 0 || r[1] < 0 || r[2] < 0 || r[3] > client.right ||
        r[4] > client.bottom || r[1] >= r[3] || r[2] >= r[4] ||
        r[3] - r[1] != width || r[5] < 0 || r[6] < r[5] ||
        r[6] > 0x3fffffff || r[7] < 1 ||
        r[7] > (r[6] - r[5] + 1) || r[8] < r[5] || r[8] > r[6] ||
        r[9] < 0 || r[9] > 3) {
      SetLastError(ERROR_INVALID_DATA); return 0;
    }
    for (j = 0; j < i; ++j)
      if (payload[4 + j * 10] == r[0]) {
        SetLastError(ERROR_INVALID_DATA); return 0;
      }
  }
  /* Stage every new HWND hidden before changing any existing control. */
  for (i = 0; i < count; ++i) {
    const int32_t *r = payload + 4 + i * 10;
    BOOL existing = FALSE;
    for (j = 0; j < state->scrollbar_count; ++j)
      if (state->scrollbars[j].id == r[0]) { existing = TRUE; break; }
    if (!existing) {
      HWND child = CreateWindowExW(0, L"SCROLLBAR", NULL,
          WS_CHILD | SBS_VERT, r[1], r[2], r[3]-r[1], r[4]-r[2],
          state->window, NULL, state->instance, NULL);
      if (child == NULL) {
        for (j = 0; j < staged_count; ++j) DestroyWindow(staged_hwnd[j]);
        SetLastError(ERROR_NOT_ENOUGH_MEMORY); return 0;
      }
      staged_id[staged_count] = r[0];
      staged_hwnd[staged_count++] = child;
    }
  }
  for (i = state->scrollbar_count - 1; i >= 0; --i) {
    BOOL found = FALSE;
    for (j = 0; j < count; ++j)
      if (payload[4 + j * 10] == state->scrollbars[i].id) { found = TRUE; break; }
    if (!found) {
      DestroyWindow(state->scrollbars[i].hwnd);
      state->scrollbars[i] = state->scrollbars[--state->scrollbar_count];
    }
  }
  for (i = 0; i < count; ++i) {
    const int32_t *r = payload + 4 + i * 10;
    nelisp_win32_scrollbar *bar = NULL;
    nelisp_win32_scrollbar_scale scale;
    SCROLLINFO si;
    for (j = 0; j < state->scrollbar_count; ++j)
      if (state->scrollbars[j].id == r[0]) { bar = &state->scrollbars[j]; break; }
    if (bar == NULL) {
      HWND staged = NULL;
      for (j = 0; j < staged_count; ++j)
        if (staged_id[j] == r[0]) { staged = staged_hwnd[j]; break; }
      if (staged == NULL || state->scrollbar_count >= NELISP_WIN32_SCROLL_MAX) {
        SetLastError(ERROR_NOT_ENOUGH_MEMORY); return 0;
      }
      bar = &state->scrollbars[state->scrollbar_count];
      bar->id = r[0];
      bar->hwnd = staged;
      state->scrollbar_count++;
    }
    if (!nelisp_win32_scrollbar_scale_range(
            r[4] - r[2], nelisp_win32_metric_for_dpi(SM_CYVSCROLL, state->dpi), r[5], r[6],
            r[7], r[8], &scale)) {
      SetLastError(ERROR_INVALID_DATA); return 0;
    }
    bar->raw_minimum = r[5];
    bar->raw_maximum = r[6];
    bar->raw_page = r[7];
    bar->raw_position = r[8];
    bar->native_range = scale.range;
    bar->native_page = scale.page;
    SetWindowPos(bar->hwnd, NULL, r[1], r[2], r[3]-r[1], r[4]-r[2],
                 SWP_NOZORDER | SWP_NOACTIVATE | ((r[9] & 1) ? SWP_SHOWWINDOW : SWP_HIDEWINDOW));
    EnableWindow(bar->hwnd, (r[9] & 2) ? TRUE : FALSE);
    ZeroMemory(&si, sizeof(si));
    si.cbSize = sizeof(si); si.fMask = SIF_RANGE | SIF_PAGE | SIF_POS;
    si.nMin = 0; si.nMax = scale.maximum;
    si.nPage = (UINT)scale.page; si.nPos = scale.position;
    SetScrollInfo(bar->hwnd, SB_CTL, &si, TRUE);
  }
  for (i = 0; i < staged_count; ++i) {
    BOOL retained = FALSE;
    for (j = 0; j < state->scrollbar_count; ++j)
      if (state->scrollbars[j].hwnd == staged_hwnd[i]) { retained = TRUE; break; }
    if (!retained) DestroyWindow(staged_hwnd[i]);
  }
  return 1;
}

NELISP_WIN32_EXPORT int32_t NELISP_WIN32_CALL nelisp_win32_scrollbar_next(
    void *opaque_state, int32_t *record, int32_t record_bytes) {
  nelisp_win32_state *state = (nelisp_win32_state *)opaque_state;
  if (!state || !record || record_bytes < 28 || !state->scroll_event_count) return 0;
  memcpy(record, &state->scroll_events[state->scroll_event_head], 28);
  state->scroll_event_head = (state->scroll_event_head + 1) % NELISP_WIN32_SCROLL_QUEUE;
  state->scroll_event_count--;
  return 1;
}

NELISP_WIN32_EXPORT int32_t NELISP_WIN32_CALL nelisp_win32_mouse_next(
    void *opaque_state, int32_t *record, int32_t record_bytes) {
  nelisp_win32_state *state = (nelisp_win32_state *)opaque_state;
  if (!state || !record || record_bytes < 20 || !state->mouse_event_count ||
      GetCurrentThreadId() != state->owner_thread) return 0;
  memcpy(record, &state->mouse_events[state->mouse_event_head], 20);
  state->mouse_event_head = (state->mouse_event_head + 1) % NELISP_WIN32_MOUSE_QUEUE;
  state->mouse_event_count--;
  return 1;
}

NELISP_WIN32_EXPORT int32_t NELISP_WIN32_CALL nelisp_win32_scrollbar_width(void) {
  return nelisp_win32_metric_for_dpi(SM_CXVSCROLL, nelisp_win32_current_dpi);
}

/* Clipboard entry points deliberately live in the Win32 bridge: this is the
   raw OS/memory boundary (GlobalAlloc + CF_UNICODETEXT), while kill-ring and
   select.el policy stays in the shared Lisp facade.  SetClipboardData takes
   ownership of the movable block only on success. */
NELISP_WIN32_EXPORT int32_t NELISP_WIN32_CALL nelisp_win32_clipboard_set(
    void *opaque_state, const WCHAR *text, int32_t text_units) {
  nelisp_win32_state *state = (nelisp_win32_state *)opaque_state;
  HGLOBAL block = NULL;
  WCHAR *destination = NULL;
  size_t output_units = 0;
  size_t i;
  size_t output = 0;
  int32_t result = 0;
  if (state == NULL || state->window == NULL || text == NULL ||
      text_units < 0 || (size_t)text_units > NELISP_WIN32_CLIPBOARD_MAX_UNITS) {
    return 0;
  }
  for (i = 0; i < (size_t)text_units; ++i) {
    if (text[i] == L'\0') return 0;
    output_units += text[i] == L'\n' && (i == 0 || text[i - 1] != L'\r') ? 2 : 1;
    if (output_units > NELISP_WIN32_CLIPBOARD_MAX_UNITS) return 0;
  }
  if (!OpenClipboard(state->window)) return 0;
  block = GlobalAlloc(GMEM_MOVEABLE | GMEM_ZEROINIT,
                      (output_units + 1) * sizeof(WCHAR));
  if (block == NULL) goto cleanup;
  destination = (WCHAR *)GlobalLock(block);
  if (destination == NULL) goto cleanup;
  for (i = 0; i < (size_t)text_units; ++i) {
    if (text[i] == L'\n' && (i == 0 || text[i - 1] != L'\r')) {
      destination[output++] = L'\r';
    }
    destination[output++] = text[i];
  }
  (void)GlobalUnlock(block);
  destination = NULL;
  if (!EmptyClipboard()) goto cleanup;
  if (SetClipboardData(CF_UNICODETEXT, block) == NULL) goto cleanup;
  block = NULL; /* clipboard owns it */
  result = 1;
cleanup:
  if (destination != NULL) (void)GlobalUnlock(block);
  if (block != NULL) (void)GlobalFree(block);
  (void)CloseClipboard();
  return result;
}

/* With BUFFER == NULL, return the current UTF-16 unit count.  A second call
   copies that many units plus the terminator and returns the same count. */
NELISP_WIN32_EXPORT int32_t NELISP_WIN32_CALL nelisp_win32_clipboard_get(
    void *opaque_state, WCHAR *buffer, int32_t capacity) {
  nelisp_win32_state *state = (nelisp_win32_state *)opaque_state;
  HANDLE data;
  SIZE_T bytes;
  const WCHAR *source;
  size_t units = 0;
  int32_t result = -1;
  if (state == NULL || state->window == NULL || capacity < 0) return -1;
  if (!OpenClipboard(state->window)) return -1;
  data = GetClipboardData(CF_UNICODETEXT);
  if (data == NULL) goto cleanup;
  bytes = GlobalSize(data);
  if (bytes < sizeof(WCHAR) || (bytes % sizeof(WCHAR)) != 0) goto cleanup;
  source = (const WCHAR *)GlobalLock(data);
  if (source == NULL) goto cleanup;
  while (units < bytes / sizeof(WCHAR) && units <= NELISP_WIN32_CLIPBOARD_MAX_UNITS &&
         source[units] != L'\0') {
    ++units;
  }
  if (units >= bytes / sizeof(WCHAR) || units > NELISP_WIN32_CLIPBOARD_MAX_UNITS) {
    (void)GlobalUnlock(data);
    goto cleanup;
  }
  if (buffer != NULL) {
    if ((size_t)capacity < units + 1) {
      result = -2;
      (void)GlobalUnlock(data);
      goto cleanup;
    }
    memcpy(buffer, source, units * sizeof(WCHAR));
    buffer[units] = L'\0';
  }
  result = (int32_t)units;
  (void)GlobalUnlock(data);
cleanup:
  (void)CloseClipboard();
  return result;
}

NELISP_WIN32_EXPORT int32_t NELISP_WIN32_CALL nelisp_win32_clipboard_owner(
    void *opaque_state) {
  nelisp_win32_state *state = (nelisp_win32_state *)opaque_state;
  return state != NULL && state->window != NULL &&
         GetClipboardOwner() == state->window;
}

NELISP_WIN32_EXPORT int32_t NELISP_WIN32_CALL nelisp_win32_clipboard_exists(
    void *opaque_state) {
  nelisp_win32_state *state = (nelisp_win32_state *)opaque_state;
  return state != NULL && state->window != NULL &&
         IsClipboardFormatAvailable(CF_UNICODETEXT);
}

NELISP_WIN32_EXPORT int32_t NELISP_WIN32_CALL nelisp_win32_toolbar_update(
    void *opaque_state, const uint8_t *payload, int32_t payload_length) {
  nelisp_win32_state *state = (nelisp_win32_state *)opaque_state;
  nelisp_win32_toolbar_item parsed[NELISP_WIN32_TOOLBAR_MAX_ITEMS];
  size_t bytes;
  size_t records_end;
  uint32_t count;
  uint32_t height;
  uint32_t total;
  uint32_t style;
  uint32_t i;
  if (state == NULL || payload == NULL || payload_length < 20 ||
      payload_length > NELISP_WIN32_TOOLBAR_MAX_BYTES ||
      GetCurrentThreadId() != state->owner_thread || state->closed) {
    SetLastError(ERROR_INVALID_PARAMETER);
    return 0;
  }
  bytes = (size_t)payload_length;
  if (nelisp_win32_read_u32_le(payload, 0) != NELISP_WIN32_TOOLBAR_MAGIC) {
    SetLastError(ERROR_INVALID_DATA);
    return 0;
  }
  count = nelisp_win32_read_u32_le(payload, 4);
  height = nelisp_win32_read_u32_le(payload, 8);
  total = nelisp_win32_read_u32_le(payload, 12);
  style = nelisp_win32_read_u32_le(payload, 16);
  if (count > NELISP_WIN32_TOOLBAR_MAX_ITEMS || total != bytes || style > 2 ||
      (count == 0 ? height != 0 : (height < 18 || height > 128))) {
    SetLastError(ERROR_INVALID_DATA);
    return 0;
  }
  records_end = 20u + (size_t)count * 32u;
  if (records_end > bytes) {
    SetLastError(ERROR_INVALID_DATA);
    return 0;
  }
  ZeroMemory(parsed, sizeof(parsed));
  for (i = 0; i < count; ++i) {
    size_t base = 20u + (size_t)i * 32u;
    uint32_t event_id = nelisp_win32_read_u32_le(payload, base);
    uint32_t enabled = nelisp_win32_read_u32_le(payload, base + 4);
    uint32_t label_offset = nelisp_win32_read_u32_le(payload, base + 8);
    uint32_t label_bytes = nelisp_win32_read_u32_le(payload, base + 12);
    uint32_t icon_width = nelisp_win32_read_u32_le(payload, base + 16);
    uint32_t icon_height = nelisp_win32_read_u32_le(payload, base + 20);
    uint32_t icon_offset = nelisp_win32_read_u32_le(payload, base + 24);
    uint32_t icon_bytes = nelisp_win32_read_u32_le(payload, base + 28);
    int label_units;
    size_t expected_icon_bytes;
    if (event_id == 0 || enabled > 1 || label_bytes == 0 ||
        label_bytes > NELISP_WIN32_TOOLBAR_MAX_LABEL_BYTES ||
        label_offset < records_end ||
        !nelisp_win32_payload_range(bytes, label_offset, label_bytes) ||
        memchr(payload + label_offset, 0, label_bytes) != NULL) {
      SetLastError(ERROR_INVALID_DATA);
      return 0;
    }
    label_units = MultiByteToWideChar(
        CP_UTF8, MB_ERR_INVALID_CHARS, (LPCCH)(payload + label_offset),
        (int)label_bytes, parsed[i].label,
        NELISP_WIN32_TOOLBAR_MAX_LABEL_UNITS - 1);
    if (label_units <= 0 ||
        label_units >= NELISP_WIN32_TOOLBAR_MAX_LABEL_UNITS) {
      SetLastError(ERROR_NO_UNICODE_TRANSLATION);
      return 0;
    }
    parsed[i].label_units = label_units;
    parsed[i].event_id = event_id;
    {
      uint32_t prior;
      for (prior = 0; prior < i; ++prior) {
        if (parsed[prior].event_id == event_id) {
          SetLastError(ERROR_INVALID_DATA);
          return 0;
        }
      }
    }
    parsed[i].enabled = enabled ? TRUE : FALSE;
    if (icon_width == 0 && icon_height == 0 && icon_bytes == 0) {
      parsed[i].icon_width = 0;
      parsed[i].icon_height = 0;
    } else {
      size_t row_bytes;
      if (icon_width == 0 || icon_height == 0 ||
          icon_width > NELISP_WIN32_TOOLBAR_MAX_ICON_SIDE ||
          icon_height > NELISP_WIN32_TOOLBAR_MAX_ICON_SIDE ||
          icon_offset < records_end) {
        SetLastError(ERROR_INVALID_DATA);
        return 0;
      }
      row_bytes = ((size_t)icon_width + 7u) / 8u;
      expected_icon_bytes = row_bytes * (size_t)icon_height;
      if (expected_icon_bytes != icon_bytes ||
          expected_icon_bytes > NELISP_WIN32_TOOLBAR_MAX_ICON_BYTES ||
          !nelisp_win32_payload_range(bytes, icon_offset, icon_bytes)) {
        SetLastError(ERROR_INVALID_DATA);
        return 0;
      }
      parsed[i].icon_width = (int32_t)icon_width;
      parsed[i].icon_height = (int32_t)icon_height;
      CopyMemory(parsed[i].icon_bits, payload + icon_offset, icon_bytes);
    }
  }
  CopyMemory(state->toolbar_items, parsed, sizeof(parsed));
  state->toolbar_count = (int32_t)count;
  state->toolbar_height_base = (int32_t)height;
  state->toolbar_height = (int32_t)nelisp_win32_scale((int)height, state->dpi);
  state->toolbar_style = (int32_t)style;
  nelisp_win32_measure_toolbar(state);
  state->repaint_pending = TRUE;
  InvalidateRect(state->window, NULL, FALSE);
  return 1;
}

NELISP_WIN32_EXPORT int32_t NELISP_WIN32_CALL nelisp_win32_toolbar_rect(
    void *opaque_state, int32_t index, int32_t *rectangle) {
  nelisp_win32_state *state = (nelisp_win32_state *)opaque_state;
  const nelisp_win32_toolbar_item *item;
  if (state == NULL || rectangle == NULL || index < 0 ||
      index >= state->toolbar_count || GetCurrentThreadId() != state->owner_thread ||
      state->closed) {
    SetLastError(ERROR_INVALID_PARAMETER);
    return 0;
  }
  item = &state->toolbar_items[index];
  rectangle[0] = item->left;
  rectangle[1] = (state->toolbar_height -
                  (state->toolbar_style == 0 ? 32 : 28)) / 2;
  rectangle[2] = item->width;
  rectangle[3] = state->toolbar_style == 0 ? 32 : 28;
  return 1;
}

NELISP_WIN32_EXPORT int32_t NELISP_WIN32_CALL nelisp_win32_toolbar_layout(
    void *opaque_state, int32_t index, int32_t *layout) {
  nelisp_win32_state *state = (nelisp_win32_state *)opaque_state;
  const nelisp_win32_toolbar_item *item;
  int button_height;
  int top;
  if (state == NULL || layout == NULL || index < 0 ||
      index >= state->toolbar_count || GetCurrentThreadId() != state->owner_thread ||
      state->closed) {
    SetLastError(ERROR_INVALID_PARAMETER);
    return 0;
  }
  item = &state->toolbar_items[index];
  button_height = (int)nelisp_win32_scale(
      state->toolbar_style == 0 ? 32 : 28, state->dpi);
  top = (state->toolbar_height - button_height) / 2;
  layout[0] = item->left;
  layout[1] = top;
  layout[2] = item->width;
  layout[3] = button_height;
  layout[4] = nelisp_win32_toolbar_icon_x(state, item);
  layout[5] = top + (button_height -
                     (int)nelisp_win32_scale(item->icon_height, state->dpi)) / 2;
  layout[6] = nelisp_win32_toolbar_label_x(state, item);
  layout[7] = (int)nelisp_win32_scale(item->icon_width, state->dpi);
  return 1;
}

NELISP_WIN32_EXPORT intptr_t NELISP_WIN32_CALL nelisp_win32_menu_begin(
    void *opaque_state) {
  nelisp_win32_state *state = (nelisp_win32_state *)opaque_state;
  HMENU menu;
  if (state == NULL || GetCurrentThreadId() != state->owner_thread ||
      state->closed || state->window == NULL) {
    SetLastError(ERROR_INVALID_PARAMETER);
    return 0;
  }
  if (state->menu_staging != NULL) {
    DestroyMenu(state->menu_staging);
    state->menu_staging = NULL;
  }
  menu = CreateMenu();
  if (menu == NULL) {
    return 0;
  }
  state->menu_staging = menu;
  state->menu_staging_entries = 0;
  return (intptr_t)menu;
}

NELISP_WIN32_EXPORT intptr_t NELISP_WIN32_CALL nelisp_win32_menu_popup(
    void *opaque_state, intptr_t parent_value, const WCHAR *label) {
  nelisp_win32_state *state = (nelisp_win32_state *)opaque_state;
  HMENU parent = (HMENU)parent_value;
  HMENU submenu;
  size_t label_units;
  if (state == NULL || GetCurrentThreadId() != state->owner_thread ||
      state->closed || state->menu_staging == NULL || !IsMenu(parent) ||
      state->menu_staging_entries >= NELISP_WIN32_MENU_MAX_ENTRIES ||
      label == NULL) {
    SetLastError(ERROR_INVALID_PARAMETER);
    return 0;
  }
  label_units = nelisp_win32_wide_length(label, 256);
  if (label_units == 0 || label_units > 256) {
    SetLastError(ERROR_INVALID_NAME);
    return 0;
  }
  submenu = CreatePopupMenu();
  if (submenu == NULL) {
    return 0;
  }
  if (!AppendMenuW(parent, MF_POPUP | MF_STRING, (UINT_PTR)submenu, label)) {
    DWORD error = GetLastError();
    DestroyMenu(submenu);
    SetLastError(error);
    return 0;
  }
  state->menu_staging_entries++;
  return (intptr_t)submenu;
}

NELISP_WIN32_EXPORT int32_t NELISP_WIN32_CALL nelisp_win32_menu_item(
    void *opaque_state, intptr_t parent_value, int32_t command_id,
    const WCHAR *label) {
  nelisp_win32_state *state = (nelisp_win32_state *)opaque_state;
  HMENU parent = (HMENU)parent_value;
  size_t label_units;
  if (state == NULL || GetCurrentThreadId() != state->owner_thread ||
      state->closed || state->menu_staging == NULL || !IsMenu(parent) ||
      command_id <= 0 || command_id > NELISP_WIN32_MENU_MAX_ID || label == NULL) {
    SetLastError(ERROR_INVALID_PARAMETER);
    return 0;
  }
  if (state->menu_staging_entries >= NELISP_WIN32_MENU_MAX_ENTRIES) {
    SetLastError(ERROR_TOO_MANY_CMDS);
    return 0;
  }
  label_units = nelisp_win32_wide_length(label, 256);
  if (label_units == 0 || label_units > 256) {
    SetLastError(ERROR_INVALID_NAME);
    return 0;
  }
  if (!AppendMenuW(parent, MF_STRING, (UINT_PTR)command_id, label)) {
    return 0;
  }
  state->menu_staging_entries++;
  return 1;
}

NELISP_WIN32_EXPORT int32_t NELISP_WIN32_CALL nelisp_win32_menu_install(
    void *opaque_state, intptr_t menu_value) {
  nelisp_win32_state *state = (nelisp_win32_state *)opaque_state;
  HMENU menu = (HMENU)menu_value;
  HMENU previous;
  if (state == NULL || GetCurrentThreadId() != state->owner_thread ||
      state->closed || state->window == NULL ||
      (menu != NULL && (menu != state->menu_staging || !IsMenu(menu)))) {
    SetLastError(ERROR_INVALID_PARAMETER);
    return 0;
  }
  previous = state->menu;
  if (!SetMenu(state->window, menu)) {
    return 0;
  }
  state->menu = menu;
  state->menu_staging = NULL;
  state->menu_staging_entries = 0;
  if (previous != NULL && previous != menu) {
    DestroyMenu(previous);
  }
  DrawMenuBar(state->window);
  state->repaint_pending = TRUE;
  return 1;
}

NELISP_WIN32_EXPORT int32_t NELISP_WIN32_CALL nelisp_win32_menu_abort(
    void *opaque_state, intptr_t menu_value) {
  nelisp_win32_state *state = (nelisp_win32_state *)opaque_state;
  HMENU menu = (HMENU)menu_value;
  if (state == NULL || GetCurrentThreadId() != state->owner_thread ||
      menu == NULL || menu != state->menu_staging) {
    SetLastError(ERROR_INVALID_PARAMETER);
    return 0;
  }
  state->menu_staging = NULL;
  return DestroyMenu(menu) ? 1 : 0;
}

NELISP_WIN32_EXPORT int32_t NELISP_WIN32_CALL nelisp_win32_menu_busy(
    void *opaque_state) {
  nelisp_win32_state *state = (nelisp_win32_state *)opaque_state;
  if (state == NULL || GetCurrentThreadId() != state->owner_thread || state->closed) {
    SetLastError(ERROR_INVALID_PARAMETER);
    return -1;
  }
  return (state->menu_tracking || state->menu_exit_pending ||
          state->menu_command_pending) ? 1 : 0;
}

NELISP_WIN32_EXPORT int32_t NELISP_WIN32_CALL nelisp_win32_menu_ack(
    void *opaque_state) {
  nelisp_win32_state *state = (nelisp_win32_state *)opaque_state;
  if (state == NULL || GetCurrentThreadId() != state->owner_thread || state->closed) {
    SetLastError(ERROR_INVALID_PARAMETER);
    return 0;
  }
  state->menu_command_pending = FALSE;
  if (state->menu_exit_pending) {
    state->menu_exit_pending = FALSE;
    state->menu_tracking = FALSE;
    state->repaint_pending = TRUE;
  }
  return 1;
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
  state->glyph_mode = FALSE;
  if (state->glyph_runs != NULL) {
    HeapFree(GetProcessHeap(), 0, state->glyph_runs);
    state->glyph_runs = NULL;
    state->glyph_run_count = 0;
  }
  state->point_char_index = point_char_index;
  state->rendering = TRUE;
  InvalidateRect(state->window, NULL, TRUE);
  UpdateWindow(state->window);
  state->rendering = FALSE;
  return 1;
}

NELISP_WIN32_EXPORT int32_t NELISP_WIN32_CALL nelisp_win32_render_glyphs(
    void *opaque_state, const uint8_t *payload, int32_t payload_bytes) {
  nelisp_win32_state *state = (nelisp_win32_state *)opaque_state;
  const uint32_t *header;
  const nelisp_win32_glyph_wire *wire;
  const nelisp_win32_glyph_wire_v5 *wire_v5;
  const nelisp_win32_glyph_wire_v4 *wire_v4;
  const nelisp_win32_glyph_wire_v2 *wire_v2;
  const nelisp_win32_glyph_wire_v1 *wire_v1;
  const uint8_t *utf8;
  WCHAR *replacement = NULL;
  nelisp_win32_glyph_run *runs = NULL;
  int32_t bytes;
  int32_t count;
  int32_t cursor_row;
  int32_t cursor_column;
  int32_t cursor_pixel_y;
  int32_t cursor_pixel_x;
  size_t header_bytes = 5 * sizeof(uint32_t);
  size_t run_bytes;
  size_t total;
  int32_t units = 0;
  int32_t i;
  int wire_version;
  if (state == NULL || payload == NULL || payload_bytes < (int32_t)header_bytes ||
      (uint32_t *)payload == NULL) {
    SetLastError(ERROR_INVALID_PARAMETER);
    return 0;
  }
  if (GetCurrentThreadId() != state->owner_thread || state->closed ||
      state->window == NULL) {
    SetLastError(ERROR_INVALID_WINDOW_HANDLE);
    return 0;
  }
  header = (const uint32_t *)payload;
  wire_version = header[0] == NELISP_WIN32_GLYPH_MAGIC_V1 ? 1
                 : header[0] == NELISP_WIN32_GLYPH_MAGIC_V2 ? 2
                 : header[0] == NELISP_WIN32_GLYPH_MAGIC_V3 ? 3
                 : header[0] == NELISP_WIN32_GLYPH_MAGIC_V4 ? 4
                 : header[0] == NELISP_WIN32_GLYPH_MAGIC_V5 ? 5 : 0;
  if (wire_version == 5) {
    header_bytes += 2 * sizeof(uint32_t);
  } else if (wire_version == 4) {
    header_bytes += sizeof(uint32_t);
  }
  if (wire_version == 0 ||
      payload_bytes < (int32_t)header_bytes ||
      header[1] > NELISP_WIN32_GLYPH_MAX_RUNS ||
      header[4] > NELISP_WIN32_GLYPH_MAX_BYTES) {
    SetLastError(ERROR_INVALID_DATA);
    return 0;
  }
  count = (int32_t)header[1];
  cursor_row = (int32_t)header[2];
  cursor_column = (int32_t)header[3];
  cursor_pixel_y = wire_version >= 4 ? (int32_t)header[5] : -1;
  cursor_pixel_x = wire_version == 5 ? (int32_t)header[6] : -1;
  bytes = (int32_t)header[4];
  if (((cursor_row < 0 || cursor_column < 0) &&
       !(cursor_row == -1 && cursor_column == -1)) ||
      cursor_row > NELISP_WIN32_GLYPH_MAX_CELL ||
      cursor_column > NELISP_WIN32_GLYPH_MAX_CELL ||
      cursor_pixel_y < -1 || cursor_pixel_y > 32768 ||
      cursor_pixel_x < -1 || cursor_pixel_x > 32768 ||
      (wire_version >= 4 && cursor_row >= 0 && cursor_pixel_y < 0) ||
      (wire_version == 5 && cursor_row >= 0 && cursor_pixel_x < 0)) {
    SetLastError(ERROR_INVALID_DATA);
    return 0;
  }
  run_bytes = (size_t)count * (wire_version == 1 ? sizeof(*wire_v1)
                               : wire_version == 2 ? sizeof(*wire_v2)
                               : wire_version == 5 ? sizeof(*wire_v5)
                               : wire_version == 4 ? sizeof(*wire_v4)
                                                  : sizeof(*wire));
  total = header_bytes + run_bytes + (size_t)bytes;
  if (total != (size_t)payload_bytes) {
    SetLastError(ERROR_INVALID_DATA);
    return 0;
  }
  wire = wire_version == 3
             ? (const nelisp_win32_glyph_wire *)(payload + header_bytes)
             : NULL;
  wire_v5 = wire_version == 5
                ? (const nelisp_win32_glyph_wire_v5 *)(payload + header_bytes)
                : NULL;
  wire_v4 = wire_version == 4
                ? (const nelisp_win32_glyph_wire_v4 *)(payload + header_bytes)
                : NULL;
  wire_v2 = wire_version == 2
                ? (const nelisp_win32_glyph_wire_v2 *)(payload + header_bytes)
                : NULL;
  wire_v1 = wire_version == 1
                ? (const nelisp_win32_glyph_wire_v1 *)(payload + header_bytes)
                : NULL;
  utf8 = payload + header_bytes + run_bytes;
  replacement = (WCHAR *)HeapAlloc(GetProcessHeap(), 0,
                                    ((size_t)bytes + 1) * sizeof(WCHAR));
  if (replacement == NULL) {
    SetLastError(ERROR_NOT_ENOUGH_MEMORY);
    return 0;
  }
  runs = (nelisp_win32_glyph_run *)HeapAlloc(
      GetProcessHeap(), HEAP_ZERO_MEMORY, (size_t)count * sizeof(*runs));
  if (count > 0 && runs == NULL) {
    HeapFree(GetProcessHeap(), 0, replacement);
    SetLastError(ERROR_NOT_ENOUGH_MEMORY);
    return 0;
  }
  for (i = 0; i < count; ++i) {
    int32_t text_offset = wire_version == 1 ? wire_v1[i].text_offset
                          : wire_version == 2 ? wire_v2[i].text_offset
                          : wire_version == 5 ? wire_v5[i].text_offset
                          : wire_version == 4 ? wire_v4[i].text_offset
                                              : wire[i].text_offset;
    int32_t text_bytes = wire_version == 1 ? wire_v1[i].text_bytes
                         : wire_version == 2 ? wire_v2[i].text_bytes
                         : wire_version == 5 ? wire_v5[i].text_bytes
                          : wire_version == 4 ? wire_v4[i].text_bytes
                                              : wire[i].text_bytes;
    int32_t row = wire_version == 1 ? wire_v1[i].row
                   : wire_version == 2 ? wire_v2[i].row
                   : wire_version == 5 ? wire_v5[i].row
                   : wire_version == 4 ? wire_v4[i].row : wire[i].row;
    int32_t column = wire_version == 1 ? wire_v1[i].column
                       : wire_version == 2 ? wire_v2[i].column
                       : wire_version == 5 ? wire_v5[i].column
                       : wire_version == 4 ? wire_v4[i].column : wire[i].column;
    uint32_t foreground = wire_version == 1 ? wire_v1[i].foreground
                            : wire_version == 2 ? wire_v2[i].foreground
                            : wire_version == 5 ? wire_v5[i].foreground
                            : wire_version == 4 ? wire_v4[i].foreground
                                                : wire[i].foreground;
    uint32_t background = wire_version == 1 ? 0x00ffffffu
                          : wire_version == 2 ? wire_v2[i].background
                          : wire_version == 5 ? wire_v5[i].background
                          : wire_version == 4 ? wire_v4[i].background
                                              : wire[i].background;
    int32_t background_width = wire_version == 3 ? wire[i].background_width
                                 : wire_version == 5 ? wire_v5[i].background_width
                                 : wire_version == 4 ? wire_v4[i].background_width
                                                     : 0;
    int32_t pixel_y = wire_version == 5 ? wire_v5[i].pixel_y
                      : wire_version == 4 ? wire_v4[i].pixel_y : -1;
    int32_t pixel_x = wire_version == 5 ? wire_v5[i].pixel_x : -1;
    int32_t need;
    int32_t converted;
    if (text_offset < 0 || text_bytes < 0 ||
        text_offset > bytes || text_bytes > bytes - text_offset ||
        row < 0 || row > NELISP_WIN32_GLYPH_MAX_CELL ||
        column < 0 || column > NELISP_WIN32_GLYPH_MAX_CELL ||
        foreground > 0x00ffffffu || background > 0x00ffffffu ||
        (background_width != 0 &&
         background_width != -1 &&
         (background_width < 1 ||
          background_width > NELISP_WIN32_GLYPH_MAX_CELL)) ||
        (wire_version >= 4 && pixel_y < 0) || pixel_y > 32768 ||
        pixel_x < -1 || pixel_x > 32768 ||
        (wire_version == 5 && pixel_x < 0)) {
      SetLastError(ERROR_INVALID_DATA);
      goto glyph_fail;
    }
    runs[i].row = row;
    runs[i].column = column;
    runs[i].foreground = foreground;
    runs[i].background = background;
    runs[i].background_width = background_width;
    runs[i].pixel_y = pixel_y;
    runs[i].pixel_x = pixel_x;
    runs[i].text_start = units;
    need = text_bytes == 0 ? 0 : MultiByteToWideChar(
        CP_UTF8, MB_ERR_INVALID_CHARS, (const char *)utf8 + text_offset,
        text_bytes, NULL, 0);
    if ((text_bytes > 0 && need == 0) ||
        (size_t)units + (size_t)need > (size_t)bytes) {
      SetLastError(ERROR_NO_UNICODE_TRANSLATION);
      goto glyph_fail;
    }
    converted = need == 0 ? 0 : MultiByteToWideChar(
        CP_UTF8, MB_ERR_INVALID_CHARS, (const char *)utf8 + text_offset,
        text_bytes, replacement + units, need);
    if (converted != need) {
      SetLastError(ERROR_NO_UNICODE_TRANSLATION);
      goto glyph_fail;
    }
    runs[i].text_units = need;
    units += need;
  }
  replacement[units] = L'\0';
  if (state->text != NULL) {
    HeapFree(GetProcessHeap(), 0, state->text);
  }
  if (state->glyph_runs != NULL) {
    HeapFree(GetProcessHeap(), 0, state->glyph_runs);
  }
  state->text = replacement;
  state->text_units = units;
  state->glyph_runs = runs;
  state->glyph_run_count = count;
  state->cursor_row = cursor_row;
  state->cursor_column = cursor_column;
  state->cursor_pixel_y = cursor_pixel_y;
  state->cursor_pixel_x = cursor_pixel_x;
  state->glyph_mode = TRUE;
  state->rendering = TRUE;
  InvalidateRect(state->window, NULL, TRUE);
  UpdateWindow(state->window);
  state->rendering = FALSE;
  return 1;

glyph_fail:
  if (runs != NULL) {
    HeapFree(GetProcessHeap(), 0, runs);
  }
  HeapFree(GetProcessHeap(), 0, replacement);
  return 0;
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
  if (state->menu_staging != NULL) {
    DestroyMenu(state->menu_staging);
    state->menu_staging = NULL;
  }
  if (state->menu != NULL) {
    if (state->window != NULL) {
      SetMenu(state->window, NULL);
    }
    DestroyMenu(state->menu);
    state->menu = NULL;
  }
  if (state->font != NULL) {
    DeleteObject(state->font);
  }
  if (state->toolbar_brush != NULL) {
    DeleteObject(state->toolbar_brush);
  }
  if (state->text != NULL) {
    HeapFree(GetProcessHeap(), 0, state->text);
  }
  if (state->glyph_runs != NULL) {
    HeapFree(GetProcessHeap(), 0, state->glyph_runs);
  }
  HeapFree(GetProcessHeap(), 0, state);
}
