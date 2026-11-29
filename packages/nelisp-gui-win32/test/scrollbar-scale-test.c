#include <assert.h>
#include <stdio.h>

#include "../src/nelisp-gui-win32-scrollbar.h"

int main(void) {
  nelisp_win32_scrollbar_scale scale;
  int32_t whole = 372000, visible = 1426;
  assert(nelisp_win32_scrollbar_scale_range(
      368, NELISP_WIN32_SCROLLBAR_ARROW_EXTENT, 1, whole + 1, visible, 1,
      &scale));
  assert(scale.maximum == 334 && scale.page == 5 && scale.position == 0);
  assert(nelisp_win32_scrollbar_unscale_track(0, whole, visible, 334, 5) == 0);
  assert(nelisp_win32_scrollbar_unscale_track(330, whole, visible, 334, 5)
         == whole - visible);
  assert(nelisp_win32_scrollbar_unscale_track(123, whole, visible, 334, 5)
         == 136994);
  assert(nelisp_win32_scrollbar_unscale_track(65535, whole, visible, 334, 5)
         == whole - visible);

  assert(nelisp_win32_scrollbar_scale_range(
      368, NELISP_WIN32_SCROLLBAR_ARROW_EXTENT, 1, whole + 1, visible,
      whole - visible + 1, &scale));
  assert(scale.maximum == 334 && scale.page == 5 && scale.position == 334);
  assert(nelisp_win32_scrollbar_unscale_track(330, whole, visible, 334, 5)
         == whole - visible);

  /* Small/narrowed buffers retain the complete native thumb and both ends. */
  assert(nelisp_win32_scrollbar_scale_range(
      368, NELISP_WIN32_SCROLLBAR_ARROW_EXTENT, 17, 27, 10, 17, &scale));
  assert(scale.maximum == 334 && scale.page == 334 && scale.position == 334);
  assert(nelisp_win32_scrollbar_unscale_track(1, 10, 10, 334, 334) == 0);
  assert(nelisp_win32_scrollbar_scale_range(
      368, NELISP_WIN32_SCROLLBAR_ARROW_EXTENT, 1, 1, 1, 1, &scale));
  assert(scale.maximum == 0 && scale.page == 1 && scale.position == 0);
  puts("scrollbar scale tests: 4 cases passed");
  return 0;
}
