/* Pure geometry shared by the Win32 bridge and its host-side regression. */
#ifndef NELISP_GUI_WIN32_SCROLLBAR_H
#define NELISP_GUI_WIN32_SCROLLBAR_H

#include <stdint.h>

#define NELISP_WIN32_SCROLLBAR_ARROW_EXTENT 17
#define NELISP_WIN32_SCROLLBAR_MIN_HANDLE 5

typedef struct nelisp_win32_scrollbar_scale {
  int32_t maximum;
  int32_t page;
  int32_t position;
  int32_t range;
} nelisp_win32_scrollbar_scale;

/* Scale raw accessible-buffer offsets like GNU w32_set_scroll_bar_thumb.
   HEIGHT is the outside native control height. */
static inline int nelisp_win32_scrollbar_scale_range(
    int32_t height, int32_t arrow_extent, int32_t minimum, int32_t maximum,
    int32_t raw_page, int32_t raw_position,
    nelisp_win32_scrollbar_scale *result) {
  int64_t whole, position, portion, range, page, scaled_position;
  if (result == 0 || height < 1 || arrow_extent < 0 || minimum < 0 ||
      maximum < minimum || raw_page < 1 ||
      raw_position < minimum || raw_position > maximum)
    return 0;
  whole = (int64_t)maximum - minimum;
  if (whole == 0) {
    result->maximum = 0;
    result->page = 1;
    result->position = 0;
    result->range = 0;
    return 1;
  }
  position = (int64_t)raw_position - minimum;
  portion = raw_page;
  if (portion > whole) portion = whole;
  if (position + portion > whole) portion = whole - position;
  range = height - 2 * (int64_t)arrow_extent;
  if (range < 1) range = 1;
  if (position + raw_page >= whole) {
    page = range * (whole - position) / whole;
    scaled_position = range;
  } else {
    page = portion * range / whole;
    scaled_position = position * range / whole;
  }
  if (page < NELISP_WIN32_SCROLLBAR_MIN_HANDLE)
    page = NELISP_WIN32_SCROLLBAR_MIN_HANDLE;
  if (page > range + 1) page = range + 1;
  if (scaled_position < 0) scaled_position = 0;
  if (scaled_position > range) scaled_position = range;
  result->range = (int32_t)range;
  result->maximum = (int32_t)range;
  result->page = (int32_t)page;
  result->position = (int32_t)scaled_position;
  return 1;
}

/* Return a raw buffer offset for a native SCROLLINFO track position. */
static inline int32_t nelisp_win32_scrollbar_unscale_track(
    int32_t track, int32_t whole, int32_t raw_page, int32_t range,
    int32_t native_page) {
  int64_t max_track, offset;
  if (whole <= 0 || range <= 0) return 0;
  if (raw_page < 1) raw_page = 1;
  if (raw_page > whole) raw_page = whole;
  max_track = (int64_t)range - native_page + 1;
  if (max_track < 0) max_track = 0;
  if (track <= 0) return 0;
  if ((int64_t)track >= max_track) return whole - raw_page;
  offset = (int64_t)track * whole / range;
  if (offset > whole - raw_page) offset = whole - raw_page;
  if (offset < 0) offset = 0;
  return (int32_t)offset;
}

#endif
