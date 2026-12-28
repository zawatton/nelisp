;;; nk-search.el --- Shared native byte-search words -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later
(defun nk-search--bytes-forms ()
  "Return the existing contiguous byte-search words at their original site."
  '(;; NK: m5_strmatch_at -- Compare NLEN-NPOS needle bytes at a candidate hit.
    ;; ARGS: hdata,ndata=raw data addresses; hpos=haystack byte offset of the
    ;; candidate; npos=first needle byte still to compare; nlen=needle bytes
    ;; RETURNS: raw 1 when needle[npos,nlen) equals haystack[hpos+npos,...), else 0
    ;; PRE: both spans readable for the compared bytes; npos>=0
    ;; EFFECTS: reads only; no allocation, GC or signal; recursion depth nlen-npos
    ;; COST: O(nlen-npos)
    ;; GNU: memcmp (string.h) on the remaining needle bytes; semantic counterpart
    ;; REF: tools/ai/search-bytes-reference.el::nelisp-search-bytes-reference
    ;; ABI: nk-v1; scalar raw arguments/result
    (defun m5_strmatch_at (hdata hpos ndata npos nlen)
      (if (>= npos nlen) 1
        (if (= (heap-read-u8 hdata (+ hpos npos)) (heap-read-u8 ndata npos))
            (m5_strmatch_at hdata hpos ndata (+ npos 1) nlen)
          0)))
    ;; NK: m5_string_search_bytes -- First occurrence of a byte needle.
    ;; ARGS: hdata,ndata=raw data addresses; nlen>=1 needle bytes;
    ;; start/end=first and last (inclusive) candidate byte offsets
    ;; RETURNS: raw offset of the first match in [start,end], else -2
    ;; PRE: nlen>=1; hdata readable through end+nlen-1; ndata through nlen-1
    ;; EFFECTS: reads only; no allocation, GC or signal; uses nl_gb_fscan
    ;; COST: O((end-start) + hits*nlen), eight haystack bytes per scan step
    ;; GNU: search_buffer/memmem (search.c); semantic counterpart
    ;; REF: tools/ai/search-bytes-reference.el::nelisp-search-bytes-reference
    ;; ABI: nk-v1; scalar raw arguments/result
    ;; Both string-search and the regexp exact-literal plan use this word.
    (defun m5_string_search_bytes (hdata ndata nlen start end)
      (let* ((first (ptr-read-u8 ndata 0)) (i start) (found -2))
        (seq
         (while (and (<= i end) (< found 0))
           (seq
            (setq i (nl_gb_fscan hdata i end first))
            (if (< i 0) (setq i (+ end 1))
              (if (or (= nlen 1)
                  (and (= (heap-read-u8 hdata (+ i (- nlen 1)))
                          (heap-read-u8 ndata (- nlen 1)))
                       (= (m5_strmatch_at hdata i ndata 1 nlen) 1)))
                  (setq found i)
                (setq i (+ i 1))))))
         found)))))
(nk-registry-register 'search-bytes #'nk-search--bytes-forms)
(provide 'nk-search)
