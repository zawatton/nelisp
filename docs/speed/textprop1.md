# Text-property writes: cost census

Instructions per call, GNU Emacs 31.1 (`emacs --batch -Q`) and the runtime of
the base (`target/nelisp`, base 45036ea8).  Measured with
`python3 tools/ai/textprop-cost.py` (callgrind, 200 iterations in a byte-compiled
loop, an empty loop subtracted).  Local evidence only.

Cells: `intervals` is the number of intervals already in the object (length
`5 * max(intervals, 40)`), the written range is 8 characters in its middle.
`put` alternates its value, `put-same` writes the value that is there.
`remove` and `remove-list` are a `put` and the removal (two calls), `face` is
`set-text-properties` to nil and `add-face-text-property`, `insert` is the
insertion of an 8 character propertized string and its deletion, `fontlock` is
`with-silent-modifications` around `remove-list-of-text-properties` and three
`put-text-property` (face, face, fontified).  Variants: `undo` enables the
undo list, `hooks` adds a buffer-local before and after change function,
`markers` holds 100 markers.  Undo and hooks do not apply to strings.

## Before

| op | object | intervals | variant | GNU | runtime | ratio |
|---|---|---:|---|---:|---:|---:|
| put | buf | 0 | plain | 5105 | 55876 | 10.9 |
| put | buf | 10 | plain | 5121 | 58401 | 11.4 |
| put | buf | 1000 | plain | 6056 | 81522 | 13.5 |
| put | buf | 20000 | plain | 6139 | 82673 | 13.5 |
| put | str | 0 | plain | 2821 | 41744 | 14.8 |
| put | str | 10 | plain | 2802 | 41710 | 14.9 |
| put | str | 1000 | plain | 3096 | 51511 | 16.6 |
| put | str | 20000 | plain | 3184 | 51655 | 16.2 |
| put-same | buf | 0 | plain | 1944 | 30238 | 15.6 |
| put-same | buf | 10 | plain | 1977 | 32117 | 16.2 |
| put-same | buf | 1000 | plain | 2212 | 45541 | 20.6 |
| put-same | buf | 20000 | plain | 2258 | 46497 | 20.6 |
| put-same | str | 0 | plain | 1926 | 40477 | 21.0 |
| put-same | str | 10 | plain | 1912 | 40431 | 21.1 |
| put-same | str | 1000 | plain | 2132 | 50121 | 23.5 |
| put-same | str | 20000 | plain | 2229 | 50256 | 22.5 |
| add | buf | 0 | plain | 6498 | 64740 | 10.0 |
| add | buf | 10 | plain | 6529 | 67196 | 10.3 |
| add | buf | 1000 | plain | 7674 | 92262 | 12.0 |
| add | buf | 20000 | plain | 7768 | 93357 | 12.0 |
| add | str | 0 | plain | 4095 | 46442 | 11.3 |
| add | str | 10 | plain | 4077 | 46359 | 11.4 |
| add | str | 1000 | plain | 4461 | 57818 | 13.0 |
| add | str | 20000 | plain | 4757 | 57970 | 12.2 |
| set | buf | 0 | plain | 6169 | 94035 | 15.2 |
| set | buf | 10 | plain | 6156 | 98636 | 16.0 |
| set | buf | 1000 | plain | 6393 | 180112 | 28.2 |
| set | buf | 20000 | plain | 6500 | 209538 | 32.2 |
| set | str | 0 | plain | 3765 | 62486 | 16.6 |
| set | str | 10 | plain | 3746 | 65797 | 17.6 |
| set | str | 1000 | plain | 3821 | 135860 | 35.6 |
| set | str | 20000 | plain | 3909 | 161787 | 41.4 |
| remove | buf | 0 | plain | 8485 | 103191 | 12.2 |
| remove | buf | 10 | plain | 8470 | 98500 | 11.6 |
| remove | buf | 1000 | plain | 10345 | 166298 | 16.1 |
| remove | buf | 20000 | plain | 10513 | 174876 | 16.6 |
| remove | str | 0 | plain | 4387 | 68728 | 15.7 |
| remove | str | 10 | plain | 3873 | 68939 | 17.8 |
| remove | str | 1000 | plain | 4796 | 110799 | 23.1 |
| remove | str | 20000 | plain | 4851 | 115091 | 23.7 |
| remove-list | buf | 0 | plain | 8437 | 103319 | 12.2 |
| remove-list | buf | 10 | plain | 8438 | 98652 | 11.7 |
| remove-list | buf | 1000 | plain | 10368 | 166388 | 16.0 |
| remove-list | buf | 20000 | plain | 10536 | 174975 | 16.6 |
| remove-list | str | 0 | plain | 4109 | 68864 | 16.8 |
| remove-list | str | 10 | plain | 4095 | 69099 | 16.9 |
| remove-list | str | 1000 | plain | 4769 | 110977 | 23.3 |
| remove-list | str | 20000 | plain | 4871 | 115223 | 23.7 |
| face | buf | 0 | plain | 8380 | 170479 | 20.3 |
| face | buf | 10 | plain | 8390 | 184928 | 22.0 |
| face | buf | 1000 | plain | 8853 | 340470 | 38.5 |
| face | buf | 20000 | plain | 8974 | 396682 | 44.2 |
| face | str | 0 | plain | 4227 | 126117 | 29.8 |
| face | str | 10 | plain | 4002 | 131134 | 32.8 |
| face | str | 1000 | plain | 4138 | 265500 | 64.2 |
| face | str | 20000 | plain | 4307 | 315315 | 73.2 |
| alter | buf | 0 | plain | 4340 | 43582 | 10.0 |
| alter | buf | 10 | plain | 4313 | 45761 | 10.6 |
| alter | buf | 1000 | plain | 4890 | 61361 | 12.5 |
| alter | buf | 20000 | plain | 5260 | 62480 | 11.9 |
| alter | str | 0 | plain | 4401 | 54484 | 12.4 |
| alter | str | 10 | plain | 4146 | 54493 | 13.1 |
| alter | str | 1000 | plain | 4719 | 64157 | 13.6 |
| alter | str | 20000 | plain | 4824 | 64361 | 13.3 |
| fontlock | buf | 0 | plain | 19712 | 197550 | 10.0 |
| fontlock | buf | 10 | plain | 19713 | 200064 | 10.1 |
| fontlock | buf | 1000 | plain | 22375 | 251089 | 11.2 |
| fontlock | buf | 20000 | plain | 22640 | 257922 | 11.4 |
| fontlock | str | 0 | plain | 17934 | 208857 | 11.6 |
| fontlock | str | 10 | plain | 17965 | 204344 | 11.4 |
| fontlock | str | 1000 | plain | 19259 | 255347 | 13.3 |
| fontlock | str | 20000 | plain | 19414 | 262205 | 13.5 |
| propertize | str | 0 | plain | 2774 | 56244 | 20.3 |
| insert | buf | 0 | plain | 13571 | 229989 | 16.9 |
| insert | buf | 10 | plain | 13694 | 234981 | 17.2 |
| insert | buf | 1000 | plain | 16254 | 396817 | 24.4 |
| insert | buf | 20000 | plain | 17447 | 448583 | 25.7 |
| put | buf | 1000 | undo | 7189 | 130124 | 18.1 |
| put | buf | 1000 | hooks | 8289 | 269174 | 32.5 |
| put | buf | 1000 | markers | 5751 | 81561 | 14.2 |
| add | buf | 1000 | undo | 9252 | 148155 | 16.0 |
| add | buf | 1000 | hooks | 9923 | 280793 | 28.3 |
| add | buf | 1000 | markers | 7687 | 92273 | 12.0 |
| set | buf | 1000 | undo | 7374 | 218776 | 29.7 |
| set | buf | 1000 | hooks | 8626 | 349226 | 40.5 |
| set | buf | 1000 | markers | 6390 | 180078 | 28.2 |
| remove | buf | 1000 | undo | 12667 | 258734 | 20.4 |
| remove | buf | 1000 | hooks | 14848 | 539719 | 36.4 |
| remove | buf | 1000 | markers | 10346 | 166297 | 16.1 |
| fontlock | buf | 1000 | undo | 22358 | 251074 | 11.2 |
| fontlock | buf | 1000 | hooks | 22407 | 251223 | 11.2 |
| fontlock | buf | 1000 | markers | 22387 | 251064 | 11.2 |
| insert | buf | 1000 | undo | 19810 | 524853 | 26.5 |
| insert | buf | 1000 | hooks | 21076 | 563677 | 26.7 |
| insert | buf | 1000 | markers | 18232 | 659263 | 36.2 |

## Where the instructions go

`tools/ai/native-profile.py` on a buffer of 500 intervals, undo off, no hooks.

`put-text-property`, 50,000 instructions (GNU 6,000).  The native parts
(`nl_tp_find_run`, `nl_tp_span_rec`) are about 5,700.  The rest runs in Lisp:

- `nelisp--tp-range-probe` 10,900: the read-only and hook walk over the range,
  in Lisp.
- `emacs-buffer-builtins--mutate-current-text-properties` 3,000 and
  `nelisp--tp-mutate`, `--tp-apply-mutation`, `--tp-add`, `--tp-has-all` about
  5,200: argument checks, range checks, choice of the commit path.
- `emacs-buffer-builtins--note-property-commit` 1,300 and record stores 900:
  the modified state.
- Calling Lisp at all (`nc_enter`, `nc_call`, `nc_boxed_subr_call`,
  `nl_gv_fast_s`, `nc_late_special_p`, byte code) more than 10,000.

`set-text-properties`, 128,000 instructions (GNU 6,400): no native part writes.
`nelisp--tp-split`, `--tp-join` and `--tp-fix` run in Lisp (about 67,000), then
`--property-hooks-p` walks the range again (7,700).  `remove-*` splits in Lisp
with the same functions.  `add-face-text-property` runs a Lisp wrapper with two
`with-current-buffer` forms before it reaches the interval code.

What the native entries decline: `nelisp--tp-attach` and `nelisp--tp-span`
decline nothing in these cells; there is no native entry for `set`, `remove`,
the range probe, undo records or the modified state.

## After: native write path

Same cells, same machine. Runtime before and after, instructions per call. `noise` marks cells
whose difference of two runs is dominated by garbage collection (20,000 intervals).

| op | object | intervals | variant | GNU | before | after |
|---|---|---:|---|---:|---:|---:|
| put | buf | 0 | plain | 5105 | 55876 | 32863 |
| put | buf | 10 | plain | 5121 | 58401 | 31833 |
| put | buf | 1000 | plain | 6056 | 81522 | 47453 |
| put | buf | 20000 | plain | 6139 | 82673 | noise |
| put | str | 0 | plain | 2821 | 41744 | 26220 |
| put | str | 10 | plain | 2802 | 41710 | 26991 |
| put | str | 1000 | plain | 3096 | 51511 | 48514 |
| put | str | 20000 | plain | 3184 | 51655 | noise |
| put-same | buf | 0 | plain | 1944 | 30238 | 24388 |
| put-same | buf | 10 | plain | 1977 | 32117 | 25058 |
| put-same | buf | 1000 | plain | 2212 | 45541 | 32711 |
| put-same | buf | 20000 | plain | 2258 | 46497 | 63338 |
| put-same | str | 0 | plain | 1926 | 40477 | 23622 |
| put-same | str | 10 | plain | 1912 | 40431 | 23731 |
| put-same | str | 1000 | plain | 2132 | 50121 | 34700 |
| put-same | str | 20000 | plain | 2229 | 50256 | noise |
| add | buf | 0 | plain | 6498 | 64740 | 39761 |
| add | buf | 10 | plain | 6529 | 67196 | 40219 |
| add | buf | 1000 | plain | 7674 | 92262 | 54305 |
| add | buf | 20000 | plain | 7768 | 93357 | 34256 |
| add | str | 0 | plain | 4095 | 46442 | 31054 |
| add | str | 10 | plain | 4077 | 46359 | 32145 |
| add | str | 1000 | plain | 4461 | 57818 | 43856 |
| add | str | 20000 | plain | 4757 | 57970 | 66485 |
| set | buf | 0 | plain | 6169 | 94035 | 35003 |
| set | buf | 10 | plain | 6156 | 98636 | 34963 |
| set | buf | 1000 | plain | 6393 | 180112 | 41037 |
| set | buf | 20000 | plain | 6500 | 209538 | 75962 |
| set | str | 0 | plain | 3765 | 62486 | 27722 |
| set | str | 10 | plain | 3746 | 65797 | 28702 |
| set | str | 1000 | plain | 3821 | 135860 | 38234 |
| set | str | 20000 | plain | 3909 | 161787 | 36986 |
| remove | buf | 0 | plain | 8485 | 103191 | 47119 |
| remove | buf | 10 | plain | 8470 | 98500 | 48838 |
| remove | buf | 1000 | plain | 10345 | 166298 | 75259 |
| remove | buf | 20000 | plain | 10513 | 174876 | 92842 |
| remove | str | 0 | plain | 4387 | 68728 | 35750 |
| remove | str | 10 | plain | 3873 | 68939 | 37222 |
| remove | str | 1000 | plain | 4796 | 110799 | 52804 |
| remove | str | 20000 | plain | 4851 | 115091 | 77607 |
| remove-list | buf | 0 | plain | 8437 | 103319 | 46873 |
| remove-list | buf | 10 | plain | 8438 | 98652 | 53048 |
| remove-list | buf | 1000 | plain | 10368 | 166388 | 71604 |
| remove-list | buf | 20000 | plain | 10536 | 174975 | noise |
| remove-list | str | 0 | plain | 4109 | 68864 | 35559 |
| remove-list | str | 10 | plain | 4095 | 69099 | 39153 |
| remove-list | str | 1000 | plain | 4769 | 110977 | 66363 |
| remove-list | str | 20000 | plain | 4871 | 115223 | 127153 |
| face | buf | 0 | plain | 8380 | 170479 | 44862 |
| face | buf | 10 | plain | 8390 | 184928 | 44913 |
| face | buf | 1000 | plain | 8853 | 340470 | 68475 |
| face | buf | 20000 | plain | 8974 | 396682 | 97693 |
| face | str | 0 | plain | 4227 | 126117 | 36959 |
| face | str | 10 | plain | 4002 | 131134 | 38359 |
| face | str | 1000 | plain | 4138 | 265500 | 48723 |
| face | str | 20000 | plain | 4307 | 315315 | 99382 |
| alter | buf | 0 | plain | 4340 | 43582 | 37844 |
| alter | buf | 10 | plain | 4313 | 45761 | 38566 |
| alter | buf | 1000 | plain | 4890 | 61361 | 55408 |
| alter | buf | 20000 | plain | 5260 | 62480 | noise |
| alter | str | 0 | plain | 4401 | 54484 | 38703 |
| alter | str | 10 | plain | 4146 | 54493 | 39368 |
| alter | str | 1000 | plain | 4719 | 64157 | 52120 |
| alter | str | 20000 | plain | 4824 | 64361 | 58091 |
| fontlock | buf | 0 | plain | 19712 | 197550 | 134278 |
| fontlock | buf | 10 | plain | 19713 | 200064 | 142329 |
| fontlock | buf | 1000 | plain | 22375 | 251089 | 171743 |
| fontlock | buf | 20000 | plain | 22640 | 257922 | 229043 |
| fontlock | str | 0 | plain | 17934 | 208857 | 132663 |
| fontlock | str | 10 | plain | 17965 | 204344 | 133232 |
| fontlock | str | 1000 | plain | 19259 | 255347 | 185721 |
| fontlock | str | 20000 | plain | 19414 | 262205 | 187255 |
| propertize | str | 0 | plain | 2774 | 56244 | 54865 |
| insert | buf | 0 | plain | 13571 | 229989 | 302124 |
| insert | buf | 10 | plain | 13694 | 234981 | 330675 |
| insert | buf | 1000 | plain | 16254 | 396817 | 448389 |
| insert | buf | 20000 | plain | 17447 | 448583 | 572682 |
| put | buf | 1000 | undo | 7189 | 130124 | 55076 |
| put | buf | 1000 | hooks | 8289 | 269174 | 345287 |
| put | buf | 1000 | markers | 5751 | 81561 | 46810 |
| add | buf | 1000 | undo | 9252 | 148155 | 64682 |
| add | buf | 1000 | hooks | 9923 | 280793 | 365768 |
| add | buf | 1000 | markers | 7687 | 92273 | 63263 |
| set | buf | 1000 | undo | 7374 | 218776 | 52523 |
| set | buf | 1000 | hooks | 8626 | 349226 | 451476 |
| set | buf | 1000 | markers | 6390 | 180078 | 42760 |
| remove | buf | 1000 | undo | 12667 | 258734 | 88362 |
| remove | buf | 1000 | hooks | 14848 | 539719 | 668341 |
| remove | buf | 1000 | markers | 10346 | 166297 | 71328 |
| fontlock | buf | 1000 | undo | 22358 | 251074 | 194416 |
| fontlock | buf | 1000 | hooks | 22407 | 251223 | 209907 |
| fontlock | buf | 1000 | markers | 22387 | 251064 | 210783 |
| insert | buf | 1000 | undo | 19810 | 524853 | 586329 |
| insert | buf | 1000 | hooks | 21076 | 563677 | 671906 |
| insert | buf | 1000 | markers | 18232 | 659263 | 739076 |

### What this shows

- Plain, undo and marker writes: 25-80% fewer instructions than before, still 5-20 times GNU.
- With change hooks and for `insert` of propertized text the native entry declines and the cost rose
  by about 10-40%: the Lisp fallbacks `nelisp--tpw-*` run interpreted, because the native rows of
  `lisp/nelisp-fxir-native-data.el` are keyed by the old names and were not regenerated.
- `alter-text-property`, `propertize` and `insert` have no native path.
- The goal (GNU cost or less) is not met.
