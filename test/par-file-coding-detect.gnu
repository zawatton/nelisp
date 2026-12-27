def "" (0) "" undecided utf-8-unix t
def "abc" (3) "abc" undecided utf-8-unix t
def "a\nb\n" (4) "a\nb\n" undecided-unix undecided-unix t
def "a\15\nb\15\n" (4) "a\nb\n" undecided-dos undecided-dos t
def "a\15b\15" (4) "a\nb\n" undecided-mac undecided-mac t
def "a\15\nb\nc\15\n" (8) "a\15\nb\nc\15\n" undecided-unix undecided-unix t
def "a\15\nb\15\nc\15\nd\n" (11) "a\15\nb\15\nc\15\nd\n" undecided-unix undecided-unix t
def "a\0b\15\n" (5) "a\0b\15\n" no-conversion no-conversion t
def "\351\0" (2) "\351\0" no-conversion no-conversion t
def "\33$B$\"\33(B\n" (2) "あ\n" iso-2022-7bit-unix iso-2022-7bit-unix t
def "\33a" (2) "\33a" undecided utf-8-unix t
def "\16a" (2) "\16a" undecided utf-8-unix t
def "\343\201\202" (1) "あ" utf-8 utf-8-unix t
def "\343\201\202\15\n" (2) "あ\n" utf-8-dos utf-8-dos t
def "\343\201\202\n\351" (3) "あ\n\351" utf-8-unix utf-8-unix t
def "\343\201\202\343\201" (3) "あ\343\201" utf-8 utf-8-unix t
def "\357\273\277ab" (2) "ab" utf-8-with-signature utf-8-with-signature-unix t
def "\357\273\277\343\201\202\n" (2) "あ\n" utf-8-with-signature-unix utf-8-with-signature-unix t
def "\377\376a\0\n\0" (2) "a\n" utf-16le-with-signature-unix utf-16le-with-signature-unix t
def "\376\377\0a\0\15\0\n" (2) "a\n" utf-16be-with-signature-dos utf-16be-with-signature-dos t
def "\377\376a" (1) "a" utf-16le-with-signature utf-16le-with-signature-unix t
def "\377\376" (0) "" utf-16le-with-signature utf-16le-with-signature-unix t
def "\244\242\15\n" (3) "¤¢\n" iso-latin-1-dos iso-latin-1-dos t
def "\244\242\244" (3) "\244\242\244" utf-8 utf-8-unix t
def "\202\240\n" (2) " \n" emacs-mule-unix emacs-mule-unix t
def "\202" (1) "\202" utf-8 utf-8-unix t
def "caf\351\15\n" (5) "café\n" iso-latin-1-dos iso-latin-1-dos t
def "\377" (1) "\377" utf-8 utf-8-unix t
def "\201\201\n" (2) "＝\n" japanese-shift-jis-unix japanese-shift-jis-unix t
def "a\n;; coding: euc-jp\n" (20) "a\n;; coding: euc-jp\n" undecided-unix undecided-unix t
def ";; -*- coding: euc-jp -*-\n\244\242\n" (28) ";; -*- coding: euc-jp -*-\nあ\n" japanese-iso-8bit-unix japanese-iso-8bit-unix t
def ";; -*- coding: euc-jp-dos -*-\15\n\244\242\15\n" (32) ";; -*- coding: euc-jp-dos -*-\nあ\n" euc-jp-dos japanese-iso-8bit-dos t
def ";; -*- coding: sjis -*-\n\202\240\n" (26) ";; -*- coding: sjis -*-\nあ\n" japanese-shift-jis-unix japanese-shift-jis-unix t
def ";; -*- coding: euc-jp -*-\n\343\201\202\n" (30) ";; -*- coding: euc-jp -*-\n\343\201\202\n" japanese-iso-8bit-unix japanese-iso-8bit-unix t
def ";; -*- coding: utf-8 -*-\n\343\201\202\n" (27) ";; -*- coding: utf-8 -*-\nあ\n" utf-8-unix utf-8-unix t
def ";; -*- coding: utf-8-unix -*-\15\n\343\201\202\15\n" (34) ";; -*- coding: utf-8-unix -*-\15\nあ\15\n" utf-8-unix utf-8-unix t
def ";; -*- coding: nosuch -*-\n\343\201\202\n" (28) ";; -*- coding: nosuch -*-\nあ\n" utf-8-unix utf-8-unix t
def ";; -*- coding: utf-8 -*-\n\351\n" (27) ";; -*- coding: utf-8 -*-\n\351\n" utf-8-unix utf-8-unix t
def ";; -*- coding: undecided-unix -*-\15\n\244\242\n" (38) ";; -*- coding: undecided-unix -*-\15\n¤¢\n" iso-latin-1-unix iso-latin-1-unix t
def ";; -*- coding: raw-text -*-\n\244\242\n" (31) ";; -*- coding: raw-text -*-\n\244\242\n" raw-text-unix raw-text-unix t
def ";; -*- coding: no-conversion -*-\15\n\244\242\n" (37) ";; -*- coding: no-conversion -*-\15\n\244\242\n" no-conversion no-conversion t
def ";; -*- coding: iso-2022-jp -*-\n\33$B$\"\33(B\n" (33) ";; -*- coding: iso-2022-jp -*-\nあ\n" iso-2022-jp-unix iso-2022-jp-unix t
def ";; -*- coding: utf-8-auto -*-\n\343\201\202\n" (32) ";; -*- coding: utf-8-auto -*-\nあ\n" utf-8-unix utf-8-unix t
Japanese "" (0) "" undecided utf-8 t
Japanese "abc" (3) "abc" undecided utf-8 t
Japanese "a\nb\n" (4) "a\nb\n" undecided-unix undecided-unix t
Japanese "a\15\nb\15\n" (4) "a\nb\n" undecided-dos undecided-dos t
Japanese "a\15b\15" (4) "a\nb\n" undecided-mac undecided-mac t
Japanese "a\15\nb\nc\15\n" (8) "a\15\nb\nc\15\n" undecided-unix undecided-unix t
Japanese "a\15\nb\15\nc\15\nd\n" (11) "a\15\nb\15\nc\15\nd\n" undecided-unix undecided-unix t
Japanese "a\0b\15\n" (5) "a\0b\15\n" no-conversion no-conversion t
Japanese "\351\0" (2) "\351\0" no-conversion no-conversion t
Japanese "\33$B$\"\33(B\n" (2) "あ\n" iso-2022-jp-unix iso-2022-jp-unix t
Japanese "\33a" (2) "\33a" undecided utf-8 t
Japanese "\16a" (2) "\16a" undecided utf-8 t
Japanese "\343\201\202" (1) "あ" utf-8 utf-8 t
Japanese "\343\201\202\15\n" (2) "あ\n" utf-8-dos utf-8-dos t
Japanese "\343\201\202\n\351" (3) "あ\n\351" utf-8-unix utf-8-unix t
Japanese "\343\201\202\343\201" (3) "あ\343\201" utf-8 utf-8 t
Japanese "\357\273\277ab" (2) "ab" utf-8-with-signature utf-8-with-signature t
Japanese "\357\273\277\343\201\202\n" (2) "あ\n" utf-8-with-signature-unix utf-8-with-signature-unix t
Japanese "\377\376a\0\n\0" (2) "a\n" utf-16le-with-signature-unix utf-16le-with-signature-unix t
Japanese "\376\377\0a\0\15\0\n" (2) "a\n" utf-16be-with-signature-dos utf-16be-with-signature-dos t
Japanese "\377\376a" (1) "a" utf-16le-with-signature utf-16le-with-signature t
Japanese "\377\376" (0) "" utf-16le-with-signature utf-16le-with-signature t
Japanese "\244\242\15\n" (2) "あ\n" japanese-iso-8bit-dos japanese-iso-8bit-dos t
Japanese "\244\242\244" (3) "\244\242\244" utf-8 utf-8 t
Japanese "\202\240\n" (2) "あ\n" japanese-shift-jis-unix japanese-shift-jis-unix t
Japanese "\202" (1) "\202" utf-8 utf-8 t
Japanese "caf\351\15\n" (5) "café\n" iso-latin-1-dos iso-latin-1-dos t
Japanese "\377" (1) "\377" utf-8 utf-8 t
Japanese "\201\201\n" (2) "＝\n" japanese-shift-jis-unix japanese-shift-jis-unix t
Japanese "a\n;; coding: euc-jp\n" (20) "a\n;; coding: euc-jp\n" undecided-unix undecided-unix t
Japanese ";; -*- coding: euc-jp -*-\n\244\242\n" (28) ";; -*- coding: euc-jp -*-\nあ\n" japanese-iso-8bit-unix japanese-iso-8bit-unix t
Japanese ";; -*- coding: euc-jp-dos -*-\15\n\244\242\15\n" (32) ";; -*- coding: euc-jp-dos -*-\nあ\n" euc-jp-dos japanese-iso-8bit-dos t
Japanese ";; -*- coding: sjis -*-\n\202\240\n" (26) ";; -*- coding: sjis -*-\nあ\n" japanese-shift-jis-unix japanese-shift-jis-unix t
Japanese ";; -*- coding: euc-jp -*-\n\343\201\202\n" (30) ";; -*- coding: euc-jp -*-\n\343\201\202\n" japanese-iso-8bit-unix japanese-iso-8bit-unix t
Japanese ";; -*- coding: utf-8 -*-\n\343\201\202\n" (27) ";; -*- coding: utf-8 -*-\nあ\n" utf-8-unix utf-8-unix t
Japanese ";; -*- coding: utf-8-unix -*-\15\n\343\201\202\15\n" (34) ";; -*- coding: utf-8-unix -*-\15\nあ\15\n" utf-8-unix utf-8-unix t
Japanese ";; -*- coding: nosuch -*-\n\343\201\202\n" (28) ";; -*- coding: nosuch -*-\nあ\n" utf-8-unix utf-8-unix t
Japanese ";; -*- coding: utf-8 -*-\n\351\n" (27) ";; -*- coding: utf-8 -*-\n\351\n" utf-8-unix utf-8-unix t
Japanese ";; -*- coding: undecided-unix -*-\15\n\244\242\n" (37) ";; -*- coding: undecided-unix -*-\15\nあ\n" japanese-iso-8bit-unix japanese-iso-8bit-unix t
Japanese ";; -*- coding: raw-text -*-\n\244\242\n" (31) ";; -*- coding: raw-text -*-\n\244\242\n" raw-text-unix raw-text-unix t
Japanese ";; -*- coding: no-conversion -*-\15\n\244\242\n" (37) ";; -*- coding: no-conversion -*-\15\n\244\242\n" no-conversion no-conversion t
Japanese ";; -*- coding: iso-2022-jp -*-\n\33$B$\"\33(B\n" (33) ";; -*- coding: iso-2022-jp -*-\nあ\n" iso-2022-jp-unix iso-2022-jp-unix t
Japanese ";; -*- coding: utf-8-auto -*-\n\343\201\202\n" (32) ";; -*- coding: utf-8-auto -*-\nあ\n" utf-8-unix utf-8-unix t
Chinese-GB "" (0) "" undecided chinese-iso-8bit-unix t
Chinese-GB "abc" (3) "abc" undecided chinese-iso-8bit-unix t
Chinese-GB "a\nb\n" (4) "a\nb\n" undecided-unix undecided-unix t
Chinese-GB "a\15\nb\15\n" (4) "a\nb\n" undecided-dos undecided-dos t
Chinese-GB "a\15b\15" (4) "a\nb\n" undecided-mac undecided-mac t
Chinese-GB "a\15\nb\nc\15\n" (8) "a\15\nb\nc\15\n" undecided-unix undecided-unix t
Chinese-GB "a\15\nb\15\nc\15\nd\n" (11) "a\15\nb\15\nc\15\nd\n" undecided-unix undecided-unix t
Chinese-GB "a\0b\15\n" (5) "a\0b\15\n" no-conversion no-conversion t
Chinese-GB "\351\0" (2) "\351\0" no-conversion no-conversion t
Chinese-GB "\33$B$\"\33(B\n" (2) "あ\n" iso-2022-7bit-unix iso-2022-7bit-unix t
Chinese-GB "\33a" (2) "\33a" undecided chinese-iso-8bit-unix t
Chinese-GB "\16a" (2) "\16a" undecided chinese-iso-8bit-unix t
Chinese-GB "\343\201\202" (1) "あ" utf-8 utf-8-unix t
Chinese-GB "\343\201\202\15\n" (2) "あ\n" utf-8-dos utf-8-dos t
Chinese-GB "\343\201\202\n\351" (3) "あ\n\351" utf-8-unix utf-8-unix t
Chinese-GB "\343\201\202\343\201" (3) "あ\343\201" utf-8 utf-8-unix t
Chinese-GB "\357\273\277ab" (2) "ab" utf-8-with-signature utf-8-with-signature-unix t
Chinese-GB "\357\273\277\343\201\202\n" (2) "あ\n" utf-8-with-signature-unix utf-8-with-signature-unix t
Chinese-GB "\377\376a\0\n\0" (2) "a\n" utf-16le-with-signature-unix utf-16le-with-signature-unix t
Chinese-GB "\376\377\0a\0\15\0\n" (2) "a\n" utf-16be-with-signature-dos utf-16be-with-signature-dos t
Chinese-GB "\377\376a" (1) "a" utf-16le-with-signature utf-16le-with-signature-unix t
Chinese-GB "\377\376" (0) "" utf-16le-with-signature utf-16le-with-signature-unix t
Chinese-GB "\244\242\15\n" (2) "あ\n" chinese-iso-8bit-dos chinese-iso-8bit-dos t
Chinese-GB "\244\242\244" (2) "あ\244" chinese-iso-8bit chinese-iso-8bit-unix t
Chinese-GB "\202\240\n" (2) "偁\n" chinese-gbk-unix chinese-gbk-unix t
Chinese-GB "\202" (1) "\202" utf-8 utf-8-unix t
Chinese-GB "caf\351\15\n" (5) "caf\351\n" emacs-mule-dos emacs-mule-dos t
Chinese-GB "\377" (1) "\377" chinese-iso-8bit chinese-iso-8bit-unix t
Chinese-GB "\201\201\n" (2) "亖\n" chinese-gbk-unix chinese-gbk-unix t
Chinese-GB "a\n;; coding: euc-jp\n" (20) "a\n;; coding: euc-jp\n" undecided-unix undecided-unix t
Chinese-GB ";; -*- coding: euc-jp -*-\n\244\242\n" (28) ";; -*- coding: euc-jp -*-\nあ\n" japanese-iso-8bit-unix japanese-iso-8bit-unix t
Chinese-GB ";; -*- coding: euc-jp-dos -*-\15\n\244\242\15\n" (32) ";; -*- coding: euc-jp-dos -*-\nあ\n" euc-jp-dos japanese-iso-8bit-dos t
Chinese-GB ";; -*- coding: sjis -*-\n\202\240\n" (26) ";; -*- coding: sjis -*-\nあ\n" japanese-shift-jis-unix japanese-shift-jis-unix t
Chinese-GB ";; -*- coding: euc-jp -*-\n\343\201\202\n" (30) ";; -*- coding: euc-jp -*-\n\343\201\202\n" japanese-iso-8bit-unix japanese-iso-8bit-unix t
Chinese-GB ";; -*- coding: utf-8 -*-\n\343\201\202\n" (27) ";; -*- coding: utf-8 -*-\nあ\n" utf-8-unix utf-8-unix t
Chinese-GB ";; -*- coding: utf-8-unix -*-\15\n\343\201\202\15\n" (34) ";; -*- coding: utf-8-unix -*-\15\nあ\15\n" utf-8-unix utf-8-unix t
Chinese-GB ";; -*- coding: nosuch -*-\n\343\201\202\n" (28) ";; -*- coding: nosuch -*-\nあ\n" utf-8-unix utf-8-unix t
Chinese-GB ";; -*- coding: utf-8 -*-\n\351\n" (27) ";; -*- coding: utf-8 -*-\n\351\n" utf-8-unix utf-8-unix t
Chinese-GB ";; -*- coding: undecided-unix -*-\15\n\244\242\n" (37) ";; -*- coding: undecided-unix -*-\15\nあ\n" chinese-iso-8bit-unix chinese-iso-8bit-unix t
Chinese-GB ";; -*- coding: raw-text -*-\n\244\242\n" (31) ";; -*- coding: raw-text -*-\n\244\242\n" raw-text-unix raw-text-unix t
Chinese-GB ";; -*- coding: no-conversion -*-\15\n\244\242\n" (37) ";; -*- coding: no-conversion -*-\15\n\244\242\n" no-conversion no-conversion t
Chinese-GB ";; -*- coding: iso-2022-jp -*-\n\33$B$\"\33(B\n" (33) ";; -*- coding: iso-2022-jp -*-\nあ\n" iso-2022-jp-unix iso-2022-jp-unix t
Chinese-GB ";; -*- coding: utf-8-auto -*-\n\343\201\202\n" (32) ";; -*- coding: utf-8-auto -*-\nあ\n" utf-8-unix utf-8-unix t
Korean "" (0) "" undecided korean-iso-8bit-unix t
Korean "abc" (3) "abc" undecided korean-iso-8bit-unix t
Korean "a\nb\n" (4) "a\nb\n" undecided-unix undecided-unix t
Korean "a\15\nb\15\n" (4) "a\nb\n" undecided-dos undecided-dos t
Korean "a\15b\15" (4) "a\nb\n" undecided-mac undecided-mac t
Korean "a\15\nb\nc\15\n" (8) "a\15\nb\nc\15\n" undecided-unix undecided-unix t
Korean "a\15\nb\15\nc\15\nd\n" (11) "a\15\nb\15\nc\15\nd\n" undecided-unix undecided-unix t
Korean "a\0b\15\n" (5) "a\0b\15\n" no-conversion no-conversion t
Korean "\351\0" (2) "\351\0" no-conversion no-conversion t
Korean "\33$B$\"\33(B\n" (2) "あ\n" iso-2022-7bit-unix iso-2022-7bit-unix t
Korean "\33a" (2) "\33a" undecided korean-iso-8bit-unix t
Korean "\16a" (2) "\16a" undecided korean-iso-8bit-unix t
Korean "\343\201\202" (1) "あ" utf-8 utf-8-unix t
Korean "\343\201\202\15\n" (3) "\343걗\n" korean-cp949-dos korean-cp949-dos t
Korean "\343\201\202\n\351" (3) "あ\n\351" utf-8-unix utf-8-unix t
Korean "\343\201\202\343\201" (3) "あ\343\201" utf-8 utf-8-unix t
Korean "\357\273\277ab" (2) "ab" utf-8-with-signature utf-8-with-signature-unix t
Korean "\357\273\277\343\201\202\n" (2) "あ\n" utf-8-with-signature-unix utf-8-with-signature-unix t
Korean "\377\376a\0\n\0" (2) "a\n" utf-16le-with-signature-unix utf-16le-with-signature-unix t
Korean "\376\377\0a\0\15\0\n" (2) "a\n" utf-16be-with-signature-dos utf-16be-with-signature-dos t
Korean "\377\376a" (1) "a" utf-16le-with-signature utf-16le-with-signature-unix t
Korean "\377\376" (0) "" utf-16le-with-signature utf-16le-with-signature-unix t
Korean "\244\242\15\n" (2) "ㄲ\n" korean-iso-8bit-dos korean-iso-8bit-dos t
Korean "\244\242\244" (2) "ㄲ\244" korean-iso-8bit korean-iso-8bit-unix t
Korean "\202\240\n" (2) "궇\n" korean-cp949-unix korean-cp949-unix t
Korean "\202" (1) "\202" utf-8 utf-8-unix t
Korean "caf\351\15\n" (5) "caf\351\n" korean-cp949-dos korean-cp949-dos t
Korean "\377" (1) "\377" korean-iso-8bit korean-iso-8bit-unix t
Korean "\201\201\n" (2) "걖\n" korean-cp949-unix korean-cp949-unix t
Korean "a\n;; coding: euc-jp\n" (20) "a\n;; coding: euc-jp\n" undecided-unix undecided-unix t
Korean ";; -*- coding: euc-jp -*-\n\244\242\n" (28) ";; -*- coding: euc-jp -*-\nあ\n" japanese-iso-8bit-unix japanese-iso-8bit-unix t
Korean ";; -*- coding: euc-jp-dos -*-\15\n\244\242\15\n" (32) ";; -*- coding: euc-jp-dos -*-\nあ\n" euc-jp-dos japanese-iso-8bit-dos t
Korean ";; -*- coding: sjis -*-\n\202\240\n" (26) ";; -*- coding: sjis -*-\nあ\n" japanese-shift-jis-unix japanese-shift-jis-unix t
Korean ";; -*- coding: euc-jp -*-\n\343\201\202\n" (30) ";; -*- coding: euc-jp -*-\n\343\201\202\n" japanese-iso-8bit-unix japanese-iso-8bit-unix t
Korean ";; -*- coding: utf-8 -*-\n\343\201\202\n" (27) ";; -*- coding: utf-8 -*-\nあ\n" utf-8-unix utf-8-unix t
Korean ";; -*- coding: utf-8-unix -*-\15\n\343\201\202\15\n" (34) ";; -*- coding: utf-8-unix -*-\15\nあ\15\n" utf-8-unix utf-8-unix t
Korean ";; -*- coding: nosuch -*-\n\343\201\202\n" (29) ";; -*- coding: nosuch -*-\n\343걗\n" korean-cp949-unix korean-cp949-unix t
Korean ";; -*- coding: utf-8 -*-\n\351\n" (27) ";; -*- coding: utf-8 -*-\n\351\n" utf-8-unix utf-8-unix t
Korean ";; -*- coding: undecided-unix -*-\15\n\244\242\n" (37) ";; -*- coding: undecided-unix -*-\15\nㄲ\n" korean-iso-8bit-unix korean-iso-8bit-unix t
Korean ";; -*- coding: raw-text -*-\n\244\242\n" (31) ";; -*- coding: raw-text -*-\n\244\242\n" raw-text-unix raw-text-unix t
Korean ";; -*- coding: no-conversion -*-\15\n\244\242\n" (37) ";; -*- coding: no-conversion -*-\15\n\244\242\n" no-conversion no-conversion t
Korean ";; -*- coding: iso-2022-jp -*-\n\33$B$\"\33(B\n" (33) ";; -*- coding: iso-2022-jp -*-\nあ\n" iso-2022-jp-unix iso-2022-jp-unix t
Korean ";; -*- coding: utf-8-auto -*-\n\343\201\202\n" (32) ";; -*- coding: utf-8-auto -*-\nあ\n" utf-8-unix utf-8-unix t
cp932 "" (0) "" undecided japanese-cp932 t
cp932 "abc" (3) "abc" undecided japanese-cp932 t
cp932 "a\nb\n" (4) "a\nb\n" undecided-unix undecided-unix t
cp932 "a\15\nb\15\n" (4) "a\nb\n" undecided-dos undecided-dos t
cp932 "a\15b\15" (4) "a\nb\n" undecided-mac undecided-mac t
cp932 "a\15\nb\nc\15\n" (8) "a\15\nb\nc\15\n" undecided-unix undecided-unix t
cp932 "a\15\nb\15\nc\15\nd\n" (11) "a\15\nb\15\nc\15\nd\n" undecided-unix undecided-unix t
cp932 "a\0b\15\n" (5) "a\0b\15\n" no-conversion no-conversion t
cp932 "\351\0" (2) "\351\0" no-conversion no-conversion t
cp932 "\33$B$\"\33(B\n" (2) "あ\n" iso-2022-7bit-unix iso-2022-7bit-unix t
cp932 "\33a" (2) "\33a" undecided japanese-cp932 t
cp932 "\16a" (2) "\16a" undecided japanese-cp932 t
cp932 "\343\201\202" (1) "あ" utf-8 utf-8 t
cp932 "\343\201\202\15\n" (2) "あ\n" utf-8-dos utf-8-dos t
cp932 "\343\201\202\n\351" (3) "あ\n\351" utf-8-unix utf-8-unix t
cp932 "\343\201\202\343\201" (3) "あ\343\201" utf-8 utf-8 t
cp932 "\357\273\277ab" (2) "ab" utf-8-with-signature utf-8-with-signature t
cp932 "\357\273\277\343\201\202\n" (2) "あ\n" utf-8-with-signature-unix utf-8-with-signature-unix t
cp932 "\377\376a\0\n\0" (2) "a\n" utf-16le-with-signature-unix utf-16le-with-signature-unix t
cp932 "\376\377\0a\0\15\0\n" (2) "a\n" utf-16be-with-signature-dos utf-16be-with-signature-dos t
cp932 "\377\376a" (1) "a" utf-16le-with-signature utf-16le-with-signature t
cp932 "\377\376" (0) "" utf-16le-with-signature utf-16le-with-signature t
cp932 "\244\242\15\n" (3) "､｢\n" japanese-cp932-dos japanese-cp932-dos t
cp932 "\244\242\244" (3) "､｢､" japanese-cp932 japanese-cp932 t
cp932 "\202\240\n" (2) "あ\n" japanese-cp932-unix japanese-cp932-unix t
cp932 "\202" (1) "\202" utf-8 utf-8 t
cp932 "caf\351\15\n" (5) "caf\351\n" emacs-mule-dos emacs-mule-dos t
cp932 "\377" (1) "\377" korean-iso-8bit korean-iso-8bit t
cp932 "\201\201\n" (2) "＝\n" japanese-cp932-unix japanese-cp932-unix t
cp932 "a\n;; coding: euc-jp\n" (20) "a\n;; coding: euc-jp\n" undecided-unix undecided-unix t
cp932 ";; -*- coding: euc-jp -*-\n\244\242\n" (28) ";; -*- coding: euc-jp -*-\nあ\n" japanese-iso-8bit-unix japanese-iso-8bit-unix t
cp932 ";; -*- coding: euc-jp-dos -*-\15\n\244\242\15\n" (32) ";; -*- coding: euc-jp-dos -*-\nあ\n" euc-jp-dos japanese-iso-8bit-dos t
cp932 ";; -*- coding: sjis -*-\n\202\240\n" (26) ";; -*- coding: sjis -*-\nあ\n" japanese-shift-jis-unix japanese-shift-jis-unix t
cp932 ";; -*- coding: euc-jp -*-\n\343\201\202\n" (30) ";; -*- coding: euc-jp -*-\n\343\201\202\n" japanese-iso-8bit-unix japanese-iso-8bit-unix t
cp932 ";; -*- coding: utf-8 -*-\n\343\201\202\n" (27) ";; -*- coding: utf-8 -*-\nあ\n" utf-8-unix utf-8-unix t
cp932 ";; -*- coding: utf-8-unix -*-\15\n\343\201\202\15\n" (34) ";; -*- coding: utf-8-unix -*-\15\nあ\15\n" utf-8-unix utf-8-unix t
cp932 ";; -*- coding: nosuch -*-\n\343\201\202\n" (28) ";; -*- coding: nosuch -*-\nあ\n" utf-8-unix utf-8-unix t
cp932 ";; -*- coding: utf-8 -*-\n\351\n" (27) ";; -*- coding: utf-8 -*-\n\351\n" utf-8-unix utf-8-unix t
cp932 ";; -*- coding: undecided-unix -*-\15\n\244\242\n" (38) ";; -*- coding: undecided-unix -*-\15\n､｢\n" japanese-cp932-unix japanese-cp932-unix t
cp932 ";; -*- coding: raw-text -*-\n\244\242\n" (31) ";; -*- coding: raw-text -*-\n\244\242\n" raw-text-unix raw-text-unix t
cp932 ";; -*- coding: no-conversion -*-\15\n\244\242\n" (37) ";; -*- coding: no-conversion -*-\15\n\244\242\n" no-conversion no-conversion t
cp932 ";; -*- coding: iso-2022-jp -*-\n\33$B$\"\33(B\n" (33) ";; -*- coding: iso-2022-jp -*-\nあ\n" iso-2022-jp-unix iso-2022-jp-unix t
cp932 ";; -*- coding: utf-8-auto -*-\n\343\201\202\n" (32) ";; -*- coding: utf-8-auto -*-\nあ\n" utf-8-unix utf-8-unix t
undecided "" (0) "" undecided utf-8-unix t
undecided "abc" (3) "abc" undecided utf-8-unix t
undecided "a\nb\n" (4) "a\nb\n" undecided-unix undecided-unix t
undecided "a\15\nb\15\n" (4) "a\nb\n" undecided-dos undecided-dos t
undecided "a\15b\15" (4) "a\nb\n" undecided-mac undecided-mac t
undecided "a\15\nb\nc\15\n" (8) "a\15\nb\nc\15\n" undecided-unix undecided-unix t
undecided "a\15\nb\15\nc\15\nd\n" (11) "a\15\nb\15\nc\15\nd\n" undecided-unix undecided-unix t
undecided "a\0b\15\n" (5) "a\0b\15\n" no-conversion no-conversion t
undecided "\351\0" (2) "\351\0" no-conversion no-conversion t
undecided "\33$B$\"\33(B\n" (2) "あ\n" iso-2022-7bit-unix iso-2022-7bit-unix t
undecided "\33a" (2) "\33a" undecided utf-8-unix t
undecided "\16a" (2) "\16a" undecided utf-8-unix t
undecided "\343\201\202" (1) "あ" utf-8 utf-8-unix t
undecided "\343\201\202\15\n" (2) "あ\n" utf-8-dos utf-8-dos t
undecided "\343\201\202\n\351" (3) "あ\n\351" utf-8-unix utf-8-unix t
undecided "\343\201\202\343\201" (3) "あ\343\201" utf-8 utf-8-unix t
undecided "\357\273\277ab" (3) "﻿ab" utf-8 utf-8-unix t
undecided "\357\273\277\343\201\202\n" (3) "﻿あ\n" utf-8-unix utf-8-unix t
undecided "\377\376a\0\n\0" (2) "a\n" utf-16le-with-signature-unix utf-16le-with-signature-unix t
undecided "\376\377\0a\0\15\0\n" (2) "a\n" utf-16be-with-signature-dos utf-16be-with-signature-dos t
undecided "\377\376a" (3) "ÿþa" iso-latin-1 iso-latin-1-unix t
undecided "\377\376" (2) "ÿþ" iso-latin-1 iso-latin-1-unix t
undecided "\244\242\15\n" (3) "¤¢\n" iso-latin-1-dos iso-latin-1-dos t
undecided "\244\242\244" (3) "\244\242\244" utf-8 utf-8-unix t
undecided "\202\240\n" (2) " \n" emacs-mule-unix emacs-mule-unix t
undecided "\202" (1) "\202" utf-8 utf-8-unix t
undecided "caf\351\15\n" (5) "café\n" iso-latin-1-dos iso-latin-1-dos t
undecided "\377" (1) "\377" utf-8 utf-8-unix t
undecided "\201\201\n" (2) "＝\n" japanese-shift-jis-unix japanese-shift-jis-unix t
undecided "a\n;; coding: euc-jp\n" (20) "a\n;; coding: euc-jp\n" undecided-unix undecided-unix t
undecided ";; -*- coding: euc-jp -*-\n\244\242\n" (29) ";; -*- coding: euc-jp -*-\n¤¢\n" iso-latin-1-unix iso-latin-1-unix t
undecided ";; -*- coding: euc-jp-dos -*-\15\n\244\242\15\n" (33) ";; -*- coding: euc-jp-dos -*-\n¤¢\n" iso-latin-1-dos iso-latin-1-dos t
undecided ";; -*- coding: sjis -*-\n\202\240\n" (26) ";; -*- coding: sjis -*-\n \n" emacs-mule-unix emacs-mule-unix t
undecided ";; -*- coding: euc-jp -*-\n\343\201\202\n" (28) ";; -*- coding: euc-jp -*-\nあ\n" utf-8-unix utf-8-unix t
undecided ";; -*- coding: utf-8 -*-\n\343\201\202\n" (27) ";; -*- coding: utf-8 -*-\nあ\n" utf-8-unix utf-8-unix t
undecided ";; -*- coding: utf-8-unix -*-\15\n\343\201\202\15\n" (32) ";; -*- coding: utf-8-unix -*-\nあ\n" utf-8-dos utf-8-dos t
undecided ";; -*- coding: nosuch -*-\n\343\201\202\n" (28) ";; -*- coding: nosuch -*-\nあ\n" utf-8-unix utf-8-unix t
undecided ";; -*- coding: utf-8 -*-\n\351\n" (27) ";; -*- coding: utf-8 -*-\né\n" iso-latin-1-unix iso-latin-1-unix t
undecided ";; -*- coding: undecided-unix -*-\15\n\244\242\n" (38) ";; -*- coding: undecided-unix -*-\15\n¤¢\n" iso-latin-1-unix iso-latin-1-unix t
undecided ";; -*- coding: raw-text -*-\n\244\242\n" (31) ";; -*- coding: raw-text -*-\n¤¢\n" iso-latin-1-unix iso-latin-1-unix t
undecided ";; -*- coding: no-conversion -*-\15\n\244\242\n" (37) ";; -*- coding: no-conversion -*-\15\n¤¢\n" iso-latin-1-unix iso-latin-1-unix t
undecided ";; -*- coding: iso-2022-jp -*-\n\33$B$\"\33(B\n" (33) ";; -*- coding: iso-2022-jp -*-\nあ\n" iso-2022-7bit-unix iso-2022-7bit-unix t
undecided ";; -*- coding: utf-8-auto -*-\n\343\201\202\n" (32) ";; -*- coding: utf-8-auto -*-\nあ\n" utf-8-unix utf-8-unix t
undecided-dos "" (0) "" undecided-dos undecided-dos t
undecided-dos "abc" (3) "abc" undecided-dos undecided-dos t
undecided-dos "a\nb\n" (4) "a\nb\n" undecided-dos undecided-dos t
undecided-dos "a\15\nb\15\n" (4) "a\nb\n" undecided-dos undecided-dos t
undecided-dos "a\15b\15" (4) "a\15b\15" undecided-dos undecided-dos t
undecided-dos "a\15\nb\nc\15\n" (6) "a\nb\nc\n" undecided-dos undecided-dos t
undecided-dos "a\15\nb\15\nc\15\nd\n" (8) "a\nb\nc\nd\n" undecided-dos undecided-dos t
undecided-dos "a\0b\15\n" (5) "a\0b\15\n" no-conversion no-conversion t
undecided-dos "\351\0" (2) "\351\0" no-conversion no-conversion t
undecided-dos "\33$B$\"\33(B\n" (2) "あ\n" iso-2022-7bit-dos iso-2022-7bit-dos t
undecided-dos "\33a" (2) "\33a" undecided-dos undecided-dos t
undecided-dos "\16a" (2) "\16a" undecided-dos undecided-dos t
undecided-dos "\343\201\202" (1) "あ" utf-8-dos utf-8-dos t
undecided-dos "\343\201\202\15\n" (2) "あ\n" utf-8-dos utf-8-dos t
undecided-dos "\343\201\202\n\351" (3) "あ\n\351" utf-8-dos utf-8-dos t
undecided-dos "\343\201\202\343\201" (3) "あ\343\201" utf-8-dos utf-8-dos t
undecided-dos "\357\273\277ab" (3) "﻿ab" utf-8-dos utf-8-dos t
undecided-dos "\357\273\277\343\201\202\n" (3) "﻿あ\n" utf-8-dos utf-8-dos t
undecided-dos "\377\376a\0\n\0" (2) "a\n" utf-16le-with-signature-dos utf-16le-with-signature-dos t
undecided-dos "\376\377\0a\0\15\0\n" (2) "a\n" utf-16be-with-signature-dos utf-16be-with-signature-dos t
undecided-dos "\377\376a" (3) "ÿþa" iso-latin-1-dos iso-latin-1-dos t
undecided-dos "\377\376" (2) "ÿþ" iso-latin-1-dos iso-latin-1-dos t
undecided-dos "\244\242\15\n" (3) "¤¢\n" iso-latin-1-dos iso-latin-1-dos t
undecided-dos "\244\242\244" (3) "\244\242\244" utf-8-dos utf-8-dos t
undecided-dos "\202\240\n" (2) " \n" emacs-mule-dos emacs-mule-dos t
undecided-dos "\202" (1) "\202" utf-8-dos utf-8-dos t
undecided-dos "caf\351\15\n" (5) "café\n" iso-latin-1-dos iso-latin-1-dos t
undecided-dos "\377" (1) "\377" utf-8-dos utf-8-dos t
undecided-dos "\201\201\n" (2) "＝\n" japanese-shift-jis-dos japanese-shift-jis-dos t
undecided-dos "a\n;; coding: euc-jp\n" (20) "a\n;; coding: euc-jp\n" undecided-dos undecided-dos t
undecided-dos ";; -*- coding: euc-jp -*-\n\244\242\n" (29) ";; -*- coding: euc-jp -*-\n¤¢\n" iso-latin-1-dos iso-latin-1-dos t
undecided-dos ";; -*- coding: euc-jp-dos -*-\15\n\244\242\15\n" (33) ";; -*- coding: euc-jp-dos -*-\n¤¢\n" iso-latin-1-dos iso-latin-1-dos t
undecided-dos ";; -*- coding: sjis -*-\n\202\240\n" (26) ";; -*- coding: sjis -*-\n \n" emacs-mule-dos emacs-mule-dos t
undecided-dos ";; -*- coding: euc-jp -*-\n\343\201\202\n" (28) ";; -*- coding: euc-jp -*-\nあ\n" utf-8-dos utf-8-dos t
undecided-dos ";; -*- coding: utf-8 -*-\n\343\201\202\n" (27) ";; -*- coding: utf-8 -*-\nあ\n" utf-8-dos utf-8-dos t
undecided-dos ";; -*- coding: utf-8-unix -*-\15\n\343\201\202\15\n" (32) ";; -*- coding: utf-8-unix -*-\nあ\n" utf-8-dos utf-8-dos t
undecided-dos ";; -*- coding: nosuch -*-\n\343\201\202\n" (28) ";; -*- coding: nosuch -*-\nあ\n" utf-8-dos utf-8-dos t
undecided-dos ";; -*- coding: utf-8 -*-\n\351\n" (27) ";; -*- coding: utf-8 -*-\né\n" iso-latin-1-dos iso-latin-1-dos t
undecided-dos ";; -*- coding: undecided-unix -*-\15\n\244\242\n" (37) ";; -*- coding: undecided-unix -*-\n¤¢\n" iso-latin-1-dos iso-latin-1-dos t
undecided-dos ";; -*- coding: raw-text -*-\n\244\242\n" (31) ";; -*- coding: raw-text -*-\n¤¢\n" iso-latin-1-dos iso-latin-1-dos t
undecided-dos ";; -*- coding: no-conversion -*-\15\n\244\242\n" (36) ";; -*- coding: no-conversion -*-\n¤¢\n" iso-latin-1-dos iso-latin-1-dos t
undecided-dos ";; -*- coding: iso-2022-jp -*-\n\33$B$\"\33(B\n" (33) ";; -*- coding: iso-2022-jp -*-\nあ\n" iso-2022-7bit-dos iso-2022-7bit-dos t
undecided-dos ";; -*- coding: utf-8-auto -*-\n\343\201\202\n" (32) ";; -*- coding: utf-8-auto -*-\nあ\n" utf-8-dos utf-8-dos t
prefer-utf-8 "" (0) "" prefer-utf-8 prefer-utf-8-unix t
prefer-utf-8 "abc" (3) "abc" prefer-utf-8 prefer-utf-8-unix t
prefer-utf-8 "a\nb\n" (4) "a\nb\n" prefer-utf-8-unix prefer-utf-8-unix t
prefer-utf-8 "a\15\nb\15\n" (4) "a\nb\n" prefer-utf-8-dos prefer-utf-8-dos t
prefer-utf-8 "a\15b\15" (4) "a\nb\n" prefer-utf-8-mac prefer-utf-8-mac t
prefer-utf-8 "a\15\nb\nc\15\n" (8) "a\15\nb\nc\15\n" prefer-utf-8-unix prefer-utf-8-unix t
prefer-utf-8 "a\15\nb\15\nc\15\nd\n" (11) "a\15\nb\15\nc\15\nd\n" prefer-utf-8-unix prefer-utf-8-unix t
prefer-utf-8 "a\0b\15\n" (5) "a\0b\15\n" no-conversion no-conversion t
prefer-utf-8 "\351\0" (2) "\351\0" no-conversion no-conversion t
prefer-utf-8 "\33$B$\"\33(B\n" (2) "あ\n" iso-2022-7bit-unix iso-2022-7bit-unix t
prefer-utf-8 "\33a" (2) "\33a" prefer-utf-8 prefer-utf-8-unix t
prefer-utf-8 "\16a" (2) "\16a" prefer-utf-8 prefer-utf-8-unix t
prefer-utf-8 "\343\201\202" (1) "あ" utf-8 utf-8-unix t
prefer-utf-8 "\343\201\202\15\n" (2) "あ\n" utf-8-dos utf-8-dos t
prefer-utf-8 "\343\201\202\n\351" (3) "あ\n\351" utf-8-unix utf-8-unix t
prefer-utf-8 "\343\201\202\343\201" (3) "あ\343\201" utf-8 utf-8-unix t
prefer-utf-8 "\357\273\277ab" (3) "﻿ab" utf-8 utf-8-unix t
prefer-utf-8 "\357\273\277\343\201\202\n" (3) "﻿あ\n" utf-8-unix utf-8-unix t
prefer-utf-8 "\377\376a\0\n\0" (2) "a\n" utf-16le-with-signature-unix utf-16le-with-signature-unix t
prefer-utf-8 "\376\377\0a\0\15\0\n" (2) "a\n" utf-16be-with-signature-dos utf-16be-with-signature-dos t
prefer-utf-8 "\377\376a" (3) "ÿþa" iso-latin-1 iso-latin-1-unix t
prefer-utf-8 "\377\376" (2) "ÿþ" iso-latin-1 iso-latin-1-unix t
prefer-utf-8 "\244\242\15\n" (3) "¤¢\n" iso-latin-1-dos iso-latin-1-dos t
prefer-utf-8 "\244\242\244" (3) "\244\242\244" utf-8 utf-8-unix t
prefer-utf-8 "\202\240\n" (2) " \n" emacs-mule-unix emacs-mule-unix t
prefer-utf-8 "\202" (1) "\202" utf-8 utf-8-unix t
prefer-utf-8 "caf\351\15\n" (5) "café\n" iso-latin-1-dos iso-latin-1-dos t
prefer-utf-8 "\377" (1) "\377" utf-8 utf-8-unix t
prefer-utf-8 "\201\201\n" (2) "＝\n" japanese-shift-jis-unix japanese-shift-jis-unix t
prefer-utf-8 "a\n;; coding: euc-jp\n" (20) "a\n;; coding: euc-jp\n" prefer-utf-8-unix prefer-utf-8-unix t
prefer-utf-8 ";; -*- coding: euc-jp -*-\n\244\242\n" (29) ";; -*- coding: euc-jp -*-\n¤¢\n" iso-latin-1-unix iso-latin-1-unix t
prefer-utf-8 ";; -*- coding: euc-jp-dos -*-\15\n\244\242\15\n" (33) ";; -*- coding: euc-jp-dos -*-\n¤¢\n" iso-latin-1-dos iso-latin-1-dos t
prefer-utf-8 ";; -*- coding: sjis -*-\n\202\240\n" (26) ";; -*- coding: sjis -*-\n \n" emacs-mule-unix emacs-mule-unix t
prefer-utf-8 ";; -*- coding: euc-jp -*-\n\343\201\202\n" (28) ";; -*- coding: euc-jp -*-\nあ\n" utf-8-unix utf-8-unix t
prefer-utf-8 ";; -*- coding: utf-8 -*-\n\343\201\202\n" (27) ";; -*- coding: utf-8 -*-\nあ\n" utf-8-unix utf-8-unix t
prefer-utf-8 ";; -*- coding: utf-8-unix -*-\15\n\343\201\202\15\n" (32) ";; -*- coding: utf-8-unix -*-\nあ\n" utf-8-dos utf-8-dos t
prefer-utf-8 ";; -*- coding: nosuch -*-\n\343\201\202\n" (28) ";; -*- coding: nosuch -*-\nあ\n" utf-8-unix utf-8-unix t
prefer-utf-8 ";; -*- coding: utf-8 -*-\n\351\n" (27) ";; -*- coding: utf-8 -*-\né\n" iso-latin-1-unix iso-latin-1-unix t
prefer-utf-8 ";; -*- coding: undecided-unix -*-\15\n\244\242\n" (38) ";; -*- coding: undecided-unix -*-\15\n¤¢\n" iso-latin-1-unix iso-latin-1-unix t
prefer-utf-8 ";; -*- coding: raw-text -*-\n\244\242\n" (31) ";; -*- coding: raw-text -*-\n¤¢\n" iso-latin-1-unix iso-latin-1-unix t
prefer-utf-8 ";; -*- coding: no-conversion -*-\15\n\244\242\n" (37) ";; -*- coding: no-conversion -*-\15\n¤¢\n" iso-latin-1-unix iso-latin-1-unix t
prefer-utf-8 ";; -*- coding: iso-2022-jp -*-\n\33$B$\"\33(B\n" (33) ";; -*- coding: iso-2022-jp -*-\nあ\n" iso-2022-7bit-unix iso-2022-7bit-unix t
prefer-utf-8 ";; -*- coding: utf-8-auto -*-\n\343\201\202\n" (32) ";; -*- coding: utf-8-auto -*-\nあ\n" utf-8-unix utf-8-unix t
utf-8 "" (0) "" utf-8 utf-8-unix t
utf-8 "abc" (3) "abc" utf-8 utf-8-unix t
utf-8 "a\nb\n" (4) "a\nb\n" utf-8-unix utf-8-unix t
utf-8 "a\15\nb\15\n" (4) "a\nb\n" utf-8-dos utf-8-dos t
utf-8 "a\15b\15" (4) "a\nb\n" utf-8-mac utf-8-mac t
utf-8 "a\15\nb\nc\15\n" (8) "a\15\nb\nc\15\n" utf-8-unix utf-8-unix t
utf-8 "a\15\nb\15\nc\15\nd\n" (11) "a\15\nb\15\nc\15\nd\n" utf-8-unix utf-8-unix t
utf-8 "a\0b\15\n" (4) "a\0b\n" utf-8-dos utf-8-dos t
utf-8 "\351\0" (2) "\351\0" utf-8 utf-8-unix t
utf-8 "\33$B$\"\33(B\n" (9) "\33$B$\"\33(B\n" utf-8-unix utf-8-unix t
utf-8 "\33a" (2) "\33a" utf-8 utf-8-unix t
utf-8 "\16a" (2) "\16a" utf-8 utf-8-unix t
utf-8 "\343\201\202" (1) "あ" utf-8 utf-8-unix t
utf-8 "\343\201\202\15\n" (2) "あ\n" utf-8-dos utf-8-dos t
utf-8 "\343\201\202\n\351" (3) "あ\n\351" utf-8-unix utf-8-unix t
utf-8 "\343\201\202\343\201" (3) "あ\343\201" utf-8 utf-8-unix t
utf-8 "\357\273\277ab" (3) "﻿ab" utf-8 utf-8-unix t
utf-8 "\357\273\277\343\201\202\n" (3) "﻿あ\n" utf-8-unix utf-8-unix t
utf-8 "\377\376a\0\n\0" (6) "\377\376a\0\n\0" utf-8-unix utf-8-unix t
utf-8 "\376\377\0a\0\15\0\n" (8) "\376\377\0a\0\15\0\n" utf-8-unix utf-8-unix t
utf-8 "\377\376a" (3) "\377\376a" utf-8 utf-8-unix t
utf-8 "\377\376" (2) "\377\376" utf-8 utf-8-unix t
utf-8 "\244\242\15\n" (3) "\244\242\n" utf-8-dos utf-8-dos t
utf-8 "\244\242\244" (3) "\244\242\244" utf-8 utf-8-unix t
utf-8 "\202\240\n" (3) "\202\240\n" utf-8-unix utf-8-unix t
utf-8 "\202" (1) "\202" utf-8 utf-8-unix t
utf-8 "caf\351\15\n" (5) "caf\351\n" utf-8-dos utf-8-dos t
utf-8 "\377" (1) "\377" utf-8 utf-8-unix t
utf-8 "\201\201\n" (3) "\201\201\n" utf-8-unix utf-8-unix t
utf-8 "a\n;; coding: euc-jp\n" (20) "a\n;; coding: euc-jp\n" utf-8-unix utf-8-unix t
utf-8 ";; -*- coding: euc-jp -*-\n\244\242\n" (29) ";; -*- coding: euc-jp -*-\n\244\242\n" utf-8-unix utf-8-unix t
utf-8 ";; -*- coding: euc-jp-dos -*-\15\n\244\242\15\n" (33) ";; -*- coding: euc-jp-dos -*-\n\244\242\n" utf-8-dos utf-8-dos t
utf-8 ";; -*- coding: sjis -*-\n\202\240\n" (27) ";; -*- coding: sjis -*-\n\202\240\n" utf-8-unix utf-8-unix t
utf-8 ";; -*- coding: euc-jp -*-\n\343\201\202\n" (28) ";; -*- coding: euc-jp -*-\nあ\n" utf-8-unix utf-8-unix t
utf-8 ";; -*- coding: utf-8 -*-\n\343\201\202\n" (27) ";; -*- coding: utf-8 -*-\nあ\n" utf-8-unix utf-8-unix t
utf-8 ";; -*- coding: utf-8-unix -*-\15\n\343\201\202\15\n" (32) ";; -*- coding: utf-8-unix -*-\nあ\n" utf-8-dos utf-8-dos t
utf-8 ";; -*- coding: nosuch -*-\n\343\201\202\n" (28) ";; -*- coding: nosuch -*-\nあ\n" utf-8-unix utf-8-unix t
utf-8 ";; -*- coding: utf-8 -*-\n\351\n" (27) ";; -*- coding: utf-8 -*-\n\351\n" utf-8-unix utf-8-unix t
utf-8 ";; -*- coding: undecided-unix -*-\15\n\244\242\n" (38) ";; -*- coding: undecided-unix -*-\15\n\244\242\n" utf-8-unix utf-8-unix t
utf-8 ";; -*- coding: raw-text -*-\n\244\242\n" (31) ";; -*- coding: raw-text -*-\n\244\242\n" utf-8-unix utf-8-unix t
utf-8 ";; -*- coding: no-conversion -*-\15\n\244\242\n" (37) ";; -*- coding: no-conversion -*-\15\n\244\242\n" utf-8-unix utf-8-unix t
utf-8 ";; -*- coding: iso-2022-jp -*-\n\33$B$\"\33(B\n" (40) ";; -*- coding: iso-2022-jp -*-\n\33$B$\"\33(B\n" utf-8-unix utf-8-unix t
utf-8 ";; -*- coding: utf-8-auto -*-\n\343\201\202\n" (32) ";; -*- coding: utf-8-auto -*-\nあ\n" utf-8-unix utf-8-unix t
utf-8-unix "" (0) "" utf-8-unix utf-8-unix t
utf-8-unix "abc" (3) "abc" utf-8-unix utf-8-unix t
utf-8-unix "a\nb\n" (4) "a\nb\n" utf-8-unix utf-8-unix t
utf-8-unix "a\15\nb\15\n" (6) "a\15\nb\15\n" utf-8-unix utf-8-unix t
utf-8-unix "a\15b\15" (4) "a\15b\15" utf-8-unix utf-8-unix t
utf-8-unix "a\15\nb\nc\15\n" (8) "a\15\nb\nc\15\n" utf-8-unix utf-8-unix t
utf-8-unix "a\15\nb\15\nc\15\nd\n" (11) "a\15\nb\15\nc\15\nd\n" utf-8-unix utf-8-unix t
utf-8-unix "a\0b\15\n" (5) "a\0b\15\n" utf-8-unix utf-8-unix t
utf-8-unix "\351\0" (2) "\351\0" utf-8-unix utf-8-unix t
utf-8-unix "\33$B$\"\33(B\n" (9) "\33$B$\"\33(B\n" utf-8-unix utf-8-unix t
utf-8-unix "\33a" (2) "\33a" utf-8-unix utf-8-unix t
utf-8-unix "\16a" (2) "\16a" utf-8-unix utf-8-unix t
utf-8-unix "\343\201\202" (1) "あ" utf-8-unix utf-8-unix t
utf-8-unix "\343\201\202\15\n" (3) "あ\15\n" utf-8-unix utf-8-unix t
utf-8-unix "\343\201\202\n\351" (3) "あ\n\351" utf-8-unix utf-8-unix t
utf-8-unix "\343\201\202\343\201" (3) "あ\343\201" utf-8-unix utf-8-unix t
utf-8-unix "\357\273\277ab" (3) "﻿ab" utf-8-unix utf-8-unix t
utf-8-unix "\357\273\277\343\201\202\n" (3) "﻿あ\n" utf-8-unix utf-8-unix t
utf-8-unix "\377\376a\0\n\0" (6) "\377\376a\0\n\0" utf-8-unix utf-8-unix t
utf-8-unix "\376\377\0a\0\15\0\n" (8) "\376\377\0a\0\15\0\n" utf-8-unix utf-8-unix t
utf-8-unix "\377\376a" (3) "\377\376a" utf-8-unix utf-8-unix t
utf-8-unix "\377\376" (2) "\377\376" utf-8-unix utf-8-unix t
utf-8-unix "\244\242\15\n" (4) "\244\242\15\n" utf-8-unix utf-8-unix t
utf-8-unix "\244\242\244" (3) "\244\242\244" utf-8-unix utf-8-unix t
utf-8-unix "\202\240\n" (3) "\202\240\n" utf-8-unix utf-8-unix t
utf-8-unix "\202" (1) "\202" utf-8-unix utf-8-unix t
utf-8-unix "caf\351\15\n" (6) "caf\351\15\n" utf-8-unix utf-8-unix t
utf-8-unix "\377" (1) "\377" utf-8-unix utf-8-unix t
utf-8-unix "\201\201\n" (3) "\201\201\n" utf-8-unix utf-8-unix t
utf-8-unix "a\n;; coding: euc-jp\n" (20) "a\n;; coding: euc-jp\n" utf-8-unix utf-8-unix t
utf-8-unix ";; -*- coding: euc-jp -*-\n\244\242\n" (29) ";; -*- coding: euc-jp -*-\n\244\242\n" utf-8-unix utf-8-unix t
utf-8-unix ";; -*- coding: euc-jp-dos -*-\15\n\244\242\15\n" (35) ";; -*- coding: euc-jp-dos -*-\15\n\244\242\15\n" utf-8-unix utf-8-unix t
utf-8-unix ";; -*- coding: sjis -*-\n\202\240\n" (27) ";; -*- coding: sjis -*-\n\202\240\n" utf-8-unix utf-8-unix t
utf-8-unix ";; -*- coding: euc-jp -*-\n\343\201\202\n" (28) ";; -*- coding: euc-jp -*-\nあ\n" utf-8-unix utf-8-unix t
utf-8-unix ";; -*- coding: utf-8 -*-\n\343\201\202\n" (27) ";; -*- coding: utf-8 -*-\nあ\n" utf-8-unix utf-8-unix t
utf-8-unix ";; -*- coding: utf-8-unix -*-\15\n\343\201\202\15\n" (34) ";; -*- coding: utf-8-unix -*-\15\nあ\15\n" utf-8-unix utf-8-unix t
utf-8-unix ";; -*- coding: nosuch -*-\n\343\201\202\n" (28) ";; -*- coding: nosuch -*-\nあ\n" utf-8-unix utf-8-unix t
utf-8-unix ";; -*- coding: utf-8 -*-\n\351\n" (27) ";; -*- coding: utf-8 -*-\n\351\n" utf-8-unix utf-8-unix t
utf-8-unix ";; -*- coding: undecided-unix -*-\15\n\244\242\n" (38) ";; -*- coding: undecided-unix -*-\15\n\244\242\n" utf-8-unix utf-8-unix t
utf-8-unix ";; -*- coding: raw-text -*-\n\244\242\n" (31) ";; -*- coding: raw-text -*-\n\244\242\n" utf-8-unix utf-8-unix t
utf-8-unix ";; -*- coding: no-conversion -*-\15\n\244\242\n" (37) ";; -*- coding: no-conversion -*-\15\n\244\242\n" utf-8-unix utf-8-unix t
utf-8-unix ";; -*- coding: iso-2022-jp -*-\n\33$B$\"\33(B\n" (40) ";; -*- coding: iso-2022-jp -*-\n\33$B$\"\33(B\n" utf-8-unix utf-8-unix t
utf-8-unix ";; -*- coding: utf-8-auto -*-\n\343\201\202\n" (32) ";; -*- coding: utf-8-auto -*-\nあ\n" utf-8-unix utf-8-unix t
utf-8-auto "" (0) "" utf-8-auto utf-8-auto-unix t
utf-8-auto "abc" (3) "abc" utf-8 utf-8-unix t
utf-8-auto "a\nb\n" (4) "a\nb\n" utf-8-unix utf-8-unix t
utf-8-auto "a\15\nb\15\n" (4) "a\nb\n" utf-8-dos utf-8-dos t
utf-8-auto "a\15b\15" (4) "a\nb\n" utf-8-mac utf-8-mac t
utf-8-auto "a\15\nb\nc\15\n" (8) "a\15\nb\nc\15\n" utf-8-unix utf-8-unix t
utf-8-auto "a\15\nb\15\nc\15\nd\n" (11) "a\15\nb\15\nc\15\nd\n" utf-8-unix utf-8-unix t
utf-8-auto "a\0b\15\n" (4) "a\0b\n" utf-8-dos utf-8-dos t
utf-8-auto "\351\0" (2) "\351\0" utf-8-auto utf-8-auto-unix t
utf-8-auto "\33$B$\"\33(B\n" (9) "\33$B$\"\33(B\n" utf-8-unix utf-8-unix t
utf-8-auto "\33a" (2) "\33a" utf-8 utf-8-unix t
utf-8-auto "\16a" (2) "\16a" utf-8 utf-8-unix t
utf-8-auto "\343\201\202" (1) "あ" utf-8 utf-8-unix t
utf-8-auto "\343\201\202\15\n" (3) "あ\15\n" utf-8 utf-8-unix t
utf-8-auto "\343\201\202\n\351" (3) "あ\n\351" utf-8-unix utf-8-unix t
utf-8-auto "\343\201\202\343\201" (3) "あ\343\201" utf-8 utf-8-unix t
utf-8-auto "\357\273\277ab" (2) "ab" utf-8-with-signature utf-8-with-signature-unix t
utf-8-auto "\357\273\277\343\201\202\n" (2) "あ\n" utf-8-with-signature-unix utf-8-with-signature-unix t
utf-8-auto "\377\376a\0\n\0" (6) "\377\376a\0\n\0" utf-8-auto-unix utf-8-auto-unix t
utf-8-auto "\376\377\0a\0\15\0\n" (8) "\376\377\0a\0\15\0\n" utf-8-auto-unix utf-8-auto-unix t
utf-8-auto "\377\376a" (3) "\377\376a" utf-8-auto utf-8-auto-unix t
utf-8-auto "\377\376" (2) "\377\376" utf-8-auto utf-8-auto-unix t
utf-8-auto "\244\242\15\n" (3) "\244\242\n" utf-8-auto-dos utf-8-auto-dos t
utf-8-auto "\244\242\244" (3) "\244\242\244" utf-8 utf-8-unix t
utf-8-auto "\202\240\n" (3) "\202\240\n" utf-8-auto-unix utf-8-auto-unix t
utf-8-auto "\202" (1) "\202" utf-8 utf-8-unix t
utf-8-auto "caf\351\15\n" (5) "caf\351\n" utf-8-auto-dos utf-8-auto-dos t
utf-8-auto "\377" (1) "\377" utf-8 utf-8-unix t
utf-8-auto "\201\201\n" (3) "\201\201\n" utf-8-auto-unix utf-8-auto-unix t
utf-8-auto "a\n;; coding: euc-jp\n" (20) "a\n;; coding: euc-jp\n" utf-8-unix utf-8-unix t
utf-8-auto ";; -*- coding: euc-jp -*-\n\244\242\n" (29) ";; -*- coding: euc-jp -*-\n\244\242\n" utf-8-auto-unix utf-8-auto-unix t
utf-8-auto ";; -*- coding: euc-jp-dos -*-\15\n\244\242\15\n" (33) ";; -*- coding: euc-jp-dos -*-\n\244\242\n" utf-8-auto-dos utf-8-auto-dos t
utf-8-auto ";; -*- coding: sjis -*-\n\202\240\n" (27) ";; -*- coding: sjis -*-\n\202\240\n" utf-8-auto-unix utf-8-auto-unix t
utf-8-auto ";; -*- coding: euc-jp -*-\n\343\201\202\n" (28) ";; -*- coding: euc-jp -*-\nあ\n" utf-8-unix utf-8-unix t
utf-8-auto ";; -*- coding: utf-8 -*-\n\343\201\202\n" (27) ";; -*- coding: utf-8 -*-\nあ\n" utf-8-unix utf-8-unix t
utf-8-auto ";; -*- coding: utf-8-unix -*-\15\n\343\201\202\15\n" (32) ";; -*- coding: utf-8-unix -*-\nあ\n" utf-8-dos utf-8-dos t
utf-8-auto ";; -*- coding: nosuch -*-\n\343\201\202\n" (28) ";; -*- coding: nosuch -*-\nあ\n" utf-8-unix utf-8-unix t
utf-8-auto ";; -*- coding: utf-8 -*-\n\351\n" (27) ";; -*- coding: utf-8 -*-\n\351\n" utf-8-auto-unix utf-8-auto-unix t
utf-8-auto ";; -*- coding: undecided-unix -*-\15\n\244\242\n" (38) ";; -*- coding: undecided-unix -*-\15\n\244\242\n" utf-8-auto-unix utf-8-auto-unix t
utf-8-auto ";; -*- coding: raw-text -*-\n\244\242\n" (31) ";; -*- coding: raw-text -*-\n\244\242\n" utf-8-auto-unix utf-8-auto-unix t
utf-8-auto ";; -*- coding: no-conversion -*-\15\n\244\242\n" (37) ";; -*- coding: no-conversion -*-\15\n\244\242\n" utf-8-auto-unix utf-8-auto-unix t
utf-8-auto ";; -*- coding: iso-2022-jp -*-\n\33$B$\"\33(B\n" (40) ";; -*- coding: iso-2022-jp -*-\n\33$B$\"\33(B\n" utf-8-unix utf-8-unix t
utf-8-auto ";; -*- coding: utf-8-auto -*-\n\343\201\202\n" (32) ";; -*- coding: utf-8-auto -*-\nあ\n" utf-8-unix utf-8-unix t
utf-16 "" (0) "" utf-16 utf-16-unix t
utf-16 "abc" (2) "慢c" utf-16 utf-16-unix t
utf-16 "a\nb\n" (2) "愊戊" utf-16 utf-16-unix t
utf-16 "a\15\nb\15\n" (3) "愍੢ഊ" utf-16 utf-16-unix t
utf-16 "a\15b\15" (2) "愍戍" utf-16 utf-16-unix t
utf-16 "a\15\nb\nc\15\n" (4) "愍੢੣ഊ" utf-16 utf-16-unix t
utf-16 "a\15\nb\15\nc\15\nd\n" (6) "愍੢ഊ挍੤\n" utf-16-unix utf-16-unix t
utf-16 "a\0b\15\n" (3) "愀戍\n" utf-16-unix utf-16-unix t
utf-16 "\351\0" (1) "" utf-16 utf-16-unix t
utf-16 "\33$B$\"\33(B\n" (5) "ᬤ䈤∛⡂\n" utf-16-unix utf-16-unix t
utf-16 "\33a" (1) "᭡" utf-16 utf-16-unix t
utf-16 "\16a" (1) "๡" utf-16 utf-16-unix t
utf-16 "\343\201\202" (2) "\202" utf-16 utf-16-unix t
utf-16 "\343\201\202\15\n" (3) "舍\n" utf-16-unix utf-16-unix t
utf-16 "\343\201\202\n\351" (3) "舊\351" utf-16 utf-16-unix t
utf-16 "\343\201\202\343\201" (3) "苣\201" utf-16 utf-16-unix t
utf-16 "\357\273\277ab" (3) "뽡b" utf-16 utf-16-unix t
utf-16 "\357\273\277\343\201\202\n" (4) "뿣膂\n" utf-16-unix utf-16-unix t
utf-16 "\377\376a\0\n\0" (2) "a\n" utf-16le-with-signature-unix utf-16le-with-signature-unix t
utf-16 "\376\377\0a\0\15\0\n" (2) "a\n" utf-16be-with-signature-dos utf-16be-with-signature-dos t
utf-16 "\377\376a" (1) "a" utf-16le-with-signature utf-16le-with-signature-unix t
utf-16 "\377\376" (0) "" utf-16le-with-signature utf-16le-with-signature-unix t
utf-16 "\244\242\15\n" (2) "꒢ഊ" utf-16 utf-16-unix t
utf-16 "\244\242\244" (2) "꒢\244" utf-16 utf-16-unix t
utf-16 "\202\240\n" (2) "芠\n" utf-16-unix utf-16-unix t
utf-16 "\202" (1) "\202" utf-16 utf-16-unix t
utf-16 "caf\351\15\n" (3) "捡曩ഊ" utf-16 utf-16-unix t
utf-16 "\377" (1) "\377" utf-16 utf-16-unix t
utf-16 "\201\201\n" (2) "膁\n" utf-16-unix utf-16-unix t
utf-16 "a\n;; coding: euc-jp\n" (10) "愊㬻⁣潤楮机⁥畣⵪瀊" utf-16 utf-16-unix t
utf-16 ";; -*- coding: euc-jp -*-\n\244\242\n" (15) "㬻‭⨭⁣潤楮机⁥畣⵪瀠⴪ⴊ꒢\n" utf-16-unix utf-16-unix t
utf-16 ";; -*- coding: euc-jp-dos -*-\15\n\244\242\15\n" (18) "㬻‭⨭⁣潤楮机⁥畣⵪瀭摯猠⴪ⴍતꈍ\n" utf-16-unix utf-16-unix t
utf-16 ";; -*- coding: sjis -*-\n\202\240\n" (14) "㬻‭⨭⁣潤楮机⁳橩猠⴪ⴊ芠\n" utf-16-unix utf-16-unix t
utf-16 ";; -*- coding: euc-jp -*-\n\343\201\202\n" (15) "㬻‭⨭⁣潤楮机⁥畣⵪瀠⴪ⴊ舊" utf-16 utf-16-unix t
utf-16 ";; -*- coding: utf-8 -*-\n\343\201\202\n" (15) "㬻‭⨭⁣潤楮机⁵瑦ⴸ‭⨭ૣ膂\n" utf-16-unix utf-16-unix t
utf-16 ";; -*- coding: utf-8-unix -*-\15\n\343\201\202\15\n" (18) "㬻‭⨭⁣潤楮机⁵瑦ⴸ⵵湩砠⴪ⴍૣ膂ഊ" utf-16 utf-16-unix t
utf-16 ";; -*- coding: nosuch -*-\n\343\201\202\n" (15) "㬻‭⨭⁣潤楮机⁮潳畣栠⴪ⴊ舊" utf-16 utf-16-unix t
utf-16 ";; -*- coding: utf-8 -*-\n\351\n" (14) "㬻‭⨭⁣潤楮机⁵瑦ⴸ‭⨭૩\n" utf-16-unix utf-16-unix t
utf-16 ";; -*- coding: undecided-unix -*-\15\n\244\242\n" (19) "㬻‭⨭⁣潤楮机⁵湤散楤敤⵵湩砠⴪ⴍતꈊ" utf-16 utf-16-unix t
utf-16 ";; -*- coding: raw-text -*-\n\244\242\n" (16) "㬻‭⨭⁣潤楮机⁲慷⵴數琠⴪ⴊ꒢\n" utf-16-unix utf-16-unix t
utf-16 ";; -*- coding: no-conversion -*-\15\n\244\242\n" (19) "㬻‭⨭⁣潤楮机⁮漭捯湶敲獩潮‭⨭ഊ꒢\n" utf-16-unix utf-16-unix t
utf-16 ";; -*- coding: iso-2022-jp -*-\n\33$B$\"\33(B\n" (20) "㬻‭⨭⁣潤楮机⁩獯ⴲ〲㈭橰‭⨭ਛ⑂␢ᬨ䈊" utf-16 utf-16-unix t
utf-16 ";; -*- coding: utf-8-auto -*-\n\343\201\202\n" (17) "㬻‭⨭⁣潤楮机⁵瑦ⴸⵡ畴漠⴪ⴊ舊" utf-16 utf-16-unix t
euc-jp "" (0) "" euc-jp japanese-iso-8bit-unix t
euc-jp "abc" (3) "abc" euc-jp japanese-iso-8bit-unix t
euc-jp "a\nb\n" (4) "a\nb\n" japanese-iso-8bit-unix japanese-iso-8bit-unix t
euc-jp "a\15\nb\15\n" (4) "a\nb\n" japanese-iso-8bit-dos japanese-iso-8bit-dos t
euc-jp "a\15b\15" (4) "a\nb\n" japanese-iso-8bit-mac japanese-iso-8bit-mac t
euc-jp "a\15\nb\nc\15\n" (8) "a\15\nb\nc\15\n" japanese-iso-8bit-unix japanese-iso-8bit-unix t
euc-jp "a\15\nb\15\nc\15\nd\n" (11) "a\15\nb\15\nc\15\nd\n" japanese-iso-8bit-unix japanese-iso-8bit-unix t
euc-jp "a\0b\15\n" (4) "a\0b\n" japanese-iso-8bit-dos japanese-iso-8bit-dos t
euc-jp "\351\0" (2) "\351\0" euc-jp japanese-iso-8bit-unix t
euc-jp "\33$B$\"\33(B\n" (9) "\33$B$\"\33(B\n" japanese-iso-8bit-unix japanese-iso-8bit-unix t
euc-jp "\33a" (2) "\33a" euc-jp japanese-iso-8bit-unix t
euc-jp "\16a" (2) "\16a" euc-jp japanese-iso-8bit-unix t
euc-jp "\343\201\202" (3) "\343\201\202" euc-jp japanese-iso-8bit-unix t
euc-jp "\343\201\202\15\n" (4) "\343\201\202\n" japanese-iso-8bit-dos japanese-iso-8bit-dos t
euc-jp "\343\201\202\n\351" (5) "\343\201\202\n\351" japanese-iso-8bit-unix japanese-iso-8bit-unix t
euc-jp "\343\201\202\343\201" (5) "\343\201\202\343\201" euc-jp japanese-iso-8bit-unix t
euc-jp "\357\273\277ab" (4) "鏤\277ab" euc-jp japanese-iso-8bit-unix t
euc-jp "\357\273\277\343\201\202\n" (5) "鏤帥\201\202\n" japanese-iso-8bit-unix japanese-iso-8bit-unix t
euc-jp "\377\376a\0\n\0" (6) "\377\376a\0\n\0" japanese-iso-8bit-unix japanese-iso-8bit-unix t
euc-jp "\376\377\0a\0\15\0\n" (8) "\376\377\0a\0\15\0\n" japanese-iso-8bit-unix japanese-iso-8bit-unix t
euc-jp "\377\376a" (3) "\377\376a" euc-jp japanese-iso-8bit-unix t
euc-jp "\377\376" (2) "\377\376" euc-jp japanese-iso-8bit-unix t
euc-jp "\244\242\15\n" (2) "あ\n" japanese-iso-8bit-dos japanese-iso-8bit-dos t
euc-jp "\244\242\244" (2) "あ\244" euc-jp japanese-iso-8bit-unix t
euc-jp "\202\240\n" (3) "\202\240\n" japanese-iso-8bit-unix japanese-iso-8bit-unix t
euc-jp "\202" (1) "\202" euc-jp japanese-iso-8bit-unix t
euc-jp "caf\351\15\n" (5) "caf\351\n" japanese-iso-8bit-dos japanese-iso-8bit-dos t
euc-jp "\377" (1) "\377" euc-jp japanese-iso-8bit-unix t
euc-jp "\201\201\n" (3) "\201\201\n" japanese-iso-8bit-unix japanese-iso-8bit-unix t
euc-jp "a\n;; coding: euc-jp\n" (20) "a\n;; coding: euc-jp\n" japanese-iso-8bit-unix japanese-iso-8bit-unix t
euc-jp ";; -*- coding: euc-jp -*-\n\244\242\n" (28) ";; -*- coding: euc-jp -*-\nあ\n" japanese-iso-8bit-unix japanese-iso-8bit-unix t
euc-jp ";; -*- coding: euc-jp-dos -*-\15\n\244\242\15\n" (32) ";; -*- coding: euc-jp-dos -*-\nあ\n" japanese-iso-8bit-dos japanese-iso-8bit-dos t
euc-jp ";; -*- coding: sjis -*-\n\202\240\n" (27) ";; -*- coding: sjis -*-\n\202\240\n" japanese-iso-8bit-unix japanese-iso-8bit-unix t
euc-jp ";; -*- coding: euc-jp -*-\n\343\201\202\n" (30) ";; -*- coding: euc-jp -*-\n\343\201\202\n" japanese-iso-8bit-unix japanese-iso-8bit-unix t
euc-jp ";; -*- coding: utf-8 -*-\n\343\201\202\n" (29) ";; -*- coding: utf-8 -*-\n\343\201\202\n" japanese-iso-8bit-unix japanese-iso-8bit-unix t
euc-jp ";; -*- coding: utf-8-unix -*-\15\n\343\201\202\15\n" (34) ";; -*- coding: utf-8-unix -*-\n\343\201\202\n" japanese-iso-8bit-dos japanese-iso-8bit-dos t
euc-jp ";; -*- coding: nosuch -*-\n\343\201\202\n" (30) ";; -*- coding: nosuch -*-\n\343\201\202\n" japanese-iso-8bit-unix japanese-iso-8bit-unix t
euc-jp ";; -*- coding: utf-8 -*-\n\351\n" (27) ";; -*- coding: utf-8 -*-\n\351\n" japanese-iso-8bit-unix japanese-iso-8bit-unix t
euc-jp ";; -*- coding: undecided-unix -*-\15\n\244\242\n" (37) ";; -*- coding: undecided-unix -*-\15\nあ\n" japanese-iso-8bit-unix japanese-iso-8bit-unix t
euc-jp ";; -*- coding: raw-text -*-\n\244\242\n" (30) ";; -*- coding: raw-text -*-\nあ\n" japanese-iso-8bit-unix japanese-iso-8bit-unix t
euc-jp ";; -*- coding: no-conversion -*-\15\n\244\242\n" (36) ";; -*- coding: no-conversion -*-\15\nあ\n" japanese-iso-8bit-unix japanese-iso-8bit-unix t
euc-jp ";; -*- coding: iso-2022-jp -*-\n\33$B$\"\33(B\n" (40) ";; -*- coding: iso-2022-jp -*-\n\33$B$\"\33(B\n" japanese-iso-8bit-unix japanese-iso-8bit-unix t
euc-jp ";; -*- coding: utf-8-auto -*-\n\343\201\202\n" (34) ";; -*- coding: utf-8-auto -*-\n\343\201\202\n" japanese-iso-8bit-unix japanese-iso-8bit-unix t
sjis-dos "" (0) "" sjis-dos japanese-shift-jis-dos t
sjis-dos "abc" (3) "abc" sjis-dos japanese-shift-jis-dos t
sjis-dos "a\nb\n" (4) "a\nb\n" sjis-dos japanese-shift-jis-dos t
sjis-dos "a\15\nb\15\n" (4) "a\nb\n" sjis-dos japanese-shift-jis-dos t
sjis-dos "a\15b\15" (4) "a\15b\15" sjis-dos japanese-shift-jis-dos t
sjis-dos "a\15\nb\nc\15\n" (6) "a\nb\nc\n" sjis-dos japanese-shift-jis-dos t
sjis-dos "a\15\nb\15\nc\15\nd\n" (8) "a\nb\nc\nd\n" sjis-dos japanese-shift-jis-dos t
sjis-dos "a\0b\15\n" (4) "a\0b\n" sjis-dos japanese-shift-jis-dos t
sjis-dos "\351\0" (2) "\351\0" sjis-dos japanese-shift-jis-dos t
sjis-dos "\33$B$\"\33(B\n" (9) "\33$B$\"\33(B\n" sjis-dos japanese-shift-jis-dos t
sjis-dos "\33a" (2) "\33a" sjis-dos japanese-shift-jis-dos t
sjis-dos "\16a" (2) "\16a" sjis-dos japanese-shift-jis-dos t
sjis-dos "\343\201\202" (2) "縺\202" sjis-dos japanese-shift-jis-dos t
sjis-dos "\343\201\202\15\n" (3) "縺\202\n" sjis-dos japanese-shift-jis-dos t
sjis-dos "\343\201\202\n\351" (4) "縺\202\n\351" sjis-dos japanese-shift-jis-dos t
sjis-dos "\343\201\202\343\201" (3) "縺ゅ\201" sjis-dos japanese-shift-jis-dos t
sjis-dos "\357\273\277ab" (4) "����ｿab" sjis-dos japanese-shift-jis-dos t
sjis-dos "\357\273\277\343\201\202\n" (5) "����ｿ縺\202\n" sjis-dos japanese-shift-jis-dos t
sjis-dos "\377\376a\0\n\0" (6) "\377\376a\0\n\0" sjis-dos japanese-shift-jis-dos t
sjis-dos "\376\377\0a\0\15\0\n" (8) "\376\377\0a\0\15\0\n" sjis-dos japanese-shift-jis-dos t
sjis-dos "\377\376a" (3) "\377\376a" sjis-dos japanese-shift-jis-dos t
sjis-dos "\377\376" (2) "\377\376" sjis-dos japanese-shift-jis-dos t
sjis-dos "\244\242\15\n" (3) "､｢\n" sjis-dos japanese-shift-jis-dos t
sjis-dos "\244\242\244" (3) "､｢､" sjis-dos japanese-shift-jis-dos t
sjis-dos "\202\240\n" (2) "あ\n" sjis-dos japanese-shift-jis-dos t
sjis-dos "\202" (1) "\202" sjis-dos japanese-shift-jis-dos t
sjis-dos "caf\351\15\n" (5) "caf\351\n" sjis-dos japanese-shift-jis-dos t
sjis-dos "\377" (1) "\377" sjis-dos japanese-shift-jis-dos t
sjis-dos "\201\201\n" (2) "＝\n" sjis-dos japanese-shift-jis-dos t
sjis-dos "a\n;; coding: euc-jp\n" (20) "a\n;; coding: euc-jp\n" sjis-dos japanese-shift-jis-dos t
sjis-dos ";; -*- coding: euc-jp -*-\n\244\242\n" (29) ";; -*- coding: euc-jp -*-\n､｢\n" sjis-dos japanese-shift-jis-dos t
sjis-dos ";; -*- coding: euc-jp-dos -*-\15\n\244\242\15\n" (33) ";; -*- coding: euc-jp-dos -*-\n､｢\n" sjis-dos japanese-shift-jis-dos t
sjis-dos ";; -*- coding: sjis -*-\n\202\240\n" (26) ";; -*- coding: sjis -*-\nあ\n" sjis-dos japanese-shift-jis-dos t
sjis-dos ";; -*- coding: euc-jp -*-\n\343\201\202\n" (29) ";; -*- coding: euc-jp -*-\n縺\202\n" sjis-dos japanese-shift-jis-dos t
sjis-dos ";; -*- coding: utf-8 -*-\n\343\201\202\n" (28) ";; -*- coding: utf-8 -*-\n縺\202\n" sjis-dos japanese-shift-jis-dos t
sjis-dos ";; -*- coding: utf-8-unix -*-\15\n\343\201\202\15\n" (33) ";; -*- coding: utf-8-unix -*-\n縺\202\n" sjis-dos japanese-shift-jis-dos t
sjis-dos ";; -*- coding: nosuch -*-\n\343\201\202\n" (29) ";; -*- coding: nosuch -*-\n縺\202\n" sjis-dos japanese-shift-jis-dos t
sjis-dos ";; -*- coding: utf-8 -*-\n\351\n" (27) ";; -*- coding: utf-8 -*-\n\351\n" sjis-dos japanese-shift-jis-dos t
sjis-dos ";; -*- coding: undecided-unix -*-\15\n\244\242\n" (37) ";; -*- coding: undecided-unix -*-\n､｢\n" sjis-dos japanese-shift-jis-dos t
sjis-dos ";; -*- coding: raw-text -*-\n\244\242\n" (31) ";; -*- coding: raw-text -*-\n､｢\n" sjis-dos japanese-shift-jis-dos t
sjis-dos ";; -*- coding: no-conversion -*-\15\n\244\242\n" (36) ";; -*- coding: no-conversion -*-\n､｢\n" sjis-dos japanese-shift-jis-dos t
sjis-dos ";; -*- coding: iso-2022-jp -*-\n\33$B$\"\33(B\n" (40) ";; -*- coding: iso-2022-jp -*-\n\33$B$\"\33(B\n" sjis-dos japanese-shift-jis-dos t
sjis-dos ";; -*- coding: utf-8-auto -*-\n\343\201\202\n" (33) ";; -*- coding: utf-8-auto -*-\n縺\202\n" sjis-dos japanese-shift-jis-dos t
raw-text "" (0) "" raw-text raw-text-unix t
raw-text "abc" (3) "abc" raw-text raw-text-unix t
raw-text "a\nb\n" (4) "a\nb\n" raw-text-unix raw-text-unix t
raw-text "a\15\nb\15\n" (4) "a\nb\n" raw-text-dos raw-text-dos t
raw-text "a\15b\15" (4) "a\nb\n" raw-text-mac raw-text-mac t
raw-text "a\15\nb\nc\15\n" (8) "a\15\nb\nc\15\n" raw-text-unix raw-text-unix t
raw-text "a\15\nb\15\nc\15\nd\n" (11) "a\15\nb\15\nc\15\nd\n" raw-text-unix raw-text-unix t
raw-text "a\0b\15\n" (4) "a\0b\n" raw-text-dos raw-text-dos t
raw-text "\351\0" (2) "\351\0" raw-text raw-text-unix t
raw-text "\33$B$\"\33(B\n" (9) "\33$B$\"\33(B\n" raw-text-unix raw-text-unix t
raw-text "\33a" (2) "\33a" raw-text raw-text-unix t
raw-text "\16a" (2) "\16a" raw-text raw-text-unix t
raw-text "\343\201\202" (3) "\343\201\202" raw-text raw-text-unix t
raw-text "\343\201\202\15\n" (4) "\343\201\202\n" raw-text-dos raw-text-dos t
raw-text "\343\201\202\n\351" (5) "\343\201\202\n\351" raw-text-unix raw-text-unix t
raw-text "\343\201\202\343\201" (5) "\343\201\202\343\201" raw-text raw-text-unix t
raw-text "\357\273\277ab" (5) "\357\273\277ab" raw-text raw-text-unix t
raw-text "\357\273\277\343\201\202\n" (7) "\357\273\277\343\201\202\n" raw-text-unix raw-text-unix t
raw-text "\377\376a\0\n\0" (6) "\377\376a\0\n\0" raw-text-unix raw-text-unix t
raw-text "\376\377\0a\0\15\0\n" (8) "\376\377\0a\0\15\0\n" raw-text-unix raw-text-unix t
raw-text "\377\376a" (3) "\377\376a" raw-text raw-text-unix t
raw-text "\377\376" (2) "\377\376" raw-text raw-text-unix t
raw-text "\244\242\15\n" (3) "\244\242\n" raw-text-dos raw-text-dos t
raw-text "\244\242\244" (3) "\244\242\244" raw-text raw-text-unix t
raw-text "\202\240\n" (3) "\202\240\n" raw-text-unix raw-text-unix t
raw-text "\202" (1) "\202" raw-text raw-text-unix t
raw-text "caf\351\15\n" (5) "caf\351\n" raw-text-dos raw-text-dos t
raw-text "\377" (1) "\377" raw-text raw-text-unix t
raw-text "\201\201\n" (3) "\201\201\n" raw-text-unix raw-text-unix t
raw-text "a\n;; coding: euc-jp\n" (20) "a\n;; coding: euc-jp\n" raw-text-unix raw-text-unix t
raw-text ";; -*- coding: euc-jp -*-\n\244\242\n" (29) ";; -*- coding: euc-jp -*-\n\244\242\n" raw-text-unix raw-text-unix t
raw-text ";; -*- coding: euc-jp-dos -*-\15\n\244\242\15\n" (33) ";; -*- coding: euc-jp-dos -*-\n\244\242\n" raw-text-dos raw-text-dos t
raw-text ";; -*- coding: sjis -*-\n\202\240\n" (27) ";; -*- coding: sjis -*-\n\202\240\n" raw-text-unix raw-text-unix t
raw-text ";; -*- coding: euc-jp -*-\n\343\201\202\n" (30) ";; -*- coding: euc-jp -*-\n\343\201\202\n" raw-text-unix raw-text-unix t
raw-text ";; -*- coding: utf-8 -*-\n\343\201\202\n" (29) ";; -*- coding: utf-8 -*-\n\343\201\202\n" raw-text-unix raw-text-unix t
raw-text ";; -*- coding: utf-8-unix -*-\15\n\343\201\202\15\n" (34) ";; -*- coding: utf-8-unix -*-\n\343\201\202\n" raw-text-dos raw-text-dos t
raw-text ";; -*- coding: nosuch -*-\n\343\201\202\n" (30) ";; -*- coding: nosuch -*-\n\343\201\202\n" raw-text-unix raw-text-unix t
raw-text ";; -*- coding: utf-8 -*-\n\351\n" (27) ";; -*- coding: utf-8 -*-\n\351\n" raw-text-unix raw-text-unix t
raw-text ";; -*- coding: undecided-unix -*-\15\n\244\242\n" (38) ";; -*- coding: undecided-unix -*-\15\n\244\242\n" raw-text-unix raw-text-unix t
raw-text ";; -*- coding: raw-text -*-\n\244\242\n" (31) ";; -*- coding: raw-text -*-\n\244\242\n" raw-text-unix raw-text-unix t
raw-text ";; -*- coding: no-conversion -*-\15\n\244\242\n" (37) ";; -*- coding: no-conversion -*-\15\n\244\242\n" raw-text-unix raw-text-unix t
raw-text ";; -*- coding: iso-2022-jp -*-\n\33$B$\"\33(B\n" (40) ";; -*- coding: iso-2022-jp -*-\n\33$B$\"\33(B\n" raw-text-unix raw-text-unix t
raw-text ";; -*- coding: utf-8-auto -*-\n\343\201\202\n" (34) ";; -*- coding: utf-8-auto -*-\n\343\201\202\n" raw-text-unix raw-text-unix t
raw-text-dos "" (0) "" raw-text-dos raw-text-dos t
raw-text-dos "abc" (3) "abc" raw-text-dos raw-text-dos t
raw-text-dos "a\nb\n" (4) "a\nb\n" raw-text-dos raw-text-dos t
raw-text-dos "a\15\nb\15\n" (4) "a\nb\n" raw-text-dos raw-text-dos t
raw-text-dos "a\15b\15" (4) "a\15b\15" raw-text-dos raw-text-dos t
raw-text-dos "a\15\nb\nc\15\n" (6) "a\nb\nc\n" raw-text-dos raw-text-dos t
raw-text-dos "a\15\nb\15\nc\15\nd\n" (8) "a\nb\nc\nd\n" raw-text-dos raw-text-dos t
raw-text-dos "a\0b\15\n" (4) "a\0b\n" raw-text-dos raw-text-dos t
raw-text-dos "\351\0" (2) "\351\0" raw-text-dos raw-text-dos t
raw-text-dos "\33$B$\"\33(B\n" (9) "\33$B$\"\33(B\n" raw-text-dos raw-text-dos t
raw-text-dos "\33a" (2) "\33a" raw-text-dos raw-text-dos t
raw-text-dos "\16a" (2) "\16a" raw-text-dos raw-text-dos t
raw-text-dos "\343\201\202" (3) "\343\201\202" raw-text-dos raw-text-dos t
raw-text-dos "\343\201\202\15\n" (4) "\343\201\202\n" raw-text-dos raw-text-dos t
raw-text-dos "\343\201\202\n\351" (5) "\343\201\202\n\351" raw-text-dos raw-text-dos t
raw-text-dos "\343\201\202\343\201" (5) "\343\201\202\343\201" raw-text-dos raw-text-dos t
raw-text-dos "\357\273\277ab" (5) "\357\273\277ab" raw-text-dos raw-text-dos t
raw-text-dos "\357\273\277\343\201\202\n" (7) "\357\273\277\343\201\202\n" raw-text-dos raw-text-dos t
raw-text-dos "\377\376a\0\n\0" (6) "\377\376a\0\n\0" raw-text-dos raw-text-dos t
raw-text-dos "\376\377\0a\0\15\0\n" (8) "\376\377\0a\0\15\0\n" raw-text-dos raw-text-dos t
raw-text-dos "\377\376a" (3) "\377\376a" raw-text-dos raw-text-dos t
raw-text-dos "\377\376" (2) "\377\376" raw-text-dos raw-text-dos t
raw-text-dos "\244\242\15\n" (3) "\244\242\n" raw-text-dos raw-text-dos t
raw-text-dos "\244\242\244" (3) "\244\242\244" raw-text-dos raw-text-dos t
raw-text-dos "\202\240\n" (3) "\202\240\n" raw-text-dos raw-text-dos t
raw-text-dos "\202" (1) "\202" raw-text-dos raw-text-dos t
raw-text-dos "caf\351\15\n" (5) "caf\351\n" raw-text-dos raw-text-dos t
raw-text-dos "\377" (1) "\377" raw-text-dos raw-text-dos t
raw-text-dos "\201\201\n" (3) "\201\201\n" raw-text-dos raw-text-dos t
raw-text-dos "a\n;; coding: euc-jp\n" (20) "a\n;; coding: euc-jp\n" raw-text-dos raw-text-dos t
raw-text-dos ";; -*- coding: euc-jp -*-\n\244\242\n" (29) ";; -*- coding: euc-jp -*-\n\244\242\n" raw-text-dos raw-text-dos t
raw-text-dos ";; -*- coding: euc-jp-dos -*-\15\n\244\242\15\n" (33) ";; -*- coding: euc-jp-dos -*-\n\244\242\n" raw-text-dos raw-text-dos t
raw-text-dos ";; -*- coding: sjis -*-\n\202\240\n" (27) ";; -*- coding: sjis -*-\n\202\240\n" raw-text-dos raw-text-dos t
raw-text-dos ";; -*- coding: euc-jp -*-\n\343\201\202\n" (30) ";; -*- coding: euc-jp -*-\n\343\201\202\n" raw-text-dos raw-text-dos t
raw-text-dos ";; -*- coding: utf-8 -*-\n\343\201\202\n" (29) ";; -*- coding: utf-8 -*-\n\343\201\202\n" raw-text-dos raw-text-dos t
raw-text-dos ";; -*- coding: utf-8-unix -*-\15\n\343\201\202\15\n" (34) ";; -*- coding: utf-8-unix -*-\n\343\201\202\n" raw-text-dos raw-text-dos t
raw-text-dos ";; -*- coding: nosuch -*-\n\343\201\202\n" (30) ";; -*- coding: nosuch -*-\n\343\201\202\n" raw-text-dos raw-text-dos t
raw-text-dos ";; -*- coding: utf-8 -*-\n\351\n" (27) ";; -*- coding: utf-8 -*-\n\351\n" raw-text-dos raw-text-dos t
raw-text-dos ";; -*- coding: undecided-unix -*-\15\n\244\242\n" (37) ";; -*- coding: undecided-unix -*-\n\244\242\n" raw-text-dos raw-text-dos t
raw-text-dos ";; -*- coding: raw-text -*-\n\244\242\n" (31) ";; -*- coding: raw-text -*-\n\244\242\n" raw-text-dos raw-text-dos t
raw-text-dos ";; -*- coding: no-conversion -*-\15\n\244\242\n" (36) ";; -*- coding: no-conversion -*-\n\244\242\n" raw-text-dos raw-text-dos t
raw-text-dos ";; -*- coding: iso-2022-jp -*-\n\33$B$\"\33(B\n" (40) ";; -*- coding: iso-2022-jp -*-\n\33$B$\"\33(B\n" raw-text-dos raw-text-dos t
raw-text-dos ";; -*- coding: utf-8-auto -*-\n\343\201\202\n" (34) ";; -*- coding: utf-8-auto -*-\n\343\201\202\n" raw-text-dos raw-text-dos t
no-conversion "" (0) "" no-conversion no-conversion t
no-conversion "abc" (3) "abc" no-conversion no-conversion t
no-conversion "a\nb\n" (4) "a\nb\n" no-conversion no-conversion t
no-conversion "a\15\nb\15\n" (6) "a\15\nb\15\n" no-conversion no-conversion t
no-conversion "a\15b\15" (4) "a\15b\15" no-conversion no-conversion t
no-conversion "a\15\nb\nc\15\n" (8) "a\15\nb\nc\15\n" no-conversion no-conversion t
no-conversion "a\15\nb\15\nc\15\nd\n" (11) "a\15\nb\15\nc\15\nd\n" no-conversion no-conversion t
no-conversion "a\0b\15\n" (5) "a\0b\15\n" no-conversion no-conversion t
no-conversion "\351\0" (2) "\351\0" no-conversion no-conversion t
no-conversion "\33$B$\"\33(B\n" (9) "\33$B$\"\33(B\n" no-conversion no-conversion t
no-conversion "\33a" (2) "\33a" no-conversion no-conversion t
no-conversion "\16a" (2) "\16a" no-conversion no-conversion t
no-conversion "\343\201\202" (3) "\343\201\202" no-conversion no-conversion t
no-conversion "\343\201\202\15\n" (5) "\343\201\202\15\n" no-conversion no-conversion t
no-conversion "\343\201\202\n\351" (5) "\343\201\202\n\351" no-conversion no-conversion t
no-conversion "\343\201\202\343\201" (5) "\343\201\202\343\201" no-conversion no-conversion t
no-conversion "\357\273\277ab" (5) "\357\273\277ab" no-conversion no-conversion t
no-conversion "\357\273\277\343\201\202\n" (7) "\357\273\277\343\201\202\n" no-conversion no-conversion t
no-conversion "\377\376a\0\n\0" (6) "\377\376a\0\n\0" no-conversion no-conversion t
no-conversion "\376\377\0a\0\15\0\n" (8) "\376\377\0a\0\15\0\n" no-conversion no-conversion t
no-conversion "\377\376a" (3) "\377\376a" no-conversion no-conversion t
no-conversion "\377\376" (2) "\377\376" no-conversion no-conversion t
no-conversion "\244\242\15\n" (4) "\244\242\15\n" no-conversion no-conversion t
no-conversion "\244\242\244" (3) "\244\242\244" no-conversion no-conversion t
no-conversion "\202\240\n" (3) "\202\240\n" no-conversion no-conversion t
no-conversion "\202" (1) "\202" no-conversion no-conversion t
no-conversion "caf\351\15\n" (6) "caf\351\15\n" no-conversion no-conversion t
no-conversion "\377" (1) "\377" no-conversion no-conversion t
no-conversion "\201\201\n" (3) "\201\201\n" no-conversion no-conversion t
no-conversion "a\n;; coding: euc-jp\n" (20) "a\n;; coding: euc-jp\n" no-conversion no-conversion t
no-conversion ";; -*- coding: euc-jp -*-\n\244\242\n" (29) ";; -*- coding: euc-jp -*-\n\244\242\n" no-conversion no-conversion t
no-conversion ";; -*- coding: euc-jp-dos -*-\15\n\244\242\15\n" (35) ";; -*- coding: euc-jp-dos -*-\15\n\244\242\15\n" no-conversion no-conversion t
no-conversion ";; -*- coding: sjis -*-\n\202\240\n" (27) ";; -*- coding: sjis -*-\n\202\240\n" no-conversion no-conversion t
no-conversion ";; -*- coding: euc-jp -*-\n\343\201\202\n" (30) ";; -*- coding: euc-jp -*-\n\343\201\202\n" no-conversion no-conversion t
no-conversion ";; -*- coding: utf-8 -*-\n\343\201\202\n" (29) ";; -*- coding: utf-8 -*-\n\343\201\202\n" no-conversion no-conversion t
no-conversion ";; -*- coding: utf-8-unix -*-\15\n\343\201\202\15\n" (36) ";; -*- coding: utf-8-unix -*-\15\n\343\201\202\15\n" no-conversion no-conversion t
no-conversion ";; -*- coding: nosuch -*-\n\343\201\202\n" (30) ";; -*- coding: nosuch -*-\n\343\201\202\n" no-conversion no-conversion t
no-conversion ";; -*- coding: utf-8 -*-\n\351\n" (27) ";; -*- coding: utf-8 -*-\n\351\n" no-conversion no-conversion t
no-conversion ";; -*- coding: undecided-unix -*-\15\n\244\242\n" (38) ";; -*- coding: undecided-unix -*-\15\n\244\242\n" no-conversion no-conversion t
no-conversion ";; -*- coding: raw-text -*-\n\244\242\n" (31) ";; -*- coding: raw-text -*-\n\244\242\n" no-conversion no-conversion t
no-conversion ";; -*- coding: no-conversion -*-\15\n\244\242\n" (37) ";; -*- coding: no-conversion -*-\15\n\244\242\n" no-conversion no-conversion t
no-conversion ";; -*- coding: iso-2022-jp -*-\n\33$B$\"\33(B\n" (40) ";; -*- coding: iso-2022-jp -*-\n\33$B$\"\33(B\n" no-conversion no-conversion t
no-conversion ";; -*- coding: utf-8-auto -*-\n\343\201\202\n" (34) ";; -*- coding: utf-8-auto -*-\n\343\201\202\n" no-conversion no-conversion t
iso-latin-1 "" (0) "" iso-latin-1 iso-latin-1-unix t
iso-latin-1 "abc" (3) "abc" iso-latin-1 iso-latin-1-unix t
iso-latin-1 "a\nb\n" (4) "a\nb\n" iso-latin-1-unix iso-latin-1-unix t
iso-latin-1 "a\15\nb\15\n" (4) "a\nb\n" iso-latin-1-dos iso-latin-1-dos t
iso-latin-1 "a\15b\15" (4) "a\nb\n" iso-latin-1-mac iso-latin-1-mac t
iso-latin-1 "a\15\nb\nc\15\n" (8) "a\15\nb\nc\15\n" iso-latin-1-unix iso-latin-1-unix t
iso-latin-1 "a\15\nb\15\nc\15\nd\n" (11) "a\15\nb\15\nc\15\nd\n" iso-latin-1-unix iso-latin-1-unix t
iso-latin-1 "a\0b\15\n" (4) "a\0b\n" iso-latin-1-dos iso-latin-1-dos t
iso-latin-1 "\351\0" (2) "é\0" iso-latin-1 iso-latin-1-unix t
iso-latin-1 "\33$B$\"\33(B\n" (9) "\33$B$\"\33(B\n" iso-latin-1-unix iso-latin-1-unix t
iso-latin-1 "\33a" (2) "\33a" iso-latin-1 iso-latin-1-unix t
iso-latin-1 "\16a" (2) "\16a" iso-latin-1 iso-latin-1-unix t
iso-latin-1 "\343\201\202" (3) "ã" iso-latin-1 iso-latin-1-unix t
iso-latin-1 "\343\201\202\15\n" (4) "ã\n" iso-latin-1-dos iso-latin-1-dos t
iso-latin-1 "\343\201\202\n\351" (5) "ã\né" iso-latin-1-unix iso-latin-1-unix t
iso-latin-1 "\343\201\202\343\201" (5) "ãã" iso-latin-1 iso-latin-1-unix t
iso-latin-1 "\357\273\277ab" (5) "ï»¿ab" iso-latin-1 iso-latin-1-unix t
iso-latin-1 "\357\273\277\343\201\202\n" (7) "ï»¿ã\n" iso-latin-1-unix iso-latin-1-unix t
iso-latin-1 "\377\376a\0\n\0" (6) "ÿþa\0\n\0" iso-latin-1-unix iso-latin-1-unix t
iso-latin-1 "\376\377\0a\0\15\0\n" (8) "þÿ\0a\0\15\0\n" iso-latin-1-unix iso-latin-1-unix t
iso-latin-1 "\377\376a" (3) "ÿþa" iso-latin-1 iso-latin-1-unix t
iso-latin-1 "\377\376" (2) "ÿþ" iso-latin-1 iso-latin-1-unix t
iso-latin-1 "\244\242\15\n" (3) "¤¢\n" iso-latin-1-dos iso-latin-1-dos t
iso-latin-1 "\244\242\244" (3) "¤¢¤" iso-latin-1 iso-latin-1-unix t
iso-latin-1 "\202\240\n" (3) " \n" iso-latin-1-unix iso-latin-1-unix t
iso-latin-1 "\202" (1) "" iso-latin-1 iso-latin-1-unix t
iso-latin-1 "caf\351\15\n" (5) "café\n" iso-latin-1-dos iso-latin-1-dos t
iso-latin-1 "\377" (1) "ÿ" iso-latin-1 iso-latin-1-unix t
iso-latin-1 "\201\201\n" (3) "\n" iso-latin-1-unix iso-latin-1-unix t
iso-latin-1 "a\n;; coding: euc-jp\n" (20) "a\n;; coding: euc-jp\n" iso-latin-1-unix iso-latin-1-unix t
iso-latin-1 ";; -*- coding: euc-jp -*-\n\244\242\n" (29) ";; -*- coding: euc-jp -*-\n¤¢\n" iso-latin-1-unix iso-latin-1-unix t
iso-latin-1 ";; -*- coding: euc-jp-dos -*-\15\n\244\242\15\n" (33) ";; -*- coding: euc-jp-dos -*-\n¤¢\n" iso-latin-1-dos iso-latin-1-dos t
iso-latin-1 ";; -*- coding: sjis -*-\n\202\240\n" (27) ";; -*- coding: sjis -*-\n \n" iso-latin-1-unix iso-latin-1-unix t
iso-latin-1 ";; -*- coding: euc-jp -*-\n\343\201\202\n" (30) ";; -*- coding: euc-jp -*-\nã\n" iso-latin-1-unix iso-latin-1-unix t
iso-latin-1 ";; -*- coding: utf-8 -*-\n\343\201\202\n" (29) ";; -*- coding: utf-8 -*-\nã\n" iso-latin-1-unix iso-latin-1-unix t
iso-latin-1 ";; -*- coding: utf-8-unix -*-\15\n\343\201\202\15\n" (34) ";; -*- coding: utf-8-unix -*-\nã\n" iso-latin-1-dos iso-latin-1-dos t
iso-latin-1 ";; -*- coding: nosuch -*-\n\343\201\202\n" (30) ";; -*- coding: nosuch -*-\nã\n" iso-latin-1-unix iso-latin-1-unix t
iso-latin-1 ";; -*- coding: utf-8 -*-\n\351\n" (27) ";; -*- coding: utf-8 -*-\né\n" iso-latin-1-unix iso-latin-1-unix t
iso-latin-1 ";; -*- coding: undecided-unix -*-\15\n\244\242\n" (38) ";; -*- coding: undecided-unix -*-\15\n¤¢\n" iso-latin-1-unix iso-latin-1-unix t
iso-latin-1 ";; -*- coding: raw-text -*-\n\244\242\n" (31) ";; -*- coding: raw-text -*-\n¤¢\n" iso-latin-1-unix iso-latin-1-unix t
iso-latin-1 ";; -*- coding: no-conversion -*-\15\n\244\242\n" (37) ";; -*- coding: no-conversion -*-\15\n¤¢\n" iso-latin-1-unix iso-latin-1-unix t
iso-latin-1 ";; -*- coding: iso-2022-jp -*-\n\33$B$\"\33(B\n" (40) ";; -*- coding: iso-2022-jp -*-\n\33$B$\"\33(B\n" iso-latin-1-unix iso-latin-1-unix t
iso-latin-1 ";; -*- coding: utf-8-auto -*-\n\343\201\202\n" (34) ";; -*- coding: utf-8-auto -*-\nã\n" iso-latin-1-unix iso-latin-1-unix t
utf-8-with-signature "" (0) "" utf-8-with-signature utf-8-with-signature-unix t
utf-8-with-signature "abc" (3) "abc" utf-8-with-signature utf-8-with-signature-unix t
utf-8-with-signature "a\nb\n" (4) "a\nb\n" utf-8-with-signature-unix utf-8-with-signature-unix t
utf-8-with-signature "a\15\nb\15\n" (4) "a\nb\n" utf-8-with-signature-dos utf-8-with-signature-dos t
utf-8-with-signature "a\15b\15" (4) "a\nb\n" utf-8-with-signature-mac utf-8-with-signature-mac t
utf-8-with-signature "a\15\nb\nc\15\n" (8) "a\15\nb\nc\15\n" utf-8-with-signature-unix utf-8-with-signature-unix t
utf-8-with-signature "a\15\nb\15\nc\15\nd\n" (11) "a\15\nb\15\nc\15\nd\n" utf-8-with-signature-unix utf-8-with-signature-unix t
utf-8-with-signature "a\0b\15\n" (4) "a\0b\n" utf-8-with-signature-dos utf-8-with-signature-dos t
utf-8-with-signature "\351\0" (2) "\351\0" utf-8-with-signature utf-8-with-signature-unix t
utf-8-with-signature "\33$B$\"\33(B\n" (9) "\33$B$\"\33(B\n" utf-8-with-signature-unix utf-8-with-signature-unix t
utf-8-with-signature "\33a" (2) "\33a" utf-8-with-signature utf-8-with-signature-unix t
utf-8-with-signature "\16a" (2) "\16a" utf-8-with-signature utf-8-with-signature-unix t
utf-8-with-signature "\343\201\202" (1) "あ" utf-8-with-signature utf-8-with-signature-unix t
utf-8-with-signature "\343\201\202\15\n" (2) "あ\n" utf-8-with-signature-dos utf-8-with-signature-dos t
utf-8-with-signature "\343\201\202\n\351" (3) "あ\n\351" utf-8-with-signature-unix utf-8-with-signature-unix t
utf-8-with-signature "\343\201\202\343\201" (3) "あ\343\201" utf-8-with-signature utf-8-with-signature-unix t
utf-8-with-signature "\357\273\277ab" (2) "ab" utf-8-with-signature utf-8-with-signature-unix t
utf-8-with-signature "\357\273\277\343\201\202\n" (2) "あ\n" utf-8-with-signature-unix utf-8-with-signature-unix t
utf-8-with-signature "\377\376a\0\n\0" (6) "\377\376a\0\n\0" utf-8-with-signature-unix utf-8-with-signature-unix t
utf-8-with-signature "\376\377\0a\0\15\0\n" (8) "\376\377\0a\0\15\0\n" utf-8-with-signature-unix utf-8-with-signature-unix t
utf-8-with-signature "\377\376a" (3) "\377\376a" utf-8-with-signature utf-8-with-signature-unix t
utf-8-with-signature "\377\376" (2) "\377\376" utf-8-with-signature utf-8-with-signature-unix t
utf-8-with-signature "\244\242\15\n" (3) "\244\242\n" utf-8-with-signature-dos utf-8-with-signature-dos t
utf-8-with-signature "\244\242\244" (3) "\244\242\244" utf-8-with-signature utf-8-with-signature-unix t
utf-8-with-signature "\202\240\n" (3) "\202\240\n" utf-8-with-signature-unix utf-8-with-signature-unix t
utf-8-with-signature "\202" (1) "\202" utf-8-with-signature utf-8-with-signature-unix t
utf-8-with-signature "caf\351\15\n" (5) "caf\351\n" utf-8-with-signature-dos utf-8-with-signature-dos t
utf-8-with-signature "\377" (1) "\377" utf-8-with-signature utf-8-with-signature-unix t
utf-8-with-signature "\201\201\n" (3) "\201\201\n" utf-8-with-signature-unix utf-8-with-signature-unix t
utf-8-with-signature "a\n;; coding: euc-jp\n" (20) "a\n;; coding: euc-jp\n" utf-8-with-signature-unix utf-8-with-signature-unix t
utf-8-with-signature ";; -*- coding: euc-jp -*-\n\244\242\n" (29) ";; -*- coding: euc-jp -*-\n\244\242\n" utf-8-with-signature-unix utf-8-with-signature-unix t
utf-8-with-signature ";; -*- coding: euc-jp-dos -*-\15\n\244\242\15\n" (33) ";; -*- coding: euc-jp-dos -*-\n\244\242\n" utf-8-with-signature-dos utf-8-with-signature-dos t
utf-8-with-signature ";; -*- coding: sjis -*-\n\202\240\n" (27) ";; -*- coding: sjis -*-\n\202\240\n" utf-8-with-signature-unix utf-8-with-signature-unix t
utf-8-with-signature ";; -*- coding: euc-jp -*-\n\343\201\202\n" (28) ";; -*- coding: euc-jp -*-\nあ\n" utf-8-with-signature-unix utf-8-with-signature-unix t
utf-8-with-signature ";; -*- coding: utf-8 -*-\n\343\201\202\n" (27) ";; -*- coding: utf-8 -*-\nあ\n" utf-8-with-signature-unix utf-8-with-signature-unix t
utf-8-with-signature ";; -*- coding: utf-8-unix -*-\15\n\343\201\202\15\n" (32) ";; -*- coding: utf-8-unix -*-\nあ\n" utf-8-with-signature-dos utf-8-with-signature-dos t
utf-8-with-signature ";; -*- coding: nosuch -*-\n\343\201\202\n" (28) ";; -*- coding: nosuch -*-\nあ\n" utf-8-with-signature-unix utf-8-with-signature-unix t
utf-8-with-signature ";; -*- coding: utf-8 -*-\n\351\n" (27) ";; -*- coding: utf-8 -*-\n\351\n" utf-8-with-signature-unix utf-8-with-signature-unix t
utf-8-with-signature ";; -*- coding: undecided-unix -*-\15\n\244\242\n" (38) ";; -*- coding: undecided-unix -*-\15\n\244\242\n" utf-8-with-signature-unix utf-8-with-signature-unix t
utf-8-with-signature ";; -*- coding: raw-text -*-\n\244\242\n" (31) ";; -*- coding: raw-text -*-\n\244\242\n" utf-8-with-signature-unix utf-8-with-signature-unix t
utf-8-with-signature ";; -*- coding: no-conversion -*-\15\n\244\242\n" (37) ";; -*- coding: no-conversion -*-\15\n\244\242\n" utf-8-with-signature-unix utf-8-with-signature-unix t
utf-8-with-signature ";; -*- coding: iso-2022-jp -*-\n\33$B$\"\33(B\n" (40) ";; -*- coding: iso-2022-jp -*-\n\33$B$\"\33(B\n" utf-8-with-signature-unix utf-8-with-signature-unix t
utf-8-with-signature ";; -*- coding: utf-8-auto -*-\n\343\201\202\n" (32) ";; -*- coding: utf-8-auto -*-\nあ\n" utf-8-with-signature-unix utf-8-with-signature-unix t
noeol "" (0) "" undecided undecided-unix t
noeol "abc" (3) "abc" undecided undecided-unix t
noeol "a\nb\n" (4) "a\nb\n" undecided undecided-unix t
noeol "a\15\nb\15\n" (6) "a\15\nb\15\n" undecided undecided-unix t
noeol "a\15b\15" (4) "a\15b\15" undecided undecided-unix t
noeol "a\15\nb\nc\15\n" (8) "a\15\nb\nc\15\n" undecided undecided-unix t
noeol "a\15\nb\15\nc\15\nd\n" (11) "a\15\nb\15\nc\15\nd\n" undecided undecided-unix t
noeol "a\0b\15\n" (5) "a\0b\15\n" no-conversion no-conversion t
noeol "\351\0" (2) "\351\0" no-conversion no-conversion t
noeol "\33$B$\"\33(B\n" (2) "あ\n" iso-2022-7bit iso-2022-7bit-unix t
noeol "\33a" (2) "\33a" undecided undecided-unix t
noeol "\16a" (2) "\16a" undecided undecided-unix t
noeol "\343\201\202" (1) "あ" utf-8 utf-8-unix t
noeol "\343\201\202\15\n" (3) "あ\15\n" utf-8 utf-8-unix t
noeol "\343\201\202\n\351" (3) "あ\n\351" utf-8 utf-8-unix t
noeol "\343\201\202\343\201" (3) "あ\343\201" utf-8 utf-8-unix t
noeol "\357\273\277ab" (2) "ab" utf-8-with-signature utf-8-with-signature-unix t
noeol "\357\273\277\343\201\202\n" (2) "あ\n" utf-8-with-signature utf-8-with-signature-unix t
noeol "\377\376a\0\n\0" (2) "a\n" utf-16le-with-signature utf-16le-with-signature-unix t
noeol "\376\377\0a\0\15\0\n" (3) "a\15\n" utf-16be-with-signature utf-16be-with-signature-unix t
noeol "\377\376a" (1) "a" utf-16le-with-signature utf-16le-with-signature-unix t
noeol "\377\376" (0) "" utf-16le-with-signature utf-16le-with-signature-unix t
noeol "\244\242\15\n" (4) "¤¢\15\n" iso-latin-1 iso-latin-1-unix t
noeol "\244\242\244" (3) "\244\242\244" utf-8 utf-8-unix t
noeol "\202\240\n" (2) " \n" emacs-mule emacs-mule-unix t
noeol "\202" (1) "\202" utf-8 utf-8-unix t
noeol "caf\351\15\n" (6) "café\15\n" iso-latin-1 iso-latin-1-unix t
noeol "\377" (1) "\377" utf-8 utf-8-unix t
noeol "\201\201\n" (2) "＝\n" japanese-shift-jis japanese-shift-jis-unix t
noeol "a\n;; coding: euc-jp\n" (20) "a\n;; coding: euc-jp\n" undecided undecided-unix t
noeol ";; -*- coding: euc-jp -*-\n\244\242\n" (28) ";; -*- coding: euc-jp -*-\nあ\n" euc-jp japanese-iso-8bit-unix t
noeol ";; -*- coding: euc-jp-dos -*-\15\n\244\242\15\n" (34) ";; -*- coding: euc-jp-dos -*-\15\nあ\15\n" euc-jp-dos japanese-iso-8bit-dos t
noeol ";; -*- coding: sjis -*-\n\202\240\n" (26) ";; -*- coding: sjis -*-\nあ\n" sjis japanese-shift-jis-unix t
noeol ";; -*- coding: euc-jp -*-\n\343\201\202\n" (30) ";; -*- coding: euc-jp -*-\n\343\201\202\n" euc-jp japanese-iso-8bit-unix t
noeol ";; -*- coding: utf-8 -*-\n\343\201\202\n" (27) ";; -*- coding: utf-8 -*-\nあ\n" utf-8 utf-8-unix t
noeol ";; -*- coding: utf-8-unix -*-\15\n\343\201\202\15\n" (34) ";; -*- coding: utf-8-unix -*-\15\nあ\15\n" utf-8-unix utf-8-unix t
noeol ";; -*- coding: nosuch -*-\n\343\201\202\n" (28) ";; -*- coding: nosuch -*-\nあ\n" utf-8 utf-8-unix t
noeol ";; -*- coding: utf-8 -*-\n\351\n" (27) ";; -*- coding: utf-8 -*-\n\351\n" utf-8 utf-8-unix t
noeol ";; -*- coding: undecided-unix -*-\15\n\244\242\n" (38) ";; -*- coding: undecided-unix -*-\15\n¤¢\n" iso-latin-1-unix iso-latin-1-unix t
noeol ";; -*- coding: raw-text -*-\n\244\242\n" (31) ";; -*- coding: raw-text -*-\n\244\242\n" raw-text raw-text-unix t
noeol ";; -*- coding: no-conversion -*-\15\n\244\242\n" (37) ";; -*- coding: no-conversion -*-\15\n\244\242\n" no-conversion no-conversion t
noeol ";; -*- coding: iso-2022-jp -*-\n\33$B$\"\33(B\n" (33) ";; -*- coding: iso-2022-jp -*-\nあ\n" iso-2022-jp iso-2022-jp-unix t
inh "" (0) "" undecided utf-8-unix t
inh "abc" (3) "abc" undecided utf-8-unix t
inh "a\nb\n" (4) "a\nb\n" undecided-unix undecided-unix t
inh "a\15\nb\15\n" (4) "a\nb\n" undecided-dos undecided-dos t
inh "a\15b\15" (4) "a\nb\n" undecided-mac undecided-mac t
inh "a\15\nb\nc\15\n" (8) "a\15\nb\nc\15\n" undecided-unix undecided-unix t
inh "a\15\nb\15\nc\15\nd\n" (11) "a\15\nb\15\nc\15\nd\n" undecided-unix undecided-unix t
inh "a\0b\15\n" (4) "a\0b\n" undecided-dos undecided-dos t
inh "\351\0" (2) "é\0" iso-latin-1 iso-latin-1-unix t
inh "\33$B$\"\33(B\n" (9) "\33$B$\"\33(B\n" undecided-unix undecided-unix t
inh "\33a" (2) "\33a" undecided utf-8-unix t
inh "\16a" (2) "\16a" undecided utf-8-unix t
inh "\343\201\202" (1) "あ" utf-8 utf-8-unix t
inh "\343\201\202\15\n" (2) "あ\n" utf-8-dos utf-8-dos t
inh "\343\201\202\n\351" (3) "あ\n\351" utf-8-unix utf-8-unix t
inh "\343\201\202\343\201" (3) "あ\343\201" utf-8 utf-8-unix t
inh "\357\273\277ab" (2) "ab" utf-8-with-signature utf-8-with-signature-unix t
inh "\357\273\277\343\201\202\n" (2) "あ\n" utf-8-with-signature-unix utf-8-with-signature-unix t
inh "\377\376a\0\n\0" (2) "a\n" utf-16le-with-signature-unix utf-16le-with-signature-unix t
inh "\376\377\0a\0\15\0\n" (2) "a\n" utf-16be-with-signature-dos utf-16be-with-signature-dos t
inh "\377\376a" (1) "a" utf-16le-with-signature utf-16le-with-signature-unix t
inh "\377\376" (0) "" utf-16le-with-signature utf-16le-with-signature-unix t
inh "\244\242\15\n" (3) "¤¢\n" iso-latin-1-dos iso-latin-1-dos t
inh "\244\242\244" (3) "\244\242\244" utf-8 utf-8-unix t
inh "\202\240\n" (2) " \n" emacs-mule-unix emacs-mule-unix t
inh "\202" (1) "\202" utf-8 utf-8-unix t
inh "caf\351\15\n" (5) "café\n" iso-latin-1-dos iso-latin-1-dos t
inh "\377" (1) "\377" utf-8 utf-8-unix t
inh "\201\201\n" (2) "＝\n" japanese-shift-jis-unix japanese-shift-jis-unix t
inh "a\n;; coding: euc-jp\n" (20) "a\n;; coding: euc-jp\n" undecided-unix undecided-unix t
inh ";; -*- coding: euc-jp -*-\n\244\242\n" (28) ";; -*- coding: euc-jp -*-\nあ\n" japanese-iso-8bit-unix japanese-iso-8bit-unix t
inh ";; -*- coding: euc-jp-dos -*-\15\n\244\242\15\n" (32) ";; -*- coding: euc-jp-dos -*-\nあ\n" euc-jp-dos japanese-iso-8bit-dos t
inh ";; -*- coding: sjis -*-\n\202\240\n" (26) ";; -*- coding: sjis -*-\nあ\n" japanese-shift-jis-unix japanese-shift-jis-unix t
inh ";; -*- coding: euc-jp -*-\n\343\201\202\n" (30) ";; -*- coding: euc-jp -*-\n\343\201\202\n" japanese-iso-8bit-unix japanese-iso-8bit-unix t
inh ";; -*- coding: utf-8 -*-\n\343\201\202\n" (27) ";; -*- coding: utf-8 -*-\nあ\n" utf-8-unix utf-8-unix t
inh ";; -*- coding: utf-8-unix -*-\15\n\343\201\202\15\n" (34) ";; -*- coding: utf-8-unix -*-\15\nあ\15\n" utf-8-unix utf-8-unix t
inh ";; -*- coding: nosuch -*-\n\343\201\202\n" (28) ";; -*- coding: nosuch -*-\nあ\n" utf-8-unix utf-8-unix t
inh ";; -*- coding: utf-8 -*-\n\351\n" (27) ";; -*- coding: utf-8 -*-\n\351\n" utf-8-unix utf-8-unix t
inh ";; -*- coding: undecided-unix -*-\15\n\244\242\n" (38) ";; -*- coding: undecided-unix -*-\15\n¤¢\n" iso-latin-1-unix iso-latin-1-unix t
inh ";; -*- coding: raw-text -*-\n\244\242\n" (31) ";; -*- coding: raw-text -*-\n\244\242\n" raw-text-unix raw-text-unix t
inh ";; -*- coding: no-conversion -*-\15\n\244\242\n" (37) ";; -*- coding: no-conversion -*-\15\n\244\242\n" no-conversion no-conversion t
inh ";; -*- coding: iso-2022-jp -*-\n\33$B$\"\33(B\n" (33) ";; -*- coding: iso-2022-jp -*-\nあ\n" iso-2022-jp-unix iso-2022-jp-unix t
inh ";; -*- coding: utf-8-auto -*-\n\343\201\202\n" (32) ";; -*- coding: utf-8-auto -*-\nあ\n" utf-8-unix utf-8-unix t
part "" (0) "" undecided utf-8-unix t
part3 "" (0) "" undecided utf-8-unix t
part24 "" (0) "" undecided utf-8-unix t
visit "" (0) "" undecided utf-8-unix t
uni "" "" raw-text
part "abc" (2) "bc" undecided utf-8-unix t
part3 "abc" (3) "abc" undecided utf-8-unix t
part24 "abc" (1) "c" undecided utf-8-unix t
visit "abc" (3) "abc" undecided utf-8-unix t
uni "abc" "abc" raw-text
part "a\nb\n" (3) "\nb\n" undecided-unix undecided-unix t
part3 "a\nb\n" (3) "a\nb" undecided-unix undecided-unix t
part24 "a\nb\n" (2) "b\n" undecided-unix undecided-unix t
visit "a\nb\n" (4) "a\nb\n" undecided-unix undecided-unix t
uni "a\nb\n" "a\nb\n" raw-text-unix
part "a\15\nb\15\n" (3) "\nb\n" undecided-dos undecided-dos t
part3 "a\15\nb\15\n" (2) "a\n" undecided-dos undecided-dos t
part24 "a\15\nb\15\n" (2) "\nb" undecided-unix undecided-unix t
visit "a\15\nb\15\n" (4) "a\nb\n" undecided-dos undecided-dos t
uni "a\15\nb\15\n" "a\nb\n" raw-text-dos
part "a\15b\15" (3) "\nb\n" undecided-mac undecided-mac t
part3 "a\15b\15" (3) "a\nb" undecided-mac undecided-mac t
part24 "a\15b\15" (2) "b\n" undecided-mac undecided-mac t
visit "a\15b\15" (4) "a\nb\n" undecided-mac undecided-mac t
uni "a\15b\15" "a\nb\n" raw-text-mac
part "a\15\nb\nc\15\n" (7) "\15\nb\nc\15\n" undecided-unix undecided-unix t
part3 "a\15\nb\nc\15\n" (2) "a\n" undecided-dos undecided-dos t
part24 "a\15\nb\nc\15\n" (2) "\nb" undecided-unix undecided-unix t
visit "a\15\nb\nc\15\n" (8) "a\15\nb\nc\15\n" undecided-unix undecided-unix t
uni "a\15\nb\nc\15\n" "a\15\nb\nc\15\n" raw-text-unix
part "a\15\nb\15\nc\15\nd\n" (10) "\15\nb\15\nc\15\nd\n" undecided-unix undecided-unix t
part3 "a\15\nb\15\nc\15\nd\n" (2) "a\n" undecided-dos undecided-dos t
part24 "a\15\nb\15\nc\15\nd\n" (2) "\nb" undecided-unix undecided-unix t
visit "a\15\nb\15\nc\15\nd\n" (11) "a\15\nb\15\nc\15\nd\n" undecided-unix undecided-unix t
uni "a\15\nb\15\nc\15\nd\n" "a\15\nb\15\nc\15\nd\n" raw-text-unix
part "a\0b\15\n" (4) "\0b\15\n" no-conversion no-conversion t
part3 "a\0b\15\n" (3) "a\0b" no-conversion no-conversion t
part24 "a\0b\15\n" (2) "b\n" undecided-mac undecided-mac t
visit "a\0b\15\n" (5) "a\0b\15\n" no-conversion no-conversion t
uni "a\0b\15\n" "a\0b\n" raw-text-dos
part "\351\0" (1) "\0" no-conversion no-conversion t
part3 "\351\0" (2) "\351\0" no-conversion no-conversion t
part24 "\351\0" (0) "" undecided utf-8-unix t
visit "\351\0" (2) "\351\0" no-conversion no-conversion t
uni "\351\0" "\351\0" raw-text
part "\33$B$\"\33(B\n" (5) "$B$\"\n" iso-2022-7bit-unix iso-2022-7bit-unix t
part3 "\33$B$\"\33(B\n" (0) "" iso-2022-7bit iso-2022-7bit-unix t
part24 "\33$B$\"\33(B\n" (2) "B$" undecided utf-8-unix t
visit "\33$B$\"\33(B\n" (2) "あ\n" iso-2022-7bit-unix iso-2022-7bit-unix t
uni "\33$B$\"\33(B\n" "\33$B$\"\33(B\n" raw-text-unix
part "\33a" (1) "a" undecided utf-8-unix t
part3 "\33a" (2) "\33a" undecided utf-8-unix t
part24 "\33a" (0) "" undecided utf-8-unix t
visit "\33a" (2) "\33a" undecided utf-8-unix t
uni "\33a" "\33a" raw-text
part "\16a" (1) "a" undecided utf-8-unix t
part3 "\16a" (2) "\16a" undecided utf-8-unix t
part24 "\16a" (0) "" undecided utf-8-unix t
visit "\16a" (2) "\16a" undecided utf-8-unix t
uni "\16a" "\16a" raw-text
part "\343\201\202" (2) "\201\202" utf-8 utf-8-unix t
part3 "\343\201\202" (1) "あ" utf-8 utf-8-unix t
part24 "\343\201\202" (1) "\202" utf-8 utf-8-unix t
visit "\343\201\202" (1) "あ" utf-8 utf-8-unix t
uni "\343\201\202" "\343\201\202" raw-text
part "\343\201\202\15\n" (2) "≠\n" japanese-shift-jis-dos japanese-shift-jis-dos t
part3 "\343\201\202\15\n" (1) "あ" utf-8 utf-8-unix t
part24 "\343\201\202\15\n" (2) "\202\n" raw-text-mac raw-text-mac t
visit "\343\201\202\15\n" (2) "あ\n" utf-8-dos utf-8-dos t
uni "\343\201\202\15\n" "\343\201\202\n" raw-text-dos
part "\343\201\202\n\351" (3) "≠\n\351" japanese-shift-jis-unix japanese-shift-jis-unix t
part3 "\343\201\202\n\351" (1) "あ" utf-8 utf-8-unix t
part24 "\343\201\202\n\351" (2) "\202\n" raw-text-unix raw-text-unix t
visit "\343\201\202\n\351" (3) "あ\n\351" utf-8-unix utf-8-unix t
uni "\343\201\202\n\351" "\343\201\202\n\351" raw-text-unix
part "\343\201\202\343\201" (2) "≠縺" japanese-shift-jis japanese-shift-jis-unix t
part3 "\343\201\202\343\201" (1) "あ" utf-8 utf-8-unix t
part24 "\343\201\202\343\201" (1) "ă" emacs-mule emacs-mule-unix t
visit "\343\201\202\343\201" (3) "あ\343\201" utf-8 utf-8-unix t
uni "\343\201\202\343\201" "\343\201\202\343\201" raw-text
part "\357\273\277ab" (4) "»¿ab" iso-latin-1 iso-latin-1-unix t
part3 "\357\273\277ab" (0) "" utf-8-with-signature utf-8-with-signature-unix t
part24 "\357\273\277ab" (2) "¿a" iso-latin-1 iso-latin-1-unix t
visit "\357\273\277ab" (2) "ab" utf-8-with-signature utf-8-with-signature-unix t
uni "\357\273\277ab" "\357\273\277ab" raw-text
part "\357\273\277\343\201\202\n" (6) "\273\277\343\201\202\n" raw-text-unix raw-text-unix t
part3 "\357\273\277\343\201\202\n" (0) "" utf-8-with-signature utf-8-with-signature-unix t
part24 "\357\273\277\343\201\202\n" (2) "¿ã" iso-latin-1 iso-latin-1-unix t
visit "\357\273\277\343\201\202\n" (2) "あ\n" utf-8-with-signature-unix utf-8-with-signature-unix t
uni "\357\273\277\343\201\202\n" "\357\273\277\343\201\202\n" raw-text-unix
part "\377\376a\0\n\0" (5) "\376a\0\n\0" no-conversion no-conversion t
part3 "\377\376a\0\n\0" (1) "a" utf-16le-with-signature utf-16le-with-signature-unix t
part24 "\377\376a\0\n\0" (2) "a\0" no-conversion no-conversion t
visit "\377\376a\0\n\0" (2) "a\n" utf-16le-with-signature-unix utf-16le-with-signature-unix t
uni "\377\376a\0\n\0" "\377\376a\0\n\0" raw-text-unix
part "\376\377\0a\0\15\0\n" (7) "\377\0a\0\15\0\n" no-conversion no-conversion t
part3 "\376\377\0a\0\15\0\n" (1) "\0" utf-16be-with-signature utf-16be-with-signature-unix t
part24 "\376\377\0a\0\15\0\n" (2) "\0a" no-conversion no-conversion t
visit "\376\377\0a\0\15\0\n" (2) "a\n" utf-16be-with-signature-dos utf-16be-with-signature-dos t
uni "\376\377\0a\0\15\0\n" "\376\377\0a\0\15\0\n" raw-text-unix
part "\377\376a" (2) "þa" iso-latin-1 iso-latin-1-unix t
part3 "\377\376a" (1) "a" utf-16le-with-signature utf-16le-with-signature-unix t
part24 "\377\376a" (1) "a" undecided utf-8-unix t
visit "\377\376a" (1) "a" utf-16le-with-signature utf-16le-with-signature-unix t
uni "\377\376a" "\377\376a" raw-text
part "\377\376" (1) "\376" utf-8 utf-8-unix t
part3 "\377\376" (0) "" utf-16le-with-signature utf-16le-with-signature-unix t
part24 "\377\376" (0) "" undecided utf-8-unix t
visit "\377\376" (0) "" utf-16le-with-signature utf-16le-with-signature-unix t
uni "\377\376" "\377\376" raw-text
part "\244\242\15\n" (2) "¢\n" iso-latin-1-dos iso-latin-1-dos t
part3 "\244\242\15\n" (3) "¤¢\n" iso-latin-1-mac iso-latin-1-mac t
part24 "\244\242\15\n" (1) "\n" undecided-dos undecided-dos t
visit "\244\242\15\n" (3) "¤¢\n" iso-latin-1-dos iso-latin-1-dos t
uni "\244\242\15\n" "\244\242\n" raw-text-dos
part "\244\242\244" (2) "\242\244" utf-8 utf-8-unix t
part3 "\244\242\244" (3) "\244\242\244" utf-8 utf-8-unix t
part24 "\244\242\244" (1) "\244" utf-8 utf-8-unix t
visit "\244\242\244" (3) "\244\242\244" utf-8 utf-8-unix t
uni "\244\242\244" "\244\242\244" raw-text
part "\202\240\n" (2) " \n" iso-latin-1-unix iso-latin-1-unix t
part3 "\202\240\n" (2) " \n" emacs-mule-unix emacs-mule-unix t
part24 "\202\240\n" (1) "\n" undecided-unix undecided-unix t
visit "\202\240\n" (2) " \n" emacs-mule-unix emacs-mule-unix t
uni "\202\240\n" "\202\240\n" raw-text-unix
part "\202" (0) "" undecided utf-8-unix t
part3 "\202" (1) "\202" utf-8 utf-8-unix t
part24 "\202" (0) "" undecided utf-8-unix t
visit "\202" (1) "\202" utf-8 utf-8-unix t
uni "\202" "\202" raw-text
part "caf\351\15\n" (4) "afé\n" iso-latin-1-dos iso-latin-1-dos t
part3 "caf\351\15\n" (3) "caf" undecided utf-8-unix t
part24 "caf\351\15\n" (2) "f\351" utf-8 utf-8-unix t
visit "caf\351\15\n" (5) "café\n" iso-latin-1-dos iso-latin-1-dos t
uni "caf\351\15\n" "caf\351\n" raw-text-dos
part "\377" (0) "" undecided utf-8-unix t
part3 "\377" (1) "\377" utf-8 utf-8-unix t
part24 "\377" (0) "" undecided utf-8-unix t
visit "\377" (1) "\377" utf-8 utf-8-unix t
uni "\377" "\377" raw-text
part "\201\201\n" (2) "\201\n" raw-text-unix raw-text-unix t
part3 "\201\201\n" (2) "＝\n" japanese-shift-jis-unix japanese-shift-jis-unix t
part24 "\201\201\n" (1) "\n" undecided-unix undecided-unix t
visit "\201\201\n" (2) "＝\n" japanese-shift-jis-unix japanese-shift-jis-unix t
uni "\201\201\n" "\201\201\n" raw-text-unix
part "a\n;; coding: euc-jp\n" (19) "\n;; coding: euc-jp\n" undecided-unix undecided-unix t
part3 "a\n;; coding: euc-jp\n" (3) "a\n;" undecided-unix undecided-unix t
part24 "a\n;; coding: euc-jp\n" (2) ";;" undecided utf-8-unix t
visit "a\n;; coding: euc-jp\n" (20) "a\n;; coding: euc-jp\n" undecided-unix undecided-unix t
uni "a\n;; coding: euc-jp\n" "a\n;; coding: euc-jp\n" raw-text-unix
part ";; -*- coding: euc-jp -*-\n\244\242\n" (27) "; -*- coding: euc-jp -*-\nあ\n" japanese-iso-8bit-unix japanese-iso-8bit-unix t
part3 ";; -*- coding: euc-jp -*-\n\244\242\n" (3) ";; " undecided utf-8-unix t
part24 ";; -*- coding: euc-jp -*-\n\244\242\n" (2) " -" undecided utf-8-unix t
visit ";; -*- coding: euc-jp -*-\n\244\242\n" (28) ";; -*- coding: euc-jp -*-\nあ\n" japanese-iso-8bit-unix japanese-iso-8bit-unix t
uni ";; -*- coding: euc-jp -*-\n\244\242\n" ";; -*- coding: euc-jp -*-\n\244\242\n" raw-text-unix
part ";; -*- coding: euc-jp-dos -*-\15\n\244\242\15\n" (31) "; -*- coding: euc-jp-dos -*-\nあ\n" euc-jp-dos japanese-iso-8bit-dos t
part3 ";; -*- coding: euc-jp-dos -*-\15\n\244\242\15\n" (3) ";; " undecided utf-8-unix t
part24 ";; -*- coding: euc-jp-dos -*-\15\n\244\242\15\n" (2) " -" undecided utf-8-unix t
visit ";; -*- coding: euc-jp-dos -*-\15\n\244\242\15\n" (32) ";; -*- coding: euc-jp-dos -*-\nあ\n" euc-jp-dos japanese-iso-8bit-dos t
uni ";; -*- coding: euc-jp-dos -*-\15\n\244\242\15\n" ";; -*- coding: euc-jp-dos -*-\n\244\242\n" raw-text-dos
part ";; -*- coding: sjis -*-\n\202\240\n" (25) "; -*- coding: sjis -*-\nあ\n" japanese-shift-jis-unix japanese-shift-jis-unix t
part3 ";; -*- coding: sjis -*-\n\202\240\n" (3) ";; " undecided utf-8-unix t
part24 ";; -*- coding: sjis -*-\n\202\240\n" (2) " -" undecided utf-8-unix t
visit ";; -*- coding: sjis -*-\n\202\240\n" (26) ";; -*- coding: sjis -*-\nあ\n" japanese-shift-jis-unix japanese-shift-jis-unix t
uni ";; -*- coding: sjis -*-\n\202\240\n" ";; -*- coding: sjis -*-\n\202\240\n" raw-text-unix
part ";; -*- coding: euc-jp -*-\n\343\201\202\n" (29) "; -*- coding: euc-jp -*-\n\343\201\202\n" japanese-iso-8bit-unix japanese-iso-8bit-unix t
part3 ";; -*- coding: euc-jp -*-\n\343\201\202\n" (3) ";; " undecided utf-8-unix t
part24 ";; -*- coding: euc-jp -*-\n\343\201\202\n" (2) " -" undecided utf-8-unix t
visit ";; -*- coding: euc-jp -*-\n\343\201\202\n" (30) ";; -*- coding: euc-jp -*-\n\343\201\202\n" japanese-iso-8bit-unix japanese-iso-8bit-unix t
uni ";; -*- coding: euc-jp -*-\n\343\201\202\n" ";; -*- coding: euc-jp -*-\n\343\201\202\n" raw-text-unix
part ";; -*- coding: utf-8 -*-\n\343\201\202\n" (26) "; -*- coding: utf-8 -*-\nあ\n" utf-8-unix utf-8-unix t
part3 ";; -*- coding: utf-8 -*-\n\343\201\202\n" (3) ";; " undecided utf-8-unix t
part24 ";; -*- coding: utf-8 -*-\n\343\201\202\n" (2) " -" undecided utf-8-unix t
visit ";; -*- coding: utf-8 -*-\n\343\201\202\n" (27) ";; -*- coding: utf-8 -*-\nあ\n" utf-8-unix utf-8-unix t
uni ";; -*- coding: utf-8 -*-\n\343\201\202\n" ";; -*- coding: utf-8 -*-\n\343\201\202\n" raw-text-unix
part ";; -*- coding: utf-8-unix -*-\15\n\343\201\202\15\n" (33) "; -*- coding: utf-8-unix -*-\15\nあ\15\n" utf-8-unix utf-8-unix t
part3 ";; -*- coding: utf-8-unix -*-\15\n\343\201\202\15\n" (3) ";; " undecided utf-8-unix t
part24 ";; -*- coding: utf-8-unix -*-\15\n\343\201\202\15\n" (2) " -" undecided utf-8-unix t
visit ";; -*- coding: utf-8-unix -*-\15\n\343\201\202\15\n" (34) ";; -*- coding: utf-8-unix -*-\15\nあ\15\n" utf-8-unix utf-8-unix t
uni ";; -*- coding: utf-8-unix -*-\15\n\343\201\202\15\n" ";; -*- coding: utf-8-unix -*-\15\n\343\201\202\15\n" raw-text-unix
part ";; -*- coding: nosuch -*-\n\343\201\202\n" (27) "; -*- coding: nosuch -*-\nあ\n" utf-8-unix utf-8-unix t
part3 ";; -*- coding: nosuch -*-\n\343\201\202\n" (3) ";; " undecided utf-8-unix t
part24 ";; -*- coding: nosuch -*-\n\343\201\202\n" (2) " -" undecided utf-8-unix t
visit ";; -*- coding: nosuch -*-\n\343\201\202\n" (28) ";; -*- coding: nosuch -*-\nあ\n" utf-8-unix utf-8-unix t
uni ";; -*- coding: nosuch -*-\n\343\201\202\n" ";; -*- coding: nosuch -*-\n\343\201\202\n" raw-text-unix
part ";; -*- coding: utf-8 -*-\n\351\n" (26) "; -*- coding: utf-8 -*-\n\351\n" utf-8-unix utf-8-unix t
part3 ";; -*- coding: utf-8 -*-\n\351\n" (3) ";; " undecided utf-8-unix t
part24 ";; -*- coding: utf-8 -*-\n\351\n" (2) " -" undecided utf-8-unix t
visit ";; -*- coding: utf-8 -*-\n\351\n" (27) ";; -*- coding: utf-8 -*-\n\351\n" utf-8-unix utf-8-unix t
uni ";; -*- coding: utf-8 -*-\n\351\n" ";; -*- coding: utf-8 -*-\n\351\n" raw-text-unix
part ";; -*- coding: undecided-unix -*-\15\n\244\242\n" (37) "; -*- coding: undecided-unix -*-\15\n¤¢\n" iso-latin-1-unix iso-latin-1-unix t
part3 ";; -*- coding: undecided-unix -*-\15\n\244\242\n" (3) ";; " undecided utf-8-unix t
part24 ";; -*- coding: undecided-unix -*-\15\n\244\242\n" (2) " -" undecided utf-8-unix t
visit ";; -*- coding: undecided-unix -*-\15\n\244\242\n" (38) ";; -*- coding: undecided-unix -*-\15\n¤¢\n" iso-latin-1-unix iso-latin-1-unix t
uni ";; -*- coding: undecided-unix -*-\15\n\244\242\n" ";; -*- coding: undecided-unix -*-\15\n\244\242\n" raw-text-unix
part ";; -*- coding: raw-text -*-\n\244\242\n" (30) "; -*- coding: raw-text -*-\n\244\242\n" raw-text-unix raw-text-unix t
part3 ";; -*- coding: raw-text -*-\n\244\242\n" (3) ";; " undecided utf-8-unix t
part24 ";; -*- coding: raw-text -*-\n\244\242\n" (2) " -" undecided utf-8-unix t
visit ";; -*- coding: raw-text -*-\n\244\242\n" (31) ";; -*- coding: raw-text -*-\n\244\242\n" raw-text-unix raw-text-unix nil
uni ";; -*- coding: raw-text -*-\n\244\242\n" ";; -*- coding: raw-text -*-\n\244\242\n" raw-text-unix
part ";; -*- coding: no-conversion -*-\15\n\244\242\n" (36) "; -*- coding: no-conversion -*-\15\n\244\242\n" no-conversion no-conversion t
part3 ";; -*- coding: no-conversion -*-\15\n\244\242\n" (3) ";; " undecided utf-8-unix t
part24 ";; -*- coding: no-conversion -*-\15\n\244\242\n" (2) " -" undecided utf-8-unix t
visit ";; -*- coding: no-conversion -*-\15\n\244\242\n" (37) ";; -*- coding: no-conversion -*-\15\n\244\242\n" no-conversion no-conversion nil
uni ";; -*- coding: no-conversion -*-\15\n\244\242\n" ";; -*- coding: no-conversion -*-\15\n\244\242\n" no-conversion
part ";; -*- coding: iso-2022-jp -*-\n\33$B$\"\33(B\n" (32) "; -*- coding: iso-2022-jp -*-\nあ\n" iso-2022-jp-unix iso-2022-jp-unix t
part3 ";; -*- coding: iso-2022-jp -*-\n\33$B$\"\33(B\n" (3) ";; " undecided utf-8-unix t
part24 ";; -*- coding: iso-2022-jp -*-\n\33$B$\"\33(B\n" (2) " -" undecided utf-8-unix t
visit ";; -*- coding: iso-2022-jp -*-\n\33$B$\"\33(B\n" (33) ";; -*- coding: iso-2022-jp -*-\nあ\n" iso-2022-jp-unix iso-2022-jp-unix t
uni ";; -*- coding: iso-2022-jp -*-\n\33$B$\"\33(B\n" ";; -*- coding: iso-2022-jp -*-\n\33$B$\"\33(B\n" raw-text-unix
part ";; -*- coding: utf-8-auto -*-\n\343\201\202\n" (31) "; -*- coding: utf-8-auto -*-\nあ\n" utf-8-unix utf-8-unix t
part3 ";; -*- coding: utf-8-auto -*-\n\343\201\202\n" (3) ";; " undecided utf-8-unix t
part24 ";; -*- coding: utf-8-auto -*-\n\343\201\202\n" (2) " -" undecided utf-8-unix t
visit ";; -*- coding: utf-8-auto -*-\n\343\201\202\n" (32) ";; -*- coding: utf-8-auto -*-\nあ\n" utf-8-unix utf-8-unix t
uni ";; -*- coding: utf-8-auto -*-\n\343\201\202\n" ";; -*- coding: utf-8-auto -*-\n\343\201\202\n" raw-text-unix
