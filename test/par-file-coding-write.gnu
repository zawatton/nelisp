def "" nil nil (utf-8-unix . "") t utf-8-unix
def "abc\n" nil nil (utf-8-unix . "abc\n") t utf-8-unix
def "日本語\nカナ\n" nil nil (utf-8-unix . "\346\227\245\346\234\254\350\252\236\n\343\202\253\343\203\212\n") t utf-8-unix
def "é\n" nil nil (utf-8-unix . "\303\251\n") t utf-8-unix
def "aあéb\n" nil nil (utf-8-unix . "a\343\201\202\303\251b\n") t utf-8-unix
def "～①\n" nil nil (utf-8-unix . "\357\275\236\342\221\240\n") t utf-8-unix
def "한글\n" nil nil (utf-8-unix . "\355\225\234\352\270\200\n") t utf-8-unix
def "😀\n" nil nil (utf-8-unix . "\360\237\230\200\n") t utf-8-unix
ask (1 4) 2 ((utf-8-unix) nil) raw-text
def "\377あ\n" nil nil (raw-text-unix . "\377\343\201\202\n") t utf-8-unix
def "﻿あ" nil nil (utf-8-unix . "\357\273\277\343\201\202") t utf-8-unix
def "あ\15\n" nil nil (utf-8-unix . "\343\201\202\15\n") t utf-8-unix
ask (1 3) 2 ((utf-8-unix) nil) raw-text
def "\351\n" nil nil (raw-text-unix . "\351\n") t utf-8-unix
def ";; -*- coding: euc-jp -*-\nあ\n" nil nil (japanese-iso-8bit-unix . ";; -*- coding: euc-jp -*-\n\244\242\n") t utf-8-unix
def ";; -*- coding: euc-jp -*-\nあ\n" t nil (japanese-iso-8bit-unix . ";; -*- coding: euc-jp -*-\n\244\242\n") t utf-8-unix
def ";; -*- coding: euc-jp -*-\né\n" nil nil (japanese-iso-8bit-unix . ";; -*- coding: euc-jp -*-\n\217\253\261\n") t utf-8-unix
def ";; -*- coding: euc-jp -*-\né\n" t nil (japanese-iso-8bit-unix . ";; -*- coding: euc-jp -*-\n\217\253\261\n") t utf-8-unix
for-write euc-jp "" nil nil (japanese-iso-8bit-unix . "") t utf-8-unix
for-write euc-jp "abc\n" nil nil (japanese-iso-8bit-unix . "abc\n") t utf-8-unix
for-write euc-jp "日本語\nカナ\n" nil nil (japanese-iso-8bit-unix . "\306\374\313\334\270\354\n\245\253\245\312\n") t utf-8-unix
for-write euc-jp "é\n" nil nil (japanese-iso-8bit-unix . "\217\253\261\n") t utf-8-unix
for-write euc-jp "aあéb\n" nil nil (japanese-iso-8bit-unix . "a\244\242\217\253\261b\n") t utf-8-unix
for-write euc-jp "～①\n" nil nil (japanese-iso-8bit-unix . "\217\242\267 \n") t utf-8-unix
for-write euc-jp "한글\n" nil nil (japanese-iso-8bit-unix . "  \n") t utf-8-unix
for-write euc-jp "😀\n" nil nil (japanese-iso-8bit-unix . " \n") t utf-8-unix
for-write euc-jp "\377あ\n" nil nil (japanese-iso-8bit-unix . "\377\244\242\n") t utf-8-unix
for-write euc-jp "﻿あ" nil nil (japanese-iso-8bit-unix . " \244\242") t utf-8-unix
for-write euc-jp "あ\15\n" nil nil (japanese-iso-8bit-unix . "\244\242\15\n") t utf-8-unix
for-write euc-jp "\351\n" nil nil (japanese-iso-8bit-unix . "\351\n") t utf-8-unix
for-write euc-jp ";; -*- coding: euc-jp -*-\nあ\n" nil nil (japanese-iso-8bit-unix . ";; -*- coding: euc-jp -*-\n\244\242\n") t utf-8-unix
for-write euc-jp ";; -*- coding: euc-jp -*-\nあ\n" t nil (japanese-iso-8bit-unix . ";; -*- coding: euc-jp -*-\n\244\242\n") t utf-8-unix
for-write euc-jp ";; -*- coding: euc-jp -*-\né\n" nil nil (japanese-iso-8bit-unix . ";; -*- coding: euc-jp -*-\n\217\253\261\n") t utf-8-unix
for-write euc-jp ";; -*- coding: euc-jp -*-\né\n" t nil (japanese-iso-8bit-unix . ";; -*- coding: euc-jp -*-\n\217\253\261\n") t utf-8-unix
bfcs euc-jp "" nil (japanese-iso-8bit-unix . "") t
bfcs euc-jp "abc\n" nil (japanese-iso-8bit-unix . "abc\n") t
bfcs euc-jp "日本語\nカナ\n" nil (japanese-iso-8bit-unix . "\306\374\313\334\270\354\n\245\253\245\312\n") t
bfcs euc-jp "é\n" nil (japanese-iso-8bit-unix . "\217\253\261\n") t
bfcs euc-jp "aあéb\n" nil (japanese-iso-8bit-unix . "a\244\242\217\253\261b\n") t
bfcs euc-jp "～①\n" nil (utf-8-unix . "\357\275\236\342\221\240\n") t
bfcs euc-jp "한글\n" nil (utf-8-unix . "\355\225\234\352\270\200\n") t
bfcs euc-jp "😀\n" nil (utf-8-unix . "\360\237\230\200\n") t
ask (1 4) 2 ((japanese-iso-8bit-unix utf-8-unix) nil) raw-text
bfcs euc-jp "\377あ\n" nil (raw-text-unix . "\377\343\201\202\n") t
bfcs euc-jp "﻿あ" nil (utf-8-unix . "\357\273\277\343\201\202") t
bfcs euc-jp "あ\15\n" nil (japanese-iso-8bit-unix . "\244\242\15\n") t
ask (1 3) 2 ((japanese-iso-8bit-unix utf-8-unix) nil) raw-text
bfcs euc-jp "\351\n" nil (raw-text-unix . "\351\n") t
bfcs euc-jp ";; -*- coding: euc-jp -*-\nあ\n" nil (japanese-iso-8bit-unix . ";; -*- coding: euc-jp -*-\n\244\242\n") t
bfcs euc-jp ";; -*- coding: euc-jp -*-\né\n" nil (japanese-iso-8bit-unix . ";; -*- coding: euc-jp -*-\n\217\253\261\n") t
for-write sjis "" nil nil (japanese-shift-jis-unix . "") t utf-8-unix
for-write sjis "abc\n" nil nil (japanese-shift-jis-unix . "abc\n") t utf-8-unix
for-write sjis "日本語\nカナ\n" nil nil (japanese-shift-jis-unix . "\223\372\226{\214\352\n\203J\203i\n") t utf-8-unix
for-write sjis "é\n" nil nil (japanese-shift-jis-unix . " \n") t utf-8-unix
for-write sjis "aあéb\n" nil nil (japanese-shift-jis-unix . "a\202\240 b\n") t utf-8-unix
for-write sjis "～①\n" nil nil (japanese-shift-jis-unix . "  \n") t utf-8-unix
for-write sjis "한글\n" nil nil (japanese-shift-jis-unix . "  \n") t utf-8-unix
for-write sjis "😀\n" nil nil (japanese-shift-jis-unix . " \n") t utf-8-unix
for-write sjis "\377あ\n" nil nil (japanese-shift-jis-unix . "\377\202\240\n") t utf-8-unix
for-write sjis "﻿あ" nil nil (japanese-shift-jis-unix . " \202\240") t utf-8-unix
for-write sjis "あ\15\n" nil nil (japanese-shift-jis-unix . "\202\240\15\n") t utf-8-unix
for-write sjis "\351\n" nil nil (japanese-shift-jis-unix . "\351\n") t utf-8-unix
for-write sjis ";; -*- coding: euc-jp -*-\nあ\n" nil nil (japanese-shift-jis-unix . ";; -*- coding: euc-jp -*-\n\202\240\n") t utf-8-unix
for-write sjis ";; -*- coding: euc-jp -*-\nあ\n" t nil (japanese-shift-jis-unix . ";; -*- coding: euc-jp -*-\n\202\240\n") t utf-8-unix
for-write sjis ";; -*- coding: euc-jp -*-\né\n" nil nil (japanese-shift-jis-unix . ";; -*- coding: euc-jp -*-\n \n") t utf-8-unix
for-write sjis ";; -*- coding: euc-jp -*-\né\n" t nil (japanese-shift-jis-unix . ";; -*- coding: euc-jp -*-\n \n") t utf-8-unix
bfcs sjis "" nil (japanese-shift-jis-unix . "") t
bfcs sjis "abc\n" nil (japanese-shift-jis-unix . "abc\n") t
bfcs sjis "日本語\nカナ\n" nil (japanese-shift-jis-unix . "\223\372\226{\214\352\n\203J\203i\n") t
bfcs sjis "é\n" nil (utf-8-unix . "\303\251\n") t
bfcs sjis "aあéb\n" nil (utf-8-unix . "a\343\201\202\303\251b\n") t
bfcs sjis "～①\n" nil (utf-8-unix . "\357\275\236\342\221\240\n") t
bfcs sjis "한글\n" nil (utf-8-unix . "\355\225\234\352\270\200\n") t
bfcs sjis "😀\n" nil (utf-8-unix . "\360\237\230\200\n") t
ask (1 4) 2 ((japanese-shift-jis-unix utf-8-unix) nil) raw-text
bfcs sjis "\377あ\n" nil (raw-text-unix . "\377\343\201\202\n") t
bfcs sjis "﻿あ" nil (utf-8-unix . "\357\273\277\343\201\202") t
bfcs sjis "あ\15\n" nil (japanese-shift-jis-unix . "\202\240\15\n") t
ask (1 3) 2 ((japanese-shift-jis-unix utf-8-unix) nil) raw-text
bfcs sjis "\351\n" nil (raw-text-unix . "\351\n") t
bfcs sjis ";; -*- coding: euc-jp -*-\nあ\n" nil (japanese-iso-8bit-unix . ";; -*- coding: euc-jp -*-\n\244\242\n") t
bfcs sjis ";; -*- coding: euc-jp -*-\né\n" nil (japanese-iso-8bit-unix . ";; -*- coding: euc-jp -*-\n\217\253\261\n") t
for-write cp932 "" nil nil (japanese-cp932-unix . "") t utf-8-unix
for-write cp932 "abc\n" nil nil (japanese-cp932-unix . "abc\n") t utf-8-unix
for-write cp932 "日本語\nカナ\n" nil nil (japanese-cp932-unix . "\223\372\226{\214\352\n\203J\203i\n") t utf-8-unix
for-write cp932 "é\n" nil nil (japanese-cp932-unix . " \n") t utf-8-unix
for-write cp932 "aあéb\n" nil nil (japanese-cp932-unix . "a\202\240 b\n") t utf-8-unix
for-write cp932 "～①\n" nil nil (japanese-cp932-unix . "\201`\207@\n") t utf-8-unix
for-write cp932 "한글\n" nil nil (japanese-cp932-unix . "  \n") t utf-8-unix
for-write cp932 "😀\n" nil nil (japanese-cp932-unix . " \n") t utf-8-unix
for-write cp932 "\377あ\n" nil nil (japanese-cp932-unix . "\377\202\240\n") t utf-8-unix
for-write cp932 "﻿あ" nil nil (japanese-cp932-unix . " \202\240") t utf-8-unix
for-write cp932 "あ\15\n" nil nil (japanese-cp932-unix . "\202\240\15\n") t utf-8-unix
for-write cp932 "\351\n" nil nil (japanese-cp932-unix . "\351\n") t utf-8-unix
for-write cp932 ";; -*- coding: euc-jp -*-\nあ\n" nil nil (japanese-cp932-unix . ";; -*- coding: euc-jp -*-\n\202\240\n") t utf-8-unix
for-write cp932 ";; -*- coding: euc-jp -*-\nあ\n" t nil (japanese-cp932-unix . ";; -*- coding: euc-jp -*-\n\202\240\n") t utf-8-unix
for-write cp932 ";; -*- coding: euc-jp -*-\né\n" nil nil (japanese-cp932-unix . ";; -*- coding: euc-jp -*-\n \n") t utf-8-unix
for-write cp932 ";; -*- coding: euc-jp -*-\né\n" t nil (japanese-cp932-unix . ";; -*- coding: euc-jp -*-\n \n") t utf-8-unix
bfcs cp932 "" nil (japanese-cp932-unix . "") t
bfcs cp932 "abc\n" nil (japanese-cp932-unix . "abc\n") t
bfcs cp932 "日本語\nカナ\n" nil (japanese-cp932-unix . "\223\372\226{\214\352\n\203J\203i\n") t
bfcs cp932 "é\n" nil (utf-8-unix . "\303\251\n") t
bfcs cp932 "aあéb\n" nil (utf-8-unix . "a\343\201\202\303\251b\n") t
bfcs cp932 "～①\n" nil (japanese-cp932-unix . "\201`\207@\n") t
bfcs cp932 "한글\n" nil (utf-8-unix . "\355\225\234\352\270\200\n") t
bfcs cp932 "😀\n" nil (utf-8-unix . "\360\237\230\200\n") t
ask (1 4) 2 ((japanese-cp932-unix utf-8-unix) nil) raw-text
bfcs cp932 "\377あ\n" nil (raw-text-unix . "\377\343\201\202\n") t
bfcs cp932 "﻿あ" nil (utf-8-unix . "\357\273\277\343\201\202") t
bfcs cp932 "あ\15\n" nil (japanese-cp932-unix . "\202\240\15\n") t
ask (1 3) 2 ((japanese-cp932-unix utf-8-unix) nil) raw-text
bfcs cp932 "\351\n" nil (raw-text-unix . "\351\n") t
bfcs cp932 ";; -*- coding: euc-jp -*-\nあ\n" nil (japanese-iso-8bit-unix . ";; -*- coding: euc-jp -*-\n\244\242\n") t
bfcs cp932 ";; -*- coding: euc-jp -*-\né\n" nil (japanese-iso-8bit-unix . ";; -*- coding: euc-jp -*-\n\217\253\261\n") t
for-write iso-2022-jp "" nil nil (iso-2022-jp-unix . "") t utf-8-unix
for-write iso-2022-jp "abc\n" nil nil (iso-2022-jp-unix . "abc\n") t utf-8-unix
for-write iso-2022-jp "日本語\nカナ\n" nil nil (iso-2022-jp-unix . "\33$BF|K\\8l\33(B\n\33$B%+%J\33(B\n") t utf-8-unix
for-write iso-2022-jp "é\n" nil nil (iso-2022-jp-unix . " \n") t utf-8-unix
for-write iso-2022-jp "aあéb\n" nil nil (iso-2022-jp-unix . "a\33$B$\"\33(B b\n") t utf-8-unix
for-write iso-2022-jp "～①\n" nil nil (iso-2022-jp-unix . "  \n") t utf-8-unix
for-write iso-2022-jp "한글\n" nil nil (iso-2022-jp-unix . "  \n") t utf-8-unix
for-write iso-2022-jp "😀\n" nil nil (iso-2022-jp-unix . " \n") t utf-8-unix
for-write iso-2022-jp "\377あ\n" nil nil (iso-2022-jp-unix . "\377\33$B$\"\33(B\n") t utf-8-unix
for-write iso-2022-jp "﻿あ" nil nil (iso-2022-jp-unix . " \33$B$\"") t utf-8-unix
for-write iso-2022-jp "あ\15\n" nil nil (iso-2022-jp-unix . "\33$B$\"\33(B\15\n") t utf-8-unix
for-write iso-2022-jp "\351\n" nil nil (iso-2022-jp-unix . "\351\n") t utf-8-unix
for-write iso-2022-jp ";; -*- coding: euc-jp -*-\nあ\n" nil nil (iso-2022-jp-unix . ";; -*- coding: euc-jp -*-\n\33$B$\"\33(B\n") t utf-8-unix
for-write iso-2022-jp ";; -*- coding: euc-jp -*-\nあ\n" t nil (iso-2022-jp-unix . ";; -*- coding: euc-jp -*-\n\33$B$\"\33(B\n") t utf-8-unix
for-write iso-2022-jp ";; -*- coding: euc-jp -*-\né\n" nil nil (iso-2022-jp-unix . ";; -*- coding: euc-jp -*-\n \n") t utf-8-unix
for-write iso-2022-jp ";; -*- coding: euc-jp -*-\né\n" t nil (iso-2022-jp-unix . ";; -*- coding: euc-jp -*-\n \n") t utf-8-unix
bfcs iso-2022-jp "" nil (iso-2022-jp-unix . "") t
bfcs iso-2022-jp "abc\n" nil (iso-2022-jp-unix . "abc\n") t
bfcs iso-2022-jp "日本語\nカナ\n" nil (iso-2022-jp-unix . "\33$BF|K\\8l\33(B\n\33$B%+%J\33(B\n") t
bfcs iso-2022-jp "é\n" nil (utf-8-unix . "\303\251\n") t
bfcs iso-2022-jp "aあéb\n" nil (utf-8-unix . "a\343\201\202\303\251b\n") t
bfcs iso-2022-jp "～①\n" nil (utf-8-unix . "\357\275\236\342\221\240\n") t
bfcs iso-2022-jp "한글\n" nil (utf-8-unix . "\355\225\234\352\270\200\n") t
bfcs iso-2022-jp "😀\n" nil (utf-8-unix . "\360\237\230\200\n") t
ask (1 4) 2 ((iso-2022-jp-unix utf-8-unix) nil) raw-text
bfcs iso-2022-jp "\377あ\n" nil (raw-text-unix . "\377\343\201\202\n") t
bfcs iso-2022-jp "﻿あ" nil (utf-8-unix . "\357\273\277\343\201\202") t
bfcs iso-2022-jp "あ\15\n" nil (iso-2022-jp-unix . "\33$B$\"\33(B\15\n") t
ask (1 3) 2 ((iso-2022-jp-unix utf-8-unix) nil) raw-text
bfcs iso-2022-jp "\351\n" nil (raw-text-unix . "\351\n") t
bfcs iso-2022-jp ";; -*- coding: euc-jp -*-\nあ\n" nil (japanese-iso-8bit-unix . ";; -*- coding: euc-jp -*-\n\244\242\n") t
bfcs iso-2022-jp ";; -*- coding: euc-jp -*-\né\n" nil (japanese-iso-8bit-unix . ";; -*- coding: euc-jp -*-\n\217\253\261\n") t
for-write iso-2022-jp-dos "" nil nil (iso-2022-jp-dos . "") t utf-8-unix
for-write iso-2022-jp-dos "abc\n" nil nil (iso-2022-jp-dos . "abc\15\n") t utf-8-unix
for-write iso-2022-jp-dos "日本語\nカナ\n" nil nil (iso-2022-jp-dos . "\33$BF|K\\8l\33(B\15\n\33$B%+%J\33(B\15\n") t utf-8-unix
for-write iso-2022-jp-dos "é\n" nil nil (iso-2022-jp-dos . " \15\n") t utf-8-unix
for-write iso-2022-jp-dos "aあéb\n" nil nil (iso-2022-jp-dos . "a\33$B$\"\33(B b\15\n") t utf-8-unix
for-write iso-2022-jp-dos "～①\n" nil nil (iso-2022-jp-dos . "  \15\n") t utf-8-unix
for-write iso-2022-jp-dos "한글\n" nil nil (iso-2022-jp-dos . "  \15\n") t utf-8-unix
for-write iso-2022-jp-dos "😀\n" nil nil (iso-2022-jp-dos . " \15\n") t utf-8-unix
for-write iso-2022-jp-dos "\377あ\n" nil nil (iso-2022-jp-dos . "\377\33$B$\"\33(B\15\n") t utf-8-unix
for-write iso-2022-jp-dos "﻿あ" nil nil (iso-2022-jp-dos . " \33$B$\"") t utf-8-unix
for-write iso-2022-jp-dos "あ\15\n" nil nil (iso-2022-jp-dos . "\33$B$\"\33(B\15\15\n") t utf-8-unix
for-write iso-2022-jp-dos "\351\n" nil nil (iso-2022-jp-dos . "\351\15\n") t utf-8-unix
for-write iso-2022-jp-dos ";; -*- coding: euc-jp -*-\nあ\n" nil nil (iso-2022-jp-dos . ";; -*- coding: euc-jp -*-\15\n\33$B$\"\33(B\15\n") t utf-8-unix
for-write iso-2022-jp-dos ";; -*- coding: euc-jp -*-\nあ\n" t nil (iso-2022-jp-dos . ";; -*- coding: euc-jp -*-\15\n\33$B$\"\33(B\15\n") t utf-8-unix
for-write iso-2022-jp-dos ";; -*- coding: euc-jp -*-\né\n" nil nil (iso-2022-jp-dos . ";; -*- coding: euc-jp -*-\15\n \15\n") t utf-8-unix
for-write iso-2022-jp-dos ";; -*- coding: euc-jp -*-\né\n" t nil (iso-2022-jp-dos . ";; -*- coding: euc-jp -*-\15\n \15\n") t utf-8-unix
bfcs iso-2022-jp-dos "" nil (iso-2022-jp-dos . "") t
bfcs iso-2022-jp-dos "abc\n" nil (iso-2022-jp-dos . "abc\15\n") t
bfcs iso-2022-jp-dos "日本語\nカナ\n" nil (iso-2022-jp-dos . "\33$BF|K\\8l\33(B\15\n\33$B%+%J\33(B\15\n") t
bfcs iso-2022-jp-dos "é\n" nil (utf-8-dos . "\303\251\15\n") t
bfcs iso-2022-jp-dos "aあéb\n" nil (utf-8-dos . "a\343\201\202\303\251b\15\n") t
bfcs iso-2022-jp-dos "～①\n" nil (utf-8-dos . "\357\275\236\342\221\240\15\n") t
bfcs iso-2022-jp-dos "한글\n" nil (utf-8-dos . "\355\225\234\352\270\200\15\n") t
bfcs iso-2022-jp-dos "😀\n" nil (utf-8-dos . "\360\237\230\200\15\n") t
ask (1 4) 2 ((iso-2022-jp-dos utf-8-dos) nil) raw-text
bfcs iso-2022-jp-dos "\377あ\n" nil (raw-text-unix . "\377\343\201\202\n") t
bfcs iso-2022-jp-dos "﻿あ" nil (utf-8-dos . "\357\273\277\343\201\202") t
bfcs iso-2022-jp-dos "あ\15\n" nil (iso-2022-jp-dos . "\33$B$\"\33(B\15\15\n") t
ask (1 3) 2 ((iso-2022-jp-dos utf-8-dos) nil) raw-text
bfcs iso-2022-jp-dos "\351\n" nil (raw-text-unix . "\351\n") t
bfcs iso-2022-jp-dos ";; -*- coding: euc-jp -*-\nあ\n" nil (japanese-iso-8bit-dos . ";; -*- coding: euc-jp -*-\15\n\244\242\15\n") t
bfcs iso-2022-jp-dos ";; -*- coding: euc-jp -*-\né\n" nil (japanese-iso-8bit-dos . ";; -*- coding: euc-jp -*-\15\n\217\253\261\15\n") t
for-write utf-16 "" nil nil (utf-16-unix . "") t utf-8-unix
for-write utf-16 "abc\n" nil nil (utf-16-unix . "\376\377\0a\0b\0c\0\n") t utf-8-unix
for-write utf-16 "日本語\nカナ\n" nil nil (utf-16-unix . "\376\377e\345g,\212\236\0\n0\2530\312\0\n") t utf-8-unix
for-write utf-16 "é\n" nil nil (utf-16-unix . "\376\377\0\351\0\n") t utf-8-unix
for-write utf-16 "aあéb\n" nil nil (utf-16-unix . "\376\377\0a0B\0\351\0b\0\n") t utf-8-unix
for-write utf-16 "～①\n" nil nil (utf-16-unix . "\376\377\377^$`\0\n") t utf-8-unix
for-write utf-16 "한글\n" nil nil (utf-16-unix . "\376\377\325\\\256\0\0\n") t utf-8-unix
for-write utf-16 "😀\n" nil nil (utf-16-unix . "\376\377\330=\336\0\0\n") t utf-8-unix
for-write utf-16 "\377あ\n" nil nil (utf-16-unix . "\376\377\0 0B\0\n") t utf-8-unix
for-write utf-16 "﻿あ" nil nil (utf-16-unix . "\376\377\376\3770B") t utf-8-unix
for-write utf-16 "あ\15\n" nil nil (utf-16-unix . "\376\3770B\0\15\0\n") t utf-8-unix
for-write utf-16 "\351\n" nil nil (utf-16-unix . "\376\377\0 \0\n") t utf-8-unix
for-write utf-16 ";; -*- coding: euc-jp -*-\nあ\n" nil nil (utf-16-unix . "\376\377\0;\0;\0 \0-\0*\0-\0 \0c\0o\0d\0i\0n\0g\0:\0 \0e\0u\0c\0-\0j\0p\0 \0-\0*\0-\0\n0B\0\n") t utf-8-unix
for-write utf-16 ";; -*- coding: euc-jp -*-\nあ\n" t nil (utf-16-unix . "\376\377\0;\0;\0 \0-\0*\0-\0 \0c\0o\0d\0i\0n\0g\0:\0 \0e\0u\0c\0-\0j\0p\0 \0-\0*\0-\0\n0B\0\n") t utf-8-unix
for-write utf-16 ";; -*- coding: euc-jp -*-\né\n" nil nil (utf-16-unix . "\376\377\0;\0;\0 \0-\0*\0-\0 \0c\0o\0d\0i\0n\0g\0:\0 \0e\0u\0c\0-\0j\0p\0 \0-\0*\0-\0\n\0\351\0\n") t utf-8-unix
for-write utf-16 ";; -*- coding: euc-jp -*-\né\n" t nil (utf-16-unix . "\376\377\0;\0;\0 \0-\0*\0-\0 \0c\0o\0d\0i\0n\0g\0:\0 \0e\0u\0c\0-\0j\0p\0 \0-\0*\0-\0\n\0\351\0\n") t utf-8-unix
bfcs utf-16 "" nil (utf-16-unix . "") t
bfcs utf-16 "abc\n" nil (utf-16-unix . "\376\377\0a\0b\0c\0\n") t
bfcs utf-16 "日本語\nカナ\n" nil (utf-16-unix . "\376\377e\345g,\212\236\0\n0\2530\312\0\n") t
bfcs utf-16 "é\n" nil (utf-16-unix . "\376\377\0\351\0\n") t
bfcs utf-16 "aあéb\n" nil (utf-16-unix . "\376\377\0a0B\0\351\0b\0\n") t
bfcs utf-16 "～①\n" nil (utf-16-unix . "\376\377\377^$`\0\n") t
bfcs utf-16 "한글\n" nil (utf-16-unix . "\376\377\325\\\256\0\0\n") t
bfcs utf-16 "😀\n" nil (utf-16-unix . "\376\377\330=\336\0\0\n") t
ask (1 4) 2 ((utf-16-unix utf-8-unix) nil) raw-text
bfcs utf-16 "\377あ\n" nil (raw-text-unix . "\377\343\201\202\n") t
bfcs utf-16 "﻿あ" nil (utf-16-unix . "\376\377\376\3770B") t
bfcs utf-16 "あ\15\n" nil (utf-16-unix . "\376\3770B\0\15\0\n") t
ask (1 3) 2 ((utf-16-unix utf-8-unix) nil) raw-text
bfcs utf-16 "\351\n" nil (raw-text-unix . "\351\n") t
bfcs utf-16 ";; -*- coding: euc-jp -*-\nあ\n" nil (japanese-iso-8bit-unix . ";; -*- coding: euc-jp -*-\n\244\242\n") t
bfcs utf-16 ";; -*- coding: euc-jp -*-\né\n" nil (japanese-iso-8bit-unix . ";; -*- coding: euc-jp -*-\n\217\253\261\n") t
for-write utf-16le "" nil nil (utf-16le-unix . "") t utf-8-unix
for-write utf-16le "abc\n" nil nil (utf-16le-unix . "a\0b\0c\0\n\0") t utf-8-unix
for-write utf-16le "日本語\nカナ\n" nil nil (utf-16le-unix . "\345e,g\236\212\n\0\2530\3120\n\0") t utf-8-unix
for-write utf-16le "é\n" nil nil (utf-16le-unix . "\351\0\n\0") t utf-8-unix
for-write utf-16le "aあéb\n" nil nil (utf-16le-unix . "a\0B0\351\0b\0\n\0") t utf-8-unix
for-write utf-16le "～①\n" nil nil (utf-16le-unix . "^\377`$\n\0") t utf-8-unix
for-write utf-16le "한글\n" nil nil (utf-16le-unix . "\\\325\0\256\n\0") t utf-8-unix
for-write utf-16le "😀\n" nil nil (utf-16le-unix . "=\330\0\336\n\0") t utf-8-unix
for-write utf-16le "\377あ\n" nil nil (utf-16le-unix . " \0B0\n\0") t utf-8-unix
for-write utf-16le "﻿あ" nil nil (utf-16le-unix . "\377\376B0") t utf-8-unix
for-write utf-16le "あ\15\n" nil nil (utf-16le-unix . "B0\15\0\n\0") t utf-8-unix
for-write utf-16le "\351\n" nil nil (utf-16le-unix . " \0\n\0") t utf-8-unix
for-write utf-16le ";; -*- coding: euc-jp -*-\nあ\n" nil nil (utf-16le-unix . ";\0;\0 \0-\0*\0-\0 \0c\0o\0d\0i\0n\0g\0:\0 \0e\0u\0c\0-\0j\0p\0 \0-\0*\0-\0\n\0B0\n\0") t utf-8-unix
for-write utf-16le ";; -*- coding: euc-jp -*-\nあ\n" t nil (utf-16le-unix . ";\0;\0 \0-\0*\0-\0 \0c\0o\0d\0i\0n\0g\0:\0 \0e\0u\0c\0-\0j\0p\0 \0-\0*\0-\0\n\0B0\n\0") t utf-8-unix
for-write utf-16le ";; -*- coding: euc-jp -*-\né\n" nil nil (utf-16le-unix . ";\0;\0 \0-\0*\0-\0 \0c\0o\0d\0i\0n\0g\0:\0 \0e\0u\0c\0-\0j\0p\0 \0-\0*\0-\0\n\0\351\0\n\0") t utf-8-unix
for-write utf-16le ";; -*- coding: euc-jp -*-\né\n" t nil (utf-16le-unix . ";\0;\0 \0-\0*\0-\0 \0c\0o\0d\0i\0n\0g\0:\0 \0e\0u\0c\0-\0j\0p\0 \0-\0*\0-\0\n\0\351\0\n\0") t utf-8-unix
bfcs utf-16le "" nil (utf-16le-unix . "") t
bfcs utf-16le "abc\n" nil (utf-16le-unix . "a\0b\0c\0\n\0") t
bfcs utf-16le "日本語\nカナ\n" nil (utf-16le-unix . "\345e,g\236\212\n\0\2530\3120\n\0") t
bfcs utf-16le "é\n" nil (utf-16le-unix . "\351\0\n\0") t
bfcs utf-16le "aあéb\n" nil (utf-16le-unix . "a\0B0\351\0b\0\n\0") t
bfcs utf-16le "～①\n" nil (utf-16le-unix . "^\377`$\n\0") t
bfcs utf-16le "한글\n" nil (utf-16le-unix . "\\\325\0\256\n\0") t
bfcs utf-16le "😀\n" nil (utf-16le-unix . "=\330\0\336\n\0") t
ask (1 4) 2 ((utf-16le-unix utf-8-unix) nil) raw-text
bfcs utf-16le "\377あ\n" nil (raw-text-unix . "\377\343\201\202\n") t
bfcs utf-16le "﻿あ" nil (utf-16le-unix . "\377\376B0") t
bfcs utf-16le "あ\15\n" nil (utf-16le-unix . "B0\15\0\n\0") t
ask (1 3) 2 ((utf-16le-unix utf-8-unix) nil) raw-text
bfcs utf-16le "\351\n" nil (raw-text-unix . "\351\n") t
bfcs utf-16le ";; -*- coding: euc-jp -*-\nあ\n" nil (japanese-iso-8bit-unix . ";; -*- coding: euc-jp -*-\n\244\242\n") t
bfcs utf-16le ";; -*- coding: euc-jp -*-\né\n" nil (japanese-iso-8bit-unix . ";; -*- coding: euc-jp -*-\n\217\253\261\n") t
for-write utf-8-with-signature "" nil nil (utf-8-with-signature-unix . "") t utf-8-unix
for-write utf-8-with-signature "abc\n" nil nil (utf-8-with-signature-unix . "\357\273\277abc\n") t utf-8-unix
for-write utf-8-with-signature "日本語\nカナ\n" nil nil (utf-8-with-signature-unix . "\357\273\277\346\227\245\346\234\254\350\252\236\n\343\202\253\343\203\212\n") t utf-8-unix
for-write utf-8-with-signature "é\n" nil nil (utf-8-with-signature-unix . "\357\273\277\303\251\n") t utf-8-unix
for-write utf-8-with-signature "aあéb\n" nil nil (utf-8-with-signature-unix . "\357\273\277a\343\201\202\303\251b\n") t utf-8-unix
for-write utf-8-with-signature "～①\n" nil nil (utf-8-with-signature-unix . "\357\273\277\357\275\236\342\221\240\n") t utf-8-unix
for-write utf-8-with-signature "한글\n" nil nil (utf-8-with-signature-unix . "\357\273\277\355\225\234\352\270\200\n") t utf-8-unix
for-write utf-8-with-signature "😀\n" nil nil (utf-8-with-signature-unix . "\357\273\277\360\237\230\200\n") t utf-8-unix
for-write utf-8-with-signature "\377あ\n" nil nil (utf-8-with-signature-unix . "\357\273\277\377\343\201\202\n") t utf-8-unix
for-write utf-8-with-signature "﻿あ" nil nil (utf-8-with-signature-unix . "\357\273\277\357\273\277\343\201\202") t utf-8-unix
for-write utf-8-with-signature "あ\15\n" nil nil (utf-8-with-signature-unix . "\357\273\277\343\201\202\15\n") t utf-8-unix
for-write utf-8-with-signature "\351\n" nil nil (utf-8-with-signature-unix . "\357\273\277\351\n") t utf-8-unix
for-write utf-8-with-signature ";; -*- coding: euc-jp -*-\nあ\n" nil nil (utf-8-with-signature-unix . "\357\273\277;; -*- coding: euc-jp -*-\n\343\201\202\n") t utf-8-unix
for-write utf-8-with-signature ";; -*- coding: euc-jp -*-\nあ\n" t nil (utf-8-with-signature-unix . "\357\273\277;; -*- coding: euc-jp -*-\n\343\201\202\n") t utf-8-unix
for-write utf-8-with-signature ";; -*- coding: euc-jp -*-\né\n" nil nil (utf-8-with-signature-unix . "\357\273\277;; -*- coding: euc-jp -*-\n\303\251\n") t utf-8-unix
for-write utf-8-with-signature ";; -*- coding: euc-jp -*-\né\n" t nil (utf-8-with-signature-unix . "\357\273\277;; -*- coding: euc-jp -*-\n\303\251\n") t utf-8-unix
bfcs utf-8-with-signature "" nil (utf-8-with-signature-unix . "") t
bfcs utf-8-with-signature "abc\n" nil (utf-8-with-signature-unix . "\357\273\277abc\n") t
bfcs utf-8-with-signature "日本語\nカナ\n" nil (utf-8-with-signature-unix . "\357\273\277\346\227\245\346\234\254\350\252\236\n\343\202\253\343\203\212\n") t
bfcs utf-8-with-signature "é\n" nil (utf-8-with-signature-unix . "\357\273\277\303\251\n") t
bfcs utf-8-with-signature "aあéb\n" nil (utf-8-with-signature-unix . "\357\273\277a\343\201\202\303\251b\n") t
bfcs utf-8-with-signature "～①\n" nil (utf-8-with-signature-unix . "\357\273\277\357\275\236\342\221\240\n") t
bfcs utf-8-with-signature "한글\n" nil (utf-8-with-signature-unix . "\357\273\277\355\225\234\352\270\200\n") t
bfcs utf-8-with-signature "😀\n" nil (utf-8-with-signature-unix . "\357\273\277\360\237\230\200\n") t
ask (1 4) 2 ((utf-8-with-signature-unix utf-8-unix) nil) raw-text
bfcs utf-8-with-signature "\377あ\n" nil (raw-text-unix . "\377\343\201\202\n") t
bfcs utf-8-with-signature "﻿あ" nil (utf-8-with-signature-unix . "\357\273\277\357\273\277\343\201\202") t
bfcs utf-8-with-signature "あ\15\n" nil (utf-8-with-signature-unix . "\357\273\277\343\201\202\15\n") t
ask (1 3) 2 ((utf-8-with-signature-unix utf-8-unix) nil) raw-text
bfcs utf-8-with-signature "\351\n" nil (raw-text-unix . "\351\n") t
bfcs utf-8-with-signature ";; -*- coding: euc-jp -*-\nあ\n" nil (japanese-iso-8bit-unix . ";; -*- coding: euc-jp -*-\n\244\242\n") t
bfcs utf-8-with-signature ";; -*- coding: euc-jp -*-\né\n" nil (japanese-iso-8bit-unix . ";; -*- coding: euc-jp -*-\n\217\253\261\n") t
for-write utf-8-dos "" nil nil (utf-8-dos . "") t utf-8-unix
for-write utf-8-dos "abc\n" nil nil (utf-8-dos . "abc\15\n") t utf-8-unix
for-write utf-8-dos "日本語\nカナ\n" nil nil (utf-8-dos . "\346\227\245\346\234\254\350\252\236\15\n\343\202\253\343\203\212\15\n") t utf-8-unix
for-write utf-8-dos "é\n" nil nil (utf-8-dos . "\303\251\15\n") t utf-8-unix
for-write utf-8-dos "aあéb\n" nil nil (utf-8-dos . "a\343\201\202\303\251b\15\n") t utf-8-unix
for-write utf-8-dos "～①\n" nil nil (utf-8-dos . "\357\275\236\342\221\240\15\n") t utf-8-unix
for-write utf-8-dos "한글\n" nil nil (utf-8-dos . "\355\225\234\352\270\200\15\n") t utf-8-unix
for-write utf-8-dos "😀\n" nil nil (utf-8-dos . "\360\237\230\200\15\n") t utf-8-unix
for-write utf-8-dos "\377あ\n" nil nil (utf-8-dos . "\377\343\201\202\15\n") t utf-8-unix
for-write utf-8-dos "﻿あ" nil nil (utf-8-dos . "\357\273\277\343\201\202") t utf-8-unix
for-write utf-8-dos "あ\15\n" nil nil (utf-8-dos . "\343\201\202\15\15\n") t utf-8-unix
for-write utf-8-dos "\351\n" nil nil (utf-8-dos . "\351\15\n") t utf-8-unix
for-write utf-8-dos ";; -*- coding: euc-jp -*-\nあ\n" nil nil (utf-8-dos . ";; -*- coding: euc-jp -*-\15\n\343\201\202\15\n") t utf-8-unix
for-write utf-8-dos ";; -*- coding: euc-jp -*-\nあ\n" t nil (utf-8-dos . ";; -*- coding: euc-jp -*-\15\n\343\201\202\15\n") t utf-8-unix
for-write utf-8-dos ";; -*- coding: euc-jp -*-\né\n" nil nil (utf-8-dos . ";; -*- coding: euc-jp -*-\15\n\303\251\15\n") t utf-8-unix
for-write utf-8-dos ";; -*- coding: euc-jp -*-\né\n" t nil (utf-8-dos . ";; -*- coding: euc-jp -*-\15\n\303\251\15\n") t utf-8-unix
bfcs utf-8-dos "" nil (utf-8-dos . "") t
bfcs utf-8-dos "abc\n" nil (utf-8-dos . "abc\15\n") t
bfcs utf-8-dos "日本語\nカナ\n" nil (utf-8-dos . "\346\227\245\346\234\254\350\252\236\15\n\343\202\253\343\203\212\15\n") t
bfcs utf-8-dos "é\n" nil (utf-8-dos . "\303\251\15\n") t
bfcs utf-8-dos "aあéb\n" nil (utf-8-dos . "a\343\201\202\303\251b\15\n") t
bfcs utf-8-dos "～①\n" nil (utf-8-dos . "\357\275\236\342\221\240\15\n") t
bfcs utf-8-dos "한글\n" nil (utf-8-dos . "\355\225\234\352\270\200\15\n") t
bfcs utf-8-dos "😀\n" nil (utf-8-dos . "\360\237\230\200\15\n") t
ask (1 4) 2 ((utf-8-dos) nil) raw-text
bfcs utf-8-dos "\377あ\n" nil (raw-text-unix . "\377\343\201\202\n") t
bfcs utf-8-dos "﻿あ" nil (utf-8-dos . "\357\273\277\343\201\202") t
bfcs utf-8-dos "あ\15\n" nil (utf-8-dos . "\343\201\202\15\15\n") t
ask (1 3) 2 ((utf-8-dos) nil) raw-text
bfcs utf-8-dos "\351\n" nil (raw-text-unix . "\351\n") t
bfcs utf-8-dos ";; -*- coding: euc-jp -*-\nあ\n" nil (japanese-iso-8bit-dos . ";; -*- coding: euc-jp -*-\15\n\244\242\15\n") t
bfcs utf-8-dos ";; -*- coding: euc-jp -*-\né\n" nil (japanese-iso-8bit-dos . ";; -*- coding: euc-jp -*-\15\n\217\253\261\15\n") t
for-write iso-latin-1 "" nil nil (iso-latin-1-unix . "") t utf-8-unix
for-write iso-latin-1 "abc\n" nil nil (iso-latin-1-unix . "abc\n") t utf-8-unix
for-write iso-latin-1 "日本語\nカナ\n" nil nil (iso-latin-1-unix . "   \n  \n") t utf-8-unix
for-write iso-latin-1 "é\n" nil nil (iso-latin-1-unix . "\351\n") t utf-8-unix
for-write iso-latin-1 "aあéb\n" nil nil (iso-latin-1-unix . "a \351b\n") t utf-8-unix
for-write iso-latin-1 "～①\n" nil nil (iso-latin-1-unix . "  \n") t utf-8-unix
for-write iso-latin-1 "한글\n" nil nil (iso-latin-1-unix . "  \n") t utf-8-unix
for-write iso-latin-1 "😀\n" nil nil (iso-latin-1-unix . " \n") t utf-8-unix
for-write iso-latin-1 "\377あ\n" nil nil (iso-latin-1-unix . "\377 \n") t utf-8-unix
for-write iso-latin-1 "﻿あ" nil nil (iso-latin-1-unix . "  ") t utf-8-unix
for-write iso-latin-1 "あ\15\n" nil nil (iso-latin-1-unix . " \15\n") t utf-8-unix
for-write iso-latin-1 "\351\n" nil nil (iso-latin-1-unix . "\351\n") t utf-8-unix
for-write iso-latin-1 ";; -*- coding: euc-jp -*-\nあ\n" nil nil (iso-latin-1-unix . ";; -*- coding: euc-jp -*-\n \n") t utf-8-unix
for-write iso-latin-1 ";; -*- coding: euc-jp -*-\nあ\n" t nil (iso-latin-1-unix . ";; -*- coding: euc-jp -*-\n \n") t utf-8-unix
for-write iso-latin-1 ";; -*- coding: euc-jp -*-\né\n" nil nil (iso-latin-1-unix . ";; -*- coding: euc-jp -*-\n\351\n") t utf-8-unix
for-write iso-latin-1 ";; -*- coding: euc-jp -*-\né\n" t nil (iso-latin-1-unix . ";; -*- coding: euc-jp -*-\n\351\n") t utf-8-unix
bfcs iso-latin-1 "" nil (iso-latin-1-unix . "") t
bfcs iso-latin-1 "abc\n" nil (iso-latin-1-unix . "abc\n") t
bfcs iso-latin-1 "日本語\nカナ\n" nil (utf-8-unix . "\346\227\245\346\234\254\350\252\236\n\343\202\253\343\203\212\n") t
bfcs iso-latin-1 "é\n" nil (iso-latin-1-unix . "\351\n") t
bfcs iso-latin-1 "aあéb\n" nil (utf-8-unix . "a\343\201\202\303\251b\n") t
bfcs iso-latin-1 "～①\n" nil (utf-8-unix . "\357\275\236\342\221\240\n") t
bfcs iso-latin-1 "한글\n" nil (utf-8-unix . "\355\225\234\352\270\200\n") t
bfcs iso-latin-1 "😀\n" nil (utf-8-unix . "\360\237\230\200\n") t
ask (1 4) 2 ((iso-latin-1-unix utf-8-unix) nil) raw-text
bfcs iso-latin-1 "\377あ\n" nil (raw-text-unix . "\377\343\201\202\n") t
bfcs iso-latin-1 "﻿あ" nil (utf-8-unix . "\357\273\277\343\201\202") t
bfcs iso-latin-1 "あ\15\n" nil (utf-8-unix . "\343\201\202\15\n") t
ask (1 3) 2 ((iso-latin-1-unix utf-8-unix) nil) raw-text
bfcs iso-latin-1 "\351\n" nil (raw-text-unix . "\351\n") t
bfcs iso-latin-1 ";; -*- coding: euc-jp -*-\nあ\n" nil (japanese-iso-8bit-unix . ";; -*- coding: euc-jp -*-\n\244\242\n") t
bfcs iso-latin-1 ";; -*- coding: euc-jp -*-\né\n" nil (japanese-iso-8bit-unix . ";; -*- coding: euc-jp -*-\n\217\253\261\n") t
for-write euc-jp-mac "" nil nil (euc-jp-mac . "") t utf-8-unix
for-write euc-jp-mac "abc\n" nil nil (euc-jp-mac . "abc\15") t utf-8-unix
for-write euc-jp-mac "日本語\nカナ\n" nil nil (euc-jp-mac . "\306\374\313\334\270\354\15\245\253\245\312\15") t utf-8-unix
for-write euc-jp-mac "é\n" nil nil (euc-jp-mac . "\217\253\261\15") t utf-8-unix
for-write euc-jp-mac "aあéb\n" nil nil (euc-jp-mac . "a\244\242\217\253\261b\15") t utf-8-unix
for-write euc-jp-mac "～①\n" nil nil (euc-jp-mac . "\217\242\267 \15") t utf-8-unix
for-write euc-jp-mac "한글\n" nil nil (euc-jp-mac . "  \15") t utf-8-unix
for-write euc-jp-mac "😀\n" nil nil (euc-jp-mac . " \15") t utf-8-unix
for-write euc-jp-mac "\377あ\n" nil nil (euc-jp-mac . "\377\244\242\15") t utf-8-unix
for-write euc-jp-mac "﻿あ" nil nil (euc-jp-mac . " \244\242") t utf-8-unix
for-write euc-jp-mac "あ\15\n" nil nil (euc-jp-mac . "\244\242\15\15") t utf-8-unix
for-write euc-jp-mac "\351\n" nil nil (euc-jp-mac . "\351\15") t utf-8-unix
for-write euc-jp-mac ";; -*- coding: euc-jp -*-\nあ\n" nil nil (euc-jp-mac . ";; -*- coding: euc-jp -*-\15\244\242\15") t utf-8-unix
for-write euc-jp-mac ";; -*- coding: euc-jp -*-\nあ\n" t nil (euc-jp-mac . ";; -*- coding: euc-jp -*-\15\244\242\15") t utf-8-unix
for-write euc-jp-mac ";; -*- coding: euc-jp -*-\né\n" nil nil (euc-jp-mac . ";; -*- coding: euc-jp -*-\15\217\253\261\15") t utf-8-unix
for-write euc-jp-mac ";; -*- coding: euc-jp -*-\né\n" t nil (euc-jp-mac . ";; -*- coding: euc-jp -*-\15\217\253\261\15") t utf-8-unix
bfcs euc-jp-mac "" nil (euc-jp-mac . "") t
bfcs euc-jp-mac "abc\n" nil (euc-jp-mac . "abc\15") t
bfcs euc-jp-mac "日本語\nカナ\n" nil (euc-jp-mac . "\306\374\313\334\270\354\15\245\253\245\312\15") t
bfcs euc-jp-mac "é\n" nil (euc-jp-mac . "\217\253\261\15") t
bfcs euc-jp-mac "aあéb\n" nil (euc-jp-mac . "a\244\242\217\253\261b\15") t
bfcs euc-jp-mac "～①\n" nil (utf-8-mac . "\357\275\236\342\221\240\15") t
bfcs euc-jp-mac "한글\n" nil (utf-8-mac . "\355\225\234\352\270\200\15") t
bfcs euc-jp-mac "😀\n" nil (utf-8-mac . "\360\237\230\200\15") t
ask (1 4) 2 ((euc-jp-mac utf-8-mac) nil) raw-text
bfcs euc-jp-mac "\377あ\n" nil (raw-text-unix . "\377\343\201\202\n") t
bfcs euc-jp-mac "﻿あ" nil (utf-8-mac . "\357\273\277\343\201\202") t
bfcs euc-jp-mac "あ\15\n" nil (euc-jp-mac . "\244\242\15\15") t
ask (1 3) 2 ((euc-jp-mac utf-8-mac) nil) raw-text
bfcs euc-jp-mac "\351\n" nil (raw-text-unix . "\351\n") t
bfcs euc-jp-mac ";; -*- coding: euc-jp -*-\nあ\n" nil (japanese-iso-8bit-mac . ";; -*- coding: euc-jp -*-\15\244\242\15") t
bfcs euc-jp-mac ";; -*- coding: euc-jp -*-\né\n" nil (japanese-iso-8bit-mac . ";; -*- coding: euc-jp -*-\15\217\253\261\15") t
for-write raw-text "" nil nil (raw-text-unix . "") t utf-8-unix
for-write raw-text "abc\n" nil nil (raw-text-unix . "abc\n") t utf-8-unix
for-write raw-text "日本語\nカナ\n" nil nil (raw-text-unix . "\346\227\245\346\234\254\350\252\236\n\343\202\253\343\203\212\n") t utf-8-unix
for-write raw-text "é\n" nil nil (raw-text-unix . "\303\251\n") t utf-8-unix
for-write raw-text "aあéb\n" nil nil (raw-text-unix . "a\343\201\202\303\251b\n") t utf-8-unix
for-write raw-text "～①\n" nil nil (raw-text-unix . "\357\275\236\342\221\240\n") t utf-8-unix
for-write raw-text "한글\n" nil nil (raw-text-unix . "\355\225\234\352\270\200\n") t utf-8-unix
for-write raw-text "😀\n" nil nil (raw-text-unix . "\360\237\230\200\n") t utf-8-unix
for-write raw-text "\377あ\n" nil nil (raw-text-unix . "\377\343\201\202\n") t utf-8-unix
for-write raw-text "﻿あ" nil nil (raw-text-unix . "\357\273\277\343\201\202") t utf-8-unix
for-write raw-text "あ\15\n" nil nil (raw-text-unix . "\343\201\202\15\n") t utf-8-unix
for-write raw-text "\351\n" nil nil (raw-text-unix . "\351\n") t utf-8-unix
for-write raw-text ";; -*- coding: euc-jp -*-\nあ\n" nil nil (raw-text-unix . ";; -*- coding: euc-jp -*-\n\343\201\202\n") t utf-8-unix
for-write raw-text ";; -*- coding: euc-jp -*-\nあ\n" t nil (raw-text-unix . ";; -*- coding: euc-jp -*-\n\343\201\202\n") t utf-8-unix
for-write raw-text ";; -*- coding: euc-jp -*-\né\n" nil nil (raw-text-unix . ";; -*- coding: euc-jp -*-\n\303\251\n") t utf-8-unix
for-write raw-text ";; -*- coding: euc-jp -*-\né\n" t nil (raw-text-unix . ";; -*- coding: euc-jp -*-\n\303\251\n") t utf-8-unix
bfcs raw-text "" nil (raw-text-unix . "") t
bfcs raw-text "abc\n" nil (raw-text-unix . "abc\n") t
bfcs raw-text "日本語\nカナ\n" nil (raw-text-unix . "\346\227\245\346\234\254\350\252\236\n\343\202\253\343\203\212\n") t
bfcs raw-text "é\n" nil (raw-text-unix . "\303\251\n") t
bfcs raw-text "aあéb\n" nil (raw-text-unix . "a\343\201\202\303\251b\n") t
bfcs raw-text "～①\n" nil (raw-text-unix . "\357\275\236\342\221\240\n") t
bfcs raw-text "한글\n" nil (raw-text-unix . "\355\225\234\352\270\200\n") t
bfcs raw-text "😀\n" nil (raw-text-unix . "\360\237\230\200\n") t
bfcs raw-text "\377あ\n" nil (raw-text-unix . "\377\343\201\202\n") t
bfcs raw-text "﻿あ" nil (raw-text-unix . "\357\273\277\343\201\202") t
bfcs raw-text "あ\15\n" nil (raw-text-unix . "\343\201\202\15\n") t
bfcs raw-text "\351\n" nil (raw-text-unix . "\351\n") t
bfcs raw-text ";; -*- coding: euc-jp -*-\nあ\n" nil (raw-text-unix . ";; -*- coding: euc-jp -*-\n\343\201\202\n") t
bfcs raw-text ";; -*- coding: euc-jp -*-\né\n" nil (raw-text-unix . ";; -*- coding: euc-jp -*-\n\303\251\n") t
for-write no-conversion "" nil nil (no-conversion . "") t utf-8-unix
for-write no-conversion "abc\n" nil nil (no-conversion . "abc\n") t utf-8-unix
for-write no-conversion "日本語\nカナ\n" nil nil (no-conversion . "\346\227\245\346\234\254\350\252\236\n\343\202\253\343\203\212\n") t utf-8-unix
for-write no-conversion "é\n" nil nil (no-conversion . "\303\251\n") t utf-8-unix
for-write no-conversion "aあéb\n" nil nil (no-conversion . "a\343\201\202\303\251b\n") t utf-8-unix
for-write no-conversion "～①\n" nil nil (no-conversion . "\357\275\236\342\221\240\n") t utf-8-unix
for-write no-conversion "한글\n" nil nil (no-conversion . "\355\225\234\352\270\200\n") t utf-8-unix
for-write no-conversion "😀\n" nil nil (no-conversion . "\360\237\230\200\n") t utf-8-unix
for-write no-conversion "\377あ\n" nil nil (no-conversion . "\377\343\201\202\n") t utf-8-unix
for-write no-conversion "﻿あ" nil nil (no-conversion . "\357\273\277\343\201\202") t utf-8-unix
for-write no-conversion "あ\15\n" nil nil (no-conversion . "\343\201\202\15\n") t utf-8-unix
for-write no-conversion "\351\n" nil nil (no-conversion . "\351\n") t utf-8-unix
for-write no-conversion ";; -*- coding: euc-jp -*-\nあ\n" nil nil (no-conversion . ";; -*- coding: euc-jp -*-\n\343\201\202\n") t utf-8-unix
for-write no-conversion ";; -*- coding: euc-jp -*-\nあ\n" t nil (no-conversion . ";; -*- coding: euc-jp -*-\n\343\201\202\n") t utf-8-unix
for-write no-conversion ";; -*- coding: euc-jp -*-\né\n" nil nil (no-conversion . ";; -*- coding: euc-jp -*-\n\303\251\n") t utf-8-unix
for-write no-conversion ";; -*- coding: euc-jp -*-\né\n" t nil (no-conversion . ";; -*- coding: euc-jp -*-\n\303\251\n") t utf-8-unix
bfcs no-conversion "" nil (no-conversion . "") t
bfcs no-conversion "abc\n" nil (no-conversion . "abc\n") t
bfcs no-conversion "日本語\nカナ\n" nil (no-conversion . "\346\227\245\346\234\254\350\252\236\n\343\202\253\343\203\212\n") t
bfcs no-conversion "é\n" nil (no-conversion . "\303\251\n") t
bfcs no-conversion "aあéb\n" nil (no-conversion . "a\343\201\202\303\251b\n") t
bfcs no-conversion "～①\n" nil (no-conversion . "\357\275\236\342\221\240\n") t
bfcs no-conversion "한글\n" nil (no-conversion . "\355\225\234\352\270\200\n") t
bfcs no-conversion "😀\n" nil (no-conversion . "\360\237\230\200\n") t
bfcs no-conversion "\377あ\n" nil (no-conversion . "\377\343\201\202\n") t
bfcs no-conversion "﻿あ" nil (no-conversion . "\357\273\277\343\201\202") t
bfcs no-conversion "あ\15\n" nil (no-conversion . "\343\201\202\15\n") t
bfcs no-conversion "\351\n" nil (no-conversion . "\351\n") t
bfcs no-conversion ";; -*- coding: euc-jp -*-\nあ\n" nil (no-conversion . ";; -*- coding: euc-jp -*-\n\343\201\202\n") t
bfcs no-conversion ";; -*- coding: euc-jp -*-\né\n" nil (no-conversion . ";; -*- coding: euc-jp -*-\n\303\251\n") t
for-write us-ascii "" nil nil (us-ascii-unix . "") t utf-8-unix
for-write us-ascii "abc\n" nil nil (us-ascii-unix . "abc\n") t utf-8-unix
for-write us-ascii "日本語\nカナ\n" nil nil (us-ascii-unix . "???\n??\n") t utf-8-unix
for-write us-ascii "é\n" nil nil (us-ascii-unix . "?\n") t utf-8-unix
for-write us-ascii "aあéb\n" nil nil (us-ascii-unix . "a??b\n") t utf-8-unix
for-write us-ascii "～①\n" nil nil (us-ascii-unix . "??\n") t utf-8-unix
for-write us-ascii "한글\n" nil nil (us-ascii-unix . "??\n") t utf-8-unix
for-write us-ascii "😀\n" nil nil (us-ascii-unix . "?\n") t utf-8-unix
for-write us-ascii "\377あ\n" nil nil (us-ascii-unix . "\377?\n") t utf-8-unix
for-write us-ascii "﻿あ" nil nil (us-ascii-unix . "??") t utf-8-unix
for-write us-ascii "あ\15\n" nil nil (us-ascii-unix . "?\15\n") t utf-8-unix
for-write us-ascii "\351\n" nil nil (us-ascii-unix . "\351\n") t utf-8-unix
for-write us-ascii ";; -*- coding: euc-jp -*-\nあ\n" nil nil (us-ascii-unix . ";; -*- coding: euc-jp -*-\n?\n") t utf-8-unix
for-write us-ascii ";; -*- coding: euc-jp -*-\nあ\n" t nil (us-ascii-unix . ";; -*- coding: euc-jp -*-\n?\n") t utf-8-unix
for-write us-ascii ";; -*- coding: euc-jp -*-\né\n" nil nil (us-ascii-unix . ";; -*- coding: euc-jp -*-\n?\n") t utf-8-unix
for-write us-ascii ";; -*- coding: euc-jp -*-\né\n" t nil (us-ascii-unix . ";; -*- coding: euc-jp -*-\n?\n") t utf-8-unix
bfcs us-ascii "" nil (us-ascii-unix . "") t
bfcs us-ascii "abc\n" nil (us-ascii-unix . "abc\n") t
bfcs us-ascii "日本語\nカナ\n" nil (utf-8-unix . "\346\227\245\346\234\254\350\252\236\n\343\202\253\343\203\212\n") t
bfcs us-ascii "é\n" nil (utf-8-unix . "\303\251\n") t
bfcs us-ascii "aあéb\n" nil (utf-8-unix . "a\343\201\202\303\251b\n") t
bfcs us-ascii "～①\n" nil (utf-8-unix . "\357\275\236\342\221\240\n") t
bfcs us-ascii "한글\n" nil (utf-8-unix . "\355\225\234\352\270\200\n") t
bfcs us-ascii "😀\n" nil (utf-8-unix . "\360\237\230\200\n") t
ask (1 4) 2 ((us-ascii-unix utf-8-unix) nil) raw-text
bfcs us-ascii "\377あ\n" nil (raw-text-unix . "\377\343\201\202\n") t
bfcs us-ascii "﻿あ" nil (utf-8-unix . "\357\273\277\343\201\202") t
bfcs us-ascii "あ\15\n" nil (utf-8-unix . "\343\201\202\15\n") t
ask (1 3) 2 ((us-ascii-unix utf-8-unix) nil) raw-text
bfcs us-ascii "\351\n" nil (raw-text-unix . "\351\n") t
bfcs us-ascii ";; -*- coding: euc-jp -*-\nあ\n" nil (japanese-iso-8bit-unix . ";; -*- coding: euc-jp -*-\n\244\242\n") t
bfcs us-ascii ";; -*- coding: euc-jp -*-\né\n" nil (japanese-iso-8bit-unix . ";; -*- coding: euc-jp -*-\n\217\253\261\n") t
for-write undecided "" nil nil (undecided-unix . "") t utf-8-unix
for-write undecided "abc\n" nil nil (undecided-unix . "abc\n") t utf-8-unix
for-write undecided "日本語\nカナ\n" nil nil (undecided-unix . "\346\227\245\346\234\254\350\252\236\n\343\202\253\343\203\212\n") t utf-8-unix
for-write undecided "é\n" nil nil (undecided-unix . "\303\251\n") t utf-8-unix
for-write undecided "aあéb\n" nil nil (undecided-unix . "a\343\201\202\303\251b\n") t utf-8-unix
for-write undecided "～①\n" nil nil (undecided-unix . "\357\275\236\342\221\240\n") t utf-8-unix
for-write undecided "한글\n" nil nil (undecided-unix . "\355\225\234\352\270\200\n") t utf-8-unix
for-write undecided "😀\n" nil nil (undecided-unix . "\360\237\230\200\n") t utf-8-unix
for-write undecided "\377あ\n" nil nil (undecided-unix . "\377\343\201\202\n") t utf-8-unix
for-write undecided "﻿あ" nil nil (undecided-unix . "\357\273\277\343\201\202") t utf-8-unix
for-write undecided "あ\15\n" nil nil (undecided-unix . "\343\201\202\15\n") t utf-8-unix
for-write undecided "\351\n" nil nil (undecided-unix . "\351\n") t utf-8-unix
for-write undecided ";; -*- coding: euc-jp -*-\nあ\n" nil nil (undecided-unix . ";; -*- coding: euc-jp -*-\n\343\201\202\n") t utf-8-unix
for-write undecided ";; -*- coding: euc-jp -*-\nあ\n" t nil (undecided-unix . ";; -*- coding: euc-jp -*-\n\343\201\202\n") t utf-8-unix
for-write undecided ";; -*- coding: euc-jp -*-\né\n" nil nil (undecided-unix . ";; -*- coding: euc-jp -*-\n\303\251\n") t utf-8-unix
for-write undecided ";; -*- coding: euc-jp -*-\né\n" t nil (undecided-unix . ";; -*- coding: euc-jp -*-\n\303\251\n") t utf-8-unix
bfcs undecided "" nil (undecided-unix . "") t
bfcs undecided "abc\n" nil (undecided-unix . "abc\n") t
bfcs undecided "日本語\nカナ\n" nil (utf-8-unix . "\346\227\245\346\234\254\350\252\236\n\343\202\253\343\203\212\n") t
bfcs undecided "é\n" nil (utf-8-unix . "\303\251\n") t
bfcs undecided "aあéb\n" nil (utf-8-unix . "a\343\201\202\303\251b\n") t
bfcs undecided "～①\n" nil (utf-8-unix . "\357\275\236\342\221\240\n") t
bfcs undecided "한글\n" nil (utf-8-unix . "\355\225\234\352\270\200\n") t
bfcs undecided "😀\n" nil (utf-8-unix . "\360\237\230\200\n") t
ask (1 4) 2 ((undecided-unix utf-8-unix) nil) raw-text
bfcs undecided "\377あ\n" nil (raw-text-unix . "\377\343\201\202\n") t
bfcs undecided "﻿あ" nil (utf-8-unix . "\357\273\277\343\201\202") t
bfcs undecided "あ\15\n" nil (utf-8-unix . "\343\201\202\15\n") t
ask (1 3) 2 ((undecided-unix utf-8-unix) nil) raw-text
bfcs undecided "\351\n" nil (raw-text-unix . "\351\n") t
bfcs undecided ";; -*- coding: euc-jp -*-\nあ\n" nil (japanese-iso-8bit-unix . ";; -*- coding: euc-jp -*-\n\244\242\n") t
bfcs undecided ";; -*- coding: euc-jp -*-\né\n" nil (japanese-iso-8bit-unix . ";; -*- coding: euc-jp -*-\n\217\253\261\n") t
for-write undecided-dos "" nil nil (undecided-dos . "") t utf-8-unix
for-write undecided-dos "abc\n" nil nil (undecided-dos . "abc\15\n") t utf-8-unix
for-write undecided-dos "日本語\nカナ\n" nil nil (undecided-dos . "\346\227\245\346\234\254\350\252\236\15\n\343\202\253\343\203\212\15\n") t utf-8-unix
for-write undecided-dos "é\n" nil nil (undecided-dos . "\303\251\15\n") t utf-8-unix
for-write undecided-dos "aあéb\n" nil nil (undecided-dos . "a\343\201\202\303\251b\15\n") t utf-8-unix
for-write undecided-dos "～①\n" nil nil (undecided-dos . "\357\275\236\342\221\240\15\n") t utf-8-unix
for-write undecided-dos "한글\n" nil nil (undecided-dos . "\355\225\234\352\270\200\15\n") t utf-8-unix
for-write undecided-dos "😀\n" nil nil (undecided-dos . "\360\237\230\200\15\n") t utf-8-unix
for-write undecided-dos "\377あ\n" nil nil (undecided-dos . "\377\343\201\202\15\n") t utf-8-unix
for-write undecided-dos "﻿あ" nil nil (undecided-dos . "\357\273\277\343\201\202") t utf-8-unix
for-write undecided-dos "あ\15\n" nil nil (undecided-dos . "\343\201\202\15\15\n") t utf-8-unix
for-write undecided-dos "\351\n" nil nil (undecided-dos . "\351\15\n") t utf-8-unix
for-write undecided-dos ";; -*- coding: euc-jp -*-\nあ\n" nil nil (undecided-dos . ";; -*- coding: euc-jp -*-\15\n\343\201\202\15\n") t utf-8-unix
for-write undecided-dos ";; -*- coding: euc-jp -*-\nあ\n" t nil (undecided-dos . ";; -*- coding: euc-jp -*-\15\n\343\201\202\15\n") t utf-8-unix
for-write undecided-dos ";; -*- coding: euc-jp -*-\né\n" nil nil (undecided-dos . ";; -*- coding: euc-jp -*-\15\n\303\251\15\n") t utf-8-unix
for-write undecided-dos ";; -*- coding: euc-jp -*-\né\n" t nil (undecided-dos . ";; -*- coding: euc-jp -*-\15\n\303\251\15\n") t utf-8-unix
bfcs undecided-dos "" nil (undecided-dos . "") t
bfcs undecided-dos "abc\n" nil (undecided-dos . "abc\15\n") t
bfcs undecided-dos "日本語\nカナ\n" nil (utf-8-dos . "\346\227\245\346\234\254\350\252\236\15\n\343\202\253\343\203\212\15\n") t
bfcs undecided-dos "é\n" nil (utf-8-dos . "\303\251\15\n") t
bfcs undecided-dos "aあéb\n" nil (utf-8-dos . "a\343\201\202\303\251b\15\n") t
bfcs undecided-dos "～①\n" nil (utf-8-dos . "\357\275\236\342\221\240\15\n") t
bfcs undecided-dos "한글\n" nil (utf-8-dos . "\355\225\234\352\270\200\15\n") t
bfcs undecided-dos "😀\n" nil (utf-8-dos . "\360\237\230\200\15\n") t
ask (1 4) 2 ((undecided-dos utf-8-dos) nil) raw-text
bfcs undecided-dos "\377あ\n" nil (raw-text-unix . "\377\343\201\202\n") t
bfcs undecided-dos "﻿あ" nil (utf-8-dos . "\357\273\277\343\201\202") t
bfcs undecided-dos "あ\15\n" nil (utf-8-dos . "\343\201\202\15\15\n") t
ask (1 3) 2 ((undecided-dos utf-8-dos) nil) raw-text
bfcs undecided-dos "\351\n" nil (raw-text-unix . "\351\n") t
bfcs undecided-dos ";; -*- coding: euc-jp -*-\nあ\n" nil (japanese-iso-8bit-dos . ";; -*- coding: euc-jp -*-\15\n\244\242\15\n") t
bfcs undecided-dos ";; -*- coding: euc-jp -*-\né\n" nil (japanese-iso-8bit-dos . ";; -*- coding: euc-jp -*-\15\n\217\253\261\15\n") t
for-write prefer-utf-8 "" nil nil (prefer-utf-8-unix . "") t utf-8-unix
for-write prefer-utf-8 "abc\n" nil nil (prefer-utf-8-unix . "abc\n") t utf-8-unix
for-write prefer-utf-8 "日本語\nカナ\n" nil nil (prefer-utf-8-unix . "\346\227\245\346\234\254\350\252\236\n\343\202\253\343\203\212\n") t utf-8-unix
for-write prefer-utf-8 "é\n" nil nil (prefer-utf-8-unix . "\303\251\n") t utf-8-unix
for-write prefer-utf-8 "aあéb\n" nil nil (prefer-utf-8-unix . "a\343\201\202\303\251b\n") t utf-8-unix
for-write prefer-utf-8 "～①\n" nil nil (prefer-utf-8-unix . "\357\275\236\342\221\240\n") t utf-8-unix
for-write prefer-utf-8 "한글\n" nil nil (prefer-utf-8-unix . "\355\225\234\352\270\200\n") t utf-8-unix
for-write prefer-utf-8 "😀\n" nil nil (prefer-utf-8-unix . "\360\237\230\200\n") t utf-8-unix
for-write prefer-utf-8 "\377あ\n" nil nil (prefer-utf-8-unix . "\377\343\201\202\n") t utf-8-unix
for-write prefer-utf-8 "﻿あ" nil nil (prefer-utf-8-unix . "\357\273\277\343\201\202") t utf-8-unix
for-write prefer-utf-8 "あ\15\n" nil nil (prefer-utf-8-unix . "\343\201\202\15\n") t utf-8-unix
for-write prefer-utf-8 "\351\n" nil nil (prefer-utf-8-unix . "\351\n") t utf-8-unix
for-write prefer-utf-8 ";; -*- coding: euc-jp -*-\nあ\n" nil nil (prefer-utf-8-unix . ";; -*- coding: euc-jp -*-\n\343\201\202\n") t utf-8-unix
for-write prefer-utf-8 ";; -*- coding: euc-jp -*-\nあ\n" t nil (prefer-utf-8-unix . ";; -*- coding: euc-jp -*-\n\343\201\202\n") t utf-8-unix
for-write prefer-utf-8 ";; -*- coding: euc-jp -*-\né\n" nil nil (prefer-utf-8-unix . ";; -*- coding: euc-jp -*-\n\303\251\n") t utf-8-unix
for-write prefer-utf-8 ";; -*- coding: euc-jp -*-\né\n" t nil (prefer-utf-8-unix . ";; -*- coding: euc-jp -*-\n\303\251\n") t utf-8-unix
bfcs prefer-utf-8 "" nil (prefer-utf-8-unix . "") t
bfcs prefer-utf-8 "abc\n" nil (prefer-utf-8-unix . "abc\n") t
bfcs prefer-utf-8 "日本語\nカナ\n" nil (utf-8-unix . "\346\227\245\346\234\254\350\252\236\n\343\202\253\343\203\212\n") t
bfcs prefer-utf-8 "é\n" nil (utf-8-unix . "\303\251\n") t
bfcs prefer-utf-8 "aあéb\n" nil (utf-8-unix . "a\343\201\202\303\251b\n") t
bfcs prefer-utf-8 "～①\n" nil (utf-8-unix . "\357\275\236\342\221\240\n") t
bfcs prefer-utf-8 "한글\n" nil (utf-8-unix . "\355\225\234\352\270\200\n") t
bfcs prefer-utf-8 "😀\n" nil (utf-8-unix . "\360\237\230\200\n") t
ask (1 4) 2 ((prefer-utf-8-unix utf-8-unix) nil) raw-text
bfcs prefer-utf-8 "\377あ\n" nil (raw-text-unix . "\377\343\201\202\n") t
bfcs prefer-utf-8 "﻿あ" nil (utf-8-unix . "\357\273\277\343\201\202") t
bfcs prefer-utf-8 "あ\15\n" nil (utf-8-unix . "\343\201\202\15\n") t
ask (1 3) 2 ((prefer-utf-8-unix utf-8-unix) nil) raw-text
bfcs prefer-utf-8 "\351\n" nil (raw-text-unix . "\351\n") t
bfcs prefer-utf-8 ";; -*- coding: euc-jp -*-\nあ\n" nil (japanese-iso-8bit-unix . ";; -*- coding: euc-jp -*-\n\244\242\n") t
bfcs prefer-utf-8 ";; -*- coding: euc-jp -*-\né\n" nil (japanese-iso-8bit-unix . ";; -*- coding: euc-jp -*-\n\217\253\261\n") t
for-write utf-8-emacs "" nil nil (utf-8-emacs-unix . "") t utf-8-unix
for-write utf-8-emacs "abc\n" nil nil (utf-8-emacs-unix . "abc\n") t utf-8-unix
for-write utf-8-emacs "日本語\nカナ\n" nil nil (utf-8-emacs-unix . "\346\227\245\346\234\254\350\252\236\n\343\202\253\343\203\212\n") t utf-8-unix
for-write utf-8-emacs "é\n" nil nil (utf-8-emacs-unix . "\303\251\n") t utf-8-unix
for-write utf-8-emacs "aあéb\n" nil nil (utf-8-emacs-unix . "a\343\201\202\303\251b\n") t utf-8-unix
for-write utf-8-emacs "～①\n" nil nil (utf-8-emacs-unix . "\357\275\236\342\221\240\n") t utf-8-unix
for-write utf-8-emacs "한글\n" nil nil (utf-8-emacs-unix . "\355\225\234\352\270\200\n") t utf-8-unix
for-write utf-8-emacs "😀\n" nil nil (utf-8-emacs-unix . "\360\237\230\200\n") t utf-8-unix
for-write utf-8-emacs "\377あ\n" nil nil (utf-8-emacs-unix . "\377\343\201\202\n") t utf-8-unix
for-write utf-8-emacs "﻿あ" nil nil (utf-8-emacs-unix . "\357\273\277\343\201\202") t utf-8-unix
for-write utf-8-emacs "あ\15\n" nil nil (utf-8-emacs-unix . "\343\201\202\15\n") t utf-8-unix
for-write utf-8-emacs "\351\n" nil nil (utf-8-emacs-unix . "\351\n") t utf-8-unix
for-write utf-8-emacs ";; -*- coding: euc-jp -*-\nあ\n" nil nil (utf-8-emacs-unix . ";; -*- coding: euc-jp -*-\n\343\201\202\n") t utf-8-unix
for-write utf-8-emacs ";; -*- coding: euc-jp -*-\nあ\n" t nil (utf-8-emacs-unix . ";; -*- coding: euc-jp -*-\n\343\201\202\n") t utf-8-unix
for-write utf-8-emacs ";; -*- coding: euc-jp -*-\né\n" nil nil (utf-8-emacs-unix . ";; -*- coding: euc-jp -*-\n\303\251\n") t utf-8-unix
for-write utf-8-emacs ";; -*- coding: euc-jp -*-\né\n" t nil (utf-8-emacs-unix . ";; -*- coding: euc-jp -*-\n\303\251\n") t utf-8-unix
bfcs utf-8-emacs "" nil (utf-8-emacs-unix . "") t
bfcs utf-8-emacs "abc\n" nil (utf-8-emacs-unix . "abc\n") t
bfcs utf-8-emacs "日本語\nカナ\n" nil (utf-8-emacs-unix . "\346\227\245\346\234\254\350\252\236\n\343\202\253\343\203\212\n") t
bfcs utf-8-emacs "é\n" nil (utf-8-emacs-unix . "\303\251\n") t
bfcs utf-8-emacs "aあéb\n" nil (utf-8-emacs-unix . "a\343\201\202\303\251b\n") t
bfcs utf-8-emacs "～①\n" nil (utf-8-emacs-unix . "\357\275\236\342\221\240\n") t
bfcs utf-8-emacs "한글\n" nil (utf-8-emacs-unix . "\355\225\234\352\270\200\n") t
bfcs utf-8-emacs "😀\n" nil (utf-8-emacs-unix . "\360\237\230\200\n") t
ask (1 4) 2 ((utf-8-emacs-unix utf-8-unix) nil) raw-text
bfcs utf-8-emacs "\377あ\n" nil (raw-text-unix . "\377\343\201\202\n") t
bfcs utf-8-emacs "﻿あ" nil (utf-8-emacs-unix . "\357\273\277\343\201\202") t
bfcs utf-8-emacs "あ\15\n" nil (utf-8-emacs-unix . "\343\201\202\15\n") t
ask (1 3) 2 ((utf-8-emacs-unix utf-8-unix) nil) raw-text
bfcs utf-8-emacs "\351\n" nil (raw-text-unix . "\351\n") t
bfcs utf-8-emacs ";; -*- coding: euc-jp -*-\nあ\n" nil (japanese-iso-8bit-unix . ";; -*- coding: euc-jp -*-\n\244\242\n") t
bfcs utf-8-emacs ";; -*- coding: euc-jp -*-\né\n" nil (japanese-iso-8bit-unix . ";; -*- coding: euc-jp -*-\n\217\253\261\n") t
for-write gb18030 "" nil nil (chinese-gb18030-unix . "") t utf-8-unix
for-write gb18030 "abc\n" nil nil (chinese-gb18030-unix . "abc\n") t utf-8-unix
for-write gb18030 "日本語\nカナ\n" nil nil (chinese-gb18030-unix . "\310\325\261\276\325Z\n\245\253\245\312\n") t utf-8-unix
for-write gb18030 "é\n" nil nil (chinese-gb18030-unix . "\250\246\n") t utf-8-unix
for-write gb18030 "aあéb\n" nil nil (chinese-gb18030-unix . "a\244\242\250\246b\n") t utf-8-unix
for-write gb18030 "～①\n" nil nil (chinese-gb18030-unix . "\241\253\242\331\n") t utf-8-unix
for-write gb18030 "한글\n" nil nil (chinese-gb18030-unix . "\2036\2034\2028\2038\n") t utf-8-unix
for-write gb18030 "😀\n" nil nil (chinese-gb18030-unix . "\2249\3746\n") t utf-8-unix
for-write gb18030 "\377あ\n" nil nil (chinese-gb18030-unix . "\377\244\242\n") t utf-8-unix
for-write gb18030 "﻿あ" nil nil (chinese-gb18030-unix . "\2041\2259\244\242") t utf-8-unix
for-write gb18030 "あ\15\n" nil nil (chinese-gb18030-unix . "\244\242\15\n") t utf-8-unix
for-write gb18030 "\351\n" nil nil (chinese-gb18030-unix . "\351\n") t utf-8-unix
for-write gb18030 ";; -*- coding: euc-jp -*-\nあ\n" nil nil (chinese-gb18030-unix . ";; -*- coding: euc-jp -*-\n\244\242\n") t utf-8-unix
for-write gb18030 ";; -*- coding: euc-jp -*-\nあ\n" t nil (chinese-gb18030-unix . ";; -*- coding: euc-jp -*-\n\244\242\n") t utf-8-unix
for-write gb18030 ";; -*- coding: euc-jp -*-\né\n" nil nil (chinese-gb18030-unix . ";; -*- coding: euc-jp -*-\n\250\246\n") t utf-8-unix
for-write gb18030 ";; -*- coding: euc-jp -*-\né\n" t nil (chinese-gb18030-unix . ";; -*- coding: euc-jp -*-\n\250\246\n") t utf-8-unix
bfcs gb18030 "" nil (chinese-gb18030-unix . "") t
bfcs gb18030 "abc\n" nil (chinese-gb18030-unix . "abc\n") t
bfcs gb18030 "日本語\nカナ\n" nil (chinese-gb18030-unix . "\310\325\261\276\325Z\n\245\253\245\312\n") t
bfcs gb18030 "é\n" nil (chinese-gb18030-unix . "\250\246\n") t
bfcs gb18030 "aあéb\n" nil (chinese-gb18030-unix . "a\244\242\250\246b\n") t
bfcs gb18030 "～①\n" nil (chinese-gb18030-unix . "\241\253\242\331\n") t
bfcs gb18030 "한글\n" nil (chinese-gb18030-unix . "\2036\2034\2028\2038\n") t
bfcs gb18030 "😀\n" nil (chinese-gb18030-unix . "\2249\3746\n") t
ask (1 4) 2 ((chinese-gb18030-unix utf-8-unix) nil) raw-text
bfcs gb18030 "\377あ\n" nil (raw-text-unix . "\377\343\201\202\n") t
bfcs gb18030 "﻿あ" nil (chinese-gb18030-unix . "\2041\2259\244\242") t
bfcs gb18030 "あ\15\n" nil (chinese-gb18030-unix . "\244\242\15\n") t
ask (1 3) 2 ((chinese-gb18030-unix utf-8-unix) nil) raw-text
bfcs gb18030 "\351\n" nil (raw-text-unix . "\351\n") t
bfcs gb18030 ";; -*- coding: euc-jp -*-\nあ\n" nil (japanese-iso-8bit-unix . ";; -*- coding: euc-jp -*-\n\244\242\n") t
bfcs gb18030 ";; -*- coding: euc-jp -*-\né\n" nil (japanese-iso-8bit-unix . ";; -*- coding: euc-jp -*-\n\217\253\261\n") t
for-write big5 "" nil nil (chinese-big5-unix . "") t utf-8-unix
for-write big5 "abc\n" nil nil (chinese-big5-unix . "abc\n") t utf-8-unix
for-write big5 "日本語\nカナ\n" nil nil (chinese-big5-unix . "\244\351\245\273\273y\n  \n") t utf-8-unix
for-write big5 "é\n" nil nil (chinese-big5-unix . " \n") t utf-8-unix
for-write big5 "aあéb\n" nil nil (chinese-big5-unix . "a  b\n") t utf-8-unix
for-write big5 "～①\n" nil nil (chinese-big5-unix . "\241\343 \n") t utf-8-unix
for-write big5 "한글\n" nil nil (chinese-big5-unix . "  \n") t utf-8-unix
for-write big5 "😀\n" nil nil (chinese-big5-unix . " \n") t utf-8-unix
for-write big5 "\377あ\n" nil nil (chinese-big5-unix . "\377 \n") t utf-8-unix
for-write big5 "﻿あ" nil nil (chinese-big5-unix . "  ") t utf-8-unix
for-write big5 "あ\15\n" nil nil (chinese-big5-unix . " \15\n") t utf-8-unix
for-write big5 "\351\n" nil nil (chinese-big5-unix . "\351\n") t utf-8-unix
for-write big5 ";; -*- coding: euc-jp -*-\nあ\n" nil nil (chinese-big5-unix . ";; -*- coding: euc-jp -*-\n \n") t utf-8-unix
for-write big5 ";; -*- coding: euc-jp -*-\nあ\n" t nil (chinese-big5-unix . ";; -*- coding: euc-jp -*-\n \n") t utf-8-unix
for-write big5 ";; -*- coding: euc-jp -*-\né\n" nil nil (chinese-big5-unix . ";; -*- coding: euc-jp -*-\n \n") t utf-8-unix
for-write big5 ";; -*- coding: euc-jp -*-\né\n" t nil (chinese-big5-unix . ";; -*- coding: euc-jp -*-\n \n") t utf-8-unix
bfcs big5 "" nil (chinese-big5-unix . "") t
bfcs big5 "abc\n" nil (chinese-big5-unix . "abc\n") t
bfcs big5 "日本語\nカナ\n" nil (utf-8-unix . "\346\227\245\346\234\254\350\252\236\n\343\202\253\343\203\212\n") t
bfcs big5 "é\n" nil (utf-8-unix . "\303\251\n") t
bfcs big5 "aあéb\n" nil (utf-8-unix . "a\343\201\202\303\251b\n") t
bfcs big5 "～①\n" nil (utf-8-unix . "\357\275\236\342\221\240\n") t
bfcs big5 "한글\n" nil (utf-8-unix . "\355\225\234\352\270\200\n") t
bfcs big5 "😀\n" nil (utf-8-unix . "\360\237\230\200\n") t
ask (1 4) 2 ((chinese-big5-unix utf-8-unix) nil) raw-text
bfcs big5 "\377あ\n" nil (raw-text-unix . "\377\343\201\202\n") t
bfcs big5 "﻿あ" nil (utf-8-unix . "\357\273\277\343\201\202") t
bfcs big5 "あ\15\n" nil (utf-8-unix . "\343\201\202\15\n") t
ask (1 3) 2 ((chinese-big5-unix utf-8-unix) nil) raw-text
bfcs big5 "\351\n" nil (raw-text-unix . "\351\n") t
bfcs big5 ";; -*- coding: euc-jp -*-\nあ\n" nil (japanese-iso-8bit-unix . ";; -*- coding: euc-jp -*-\n\244\242\n") t
bfcs big5 ";; -*- coding: euc-jp -*-\né\n" nil (japanese-iso-8bit-unix . ";; -*- coding: euc-jp -*-\n\217\253\261\n") t
for-write euc-kr "" nil nil (korean-iso-8bit-unix . "") t utf-8-unix
for-write euc-kr "abc\n" nil nil (korean-iso-8bit-unix . "abc\n") t utf-8-unix
for-write euc-kr "日本語\nカナ\n" nil nil (korean-iso-8bit-unix . "\354\355\334\342\345\336\n\253\253\253\312\n") t utf-8-unix
for-write euc-kr "é\n" nil nil (korean-iso-8bit-unix . " \n") t utf-8-unix
for-write euc-kr "aあéb\n" nil nil (korean-iso-8bit-unix . "a\252\242 b\n") t utf-8-unix
for-write euc-kr "～①\n" nil nil (korean-iso-8bit-unix . "\242\246\250\347\n") t utf-8-unix
for-write euc-kr "한글\n" nil nil (korean-iso-8bit-unix . "\307\321\261\333\n") t utf-8-unix
for-write euc-kr "😀\n" nil nil (korean-iso-8bit-unix . " \n") t utf-8-unix
for-write euc-kr "\377あ\n" nil nil (korean-iso-8bit-unix . "\377\252\242\n") t utf-8-unix
for-write euc-kr "﻿あ" nil nil (korean-iso-8bit-unix . " \252\242") t utf-8-unix
for-write euc-kr "あ\15\n" nil nil (korean-iso-8bit-unix . "\252\242\15\n") t utf-8-unix
for-write euc-kr "\351\n" nil nil (korean-iso-8bit-unix . "\351\n") t utf-8-unix
for-write euc-kr ";; -*- coding: euc-jp -*-\nあ\n" nil nil (korean-iso-8bit-unix . ";; -*- coding: euc-jp -*-\n\252\242\n") t utf-8-unix
for-write euc-kr ";; -*- coding: euc-jp -*-\nあ\n" t nil (korean-iso-8bit-unix . ";; -*- coding: euc-jp -*-\n\252\242\n") t utf-8-unix
for-write euc-kr ";; -*- coding: euc-jp -*-\né\n" nil nil (korean-iso-8bit-unix . ";; -*- coding: euc-jp -*-\n \n") t utf-8-unix
for-write euc-kr ";; -*- coding: euc-jp -*-\né\n" t nil (korean-iso-8bit-unix . ";; -*- coding: euc-jp -*-\n \n") t utf-8-unix
bfcs euc-kr "" nil (korean-iso-8bit-unix . "") t
bfcs euc-kr "abc\n" nil (korean-iso-8bit-unix . "abc\n") t
bfcs euc-kr "日本語\nカナ\n" nil (korean-iso-8bit-unix . "\354\355\334\342\345\336\n\253\253\253\312\n") t
bfcs euc-kr "é\n" nil (utf-8-unix . "\303\251\n") t
bfcs euc-kr "aあéb\n" nil (utf-8-unix . "a\343\201\202\303\251b\n") t
bfcs euc-kr "～①\n" nil (korean-iso-8bit-unix . "\242\246\250\347\n") t
bfcs euc-kr "한글\n" nil (korean-iso-8bit-unix . "\307\321\261\333\n") t
bfcs euc-kr "😀\n" nil (utf-8-unix . "\360\237\230\200\n") t
ask (1 4) 2 ((korean-iso-8bit-unix utf-8-unix) nil) raw-text
bfcs euc-kr "\377あ\n" nil (raw-text-unix . "\377\343\201\202\n") t
bfcs euc-kr "﻿あ" nil (utf-8-unix . "\357\273\277\343\201\202") t
bfcs euc-kr "あ\15\n" nil (korean-iso-8bit-unix . "\252\242\15\n") t
ask (1 3) 2 ((korean-iso-8bit-unix utf-8-unix) nil) raw-text
bfcs euc-kr "\351\n" nil (raw-text-unix . "\351\n") t
bfcs euc-kr ";; -*- coding: euc-jp -*-\nあ\n" nil (japanese-iso-8bit-unix . ";; -*- coding: euc-jp -*-\n\244\242\n") t
bfcs euc-kr ";; -*- coding: euc-jp -*-\né\n" nil (japanese-iso-8bit-unix . ";; -*- coding: euc-jp -*-\n\217\253\261\n") t
alist "" nil nil (japanese-shift-jis-unix . "") t utf-8-unix
alist "abc\n" nil nil (japanese-shift-jis-unix . "abc\n") t utf-8-unix
alist "日本語\nカナ\n" nil nil (japanese-shift-jis-unix . "\223\372\226{\214\352\n\203J\203i\n") t utf-8-unix
alist "é\n" nil nil (utf-8-unix . "\303\251\n") t utf-8-unix
alist "aあéb\n" nil nil (utf-8-unix . "a\343\201\202\303\251b\n") t utf-8-unix
alist "～①\n" nil nil (utf-8-unix . "\357\275\236\342\221\240\n") t utf-8-unix
alist "한글\n" nil nil (utf-8-unix . "\355\225\234\352\270\200\n") t utf-8-unix
alist "😀\n" nil nil (utf-8-unix . "\360\237\230\200\n") t utf-8-unix
ask (1 4) 2 ((japanese-shift-jis-unix utf-8-unix) nil) raw-text
alist "\377あ\n" nil nil (raw-text-unix . "\377\343\201\202\n") t utf-8-unix
alist "﻿あ" nil nil (utf-8-unix . "\357\273\277\343\201\202") t utf-8-unix
alist "あ\15\n" nil nil (japanese-shift-jis-unix . "\202\240\15\n") t utf-8-unix
ask (1 3) 2 ((japanese-shift-jis-unix utf-8-unix) nil) raw-text
alist "\351\n" nil nil (raw-text-unix . "\351\n") t utf-8-unix
alist ";; -*- coding: euc-jp -*-\nあ\n" nil nil (japanese-iso-8bit-unix . ";; -*- coding: euc-jp -*-\n\244\242\n") t utf-8-unix
alist ";; -*- coding: euc-jp -*-\nあ\n" t nil (japanese-iso-8bit-unix . ";; -*- coding: euc-jp -*-\n\244\242\n") t utf-8-unix
alist ";; -*- coding: euc-jp -*-\né\n" nil nil (japanese-iso-8bit-unix . ";; -*- coding: euc-jp -*-\n\217\253\261\n") t utf-8-unix
alist ";; -*- coding: euc-jp -*-\né\n" t nil (japanese-iso-8bit-unix . ";; -*- coding: euc-jp -*-\n\217\253\261\n") t utf-8-unix
"��������""����������"
"\33$B$\"\33$B$$"
"a����\n"(coding-system-error nosuch)(coding-system-error nosuch)jp "" nil nil (utf-8-unix . "") t utf-8
jp "abc\n" nil nil (utf-8-unix . "abc\n") t utf-8
jp "日本語\nカナ\n" nil nil (utf-8-unix . "\346\227\245\346\234\254\350\252\236\n\343\202\253\343\203\212\n") t utf-8
jp "é\n" nil nil (utf-8-unix . "\303\251\n") t utf-8
jp "aあéb\n" nil nil (utf-8-unix . "a\343\201\202\303\251b\n") t utf-8
jp "～①\n" nil nil (utf-8-unix . "\357\275\236\342\221\240\n") t utf-8
jp "한글\n" nil nil (utf-8-unix . "\355\225\234\352\270\200\n") t utf-8
jp "😀\n" nil nil (utf-8-unix . "\360\237\230\200\n") t utf-8
ask (1 4) 2 ((utf-8) nil) raw-text
jp "\377あ\n" nil nil (raw-text-unix . "\377\343\201\202\n") t utf-8
jp "﻿あ" nil nil (utf-8-unix . "\357\273\277\343\201\202") t utf-8
jp "あ\15\n" nil nil (utf-8-unix . "\343\201\202\15\n") t utf-8
ask (1 3) 2 ((utf-8) nil) raw-text
jp "\351\n" nil nil (raw-text-unix . "\351\n") t utf-8
jp ";; -*- coding: euc-jp -*-\nあ\n" nil nil (japanese-iso-8bit-unix . ";; -*- coding: euc-jp -*-\n\244\242\n") t utf-8
jp ";; -*- coding: euc-jp -*-\nあ\n" t nil (japanese-iso-8bit-unix . ";; -*- coding: euc-jp -*-\n\244\242\n") t utf-8
jp ";; -*- coding: euc-jp -*-\né\n" nil nil (japanese-iso-8bit-unix . ";; -*- coding: euc-jp -*-\n\217\253\261\n") t utf-8
jp ";; -*- coding: euc-jp -*-\né\n" t nil (japanese-iso-8bit-unix . ";; -*- coding: euc-jp -*-\n\217\253\261\n") t utf-8
