default "" (undecided) undecided
default undecided 0 "" undecided
default prefer-utf-8 0 "" prefer-utf-8
default utf-8-auto 0 "" utf-8
default undecided-dos 0 "" undecided-dos
default "abc" (undecided) undecided
default undecided 1 "abc" undecided
default prefer-utf-8 1 "abc" prefer-utf-8
default utf-8-auto 1 "abc" utf-8
default undecided-dos 1 "abc" undecided-dos
default "a\nb" (undecided-unix) undecided-unix
default undecided 2 "a\nb" undecided
default prefer-utf-8 2 "a\nb" prefer-utf-8-unix
default utf-8-auto 2 "a\nb" utf-8-unix
default undecided-dos 2 "a\nb" undecided-dos
default "a\15\nb\15\n" (undecided-dos) undecided-dos
default undecided 3 "a\nb\n" undecided-dos
default prefer-utf-8 3 "a\nb\n" prefer-utf-8-dos
default utf-8-auto 3 "a\nb\n" utf-8-dos
default undecided-dos 3 "a\nb\n" undecided-dos
default "a\15b" (undecided-mac) undecided-mac
default undecided 4 "a\nb" undecided-mac
default prefer-utf-8 4 "a\nb" prefer-utf-8-mac
default utf-8-auto 4 "a\nb" utf-8-mac
default undecided-dos 4 "a\15b" undecided-dos
default "a\15\nb\15c\nd" (undecided-unix) undecided-unix
default undecided 5 "a\15\nb\15c\nd" undecided-unix
default prefer-utf-8 5 "a\15\nb\15c\nd" prefer-utf-8-unix
default utf-8-auto 5 "a\15\nb\15c\nd" utf-8-unix
default undecided-dos 5 "a\nb\15c\nd" undecided-dos
default "a\0b" (no-conversion) no-conversion
default undecided 6 "a\0b" undecided
default prefer-utf-8 6 "a\0b" no-conversion
default utf-8-auto 6 "a\0b" utf-8
default undecided-dos 6 "a\0b" undecided-dos
default "a\0\351" (no-conversion) no-conversion
default undecided 7 "a\0\351" no-conversion
default prefer-utf-8 7 "a\0\351" no-conversion
default utf-8-auto 7 "a\0\351" utf-8-auto
default undecided-dos 7 "a\0\351" no-conversion
default "\351a\0" (no-conversion) no-conversion
default undecided 8 "\351a\0" no-conversion
default prefer-utf-8 8 "\351a\0" no-conversion
default utf-8-auto 8 "\351a\0" utf-8-auto
default undecided-dos 8 "\351a\0" no-conversion
default "\33$B$\"\33(B" (iso-2022-7bit iso-2022-7bit-lock iso-2022-8bit-ss2 iso-2022-jp) iso-2022-7bit
default undecided 9 "\33$B$\"\33(B" undecided
default prefer-utf-8 9 #("あ" 0 1 (charset japanese-jisx0208)) iso-2022-7bit
default utf-8-auto 9 "\33$B$\"\33(B" utf-8
default undecided-dos 9 "\33$B$\"\33(B" undecided-dos
default "\33$B$\"\33(B\0" (iso-2022-7bit iso-2022-7bit-lock iso-2022-8bit-ss2 iso-2022-jp) iso-2022-7bit
default undecided 10 "\33$B$\"\33(B\0" undecided
default prefer-utf-8 10 #("あ\0" 0 2 (charset japanese-jisx0208)) iso-2022-7bit
default utf-8-auto 10 "\33$B$\"\33(B\0" utf-8
default undecided-dos 10 "\33$B$\"\33(B\0" undecided-dos
default "\33$B$\"\33(B\351" (iso-latin-1 iso-2022-8bit-ss2) iso-latin-1
default undecided 11 #("\33$B$\"\33(Bé" 0 9 (charset iso-8859-1)) iso-latin-1
default prefer-utf-8 11 #("\33$B$\"\33(Bé" 0 9 (charset iso-8859-1)) iso-latin-1
default utf-8-auto 11 "\33$B$\"\33(B\351" utf-8-auto
default undecided-dos 11 #("\33$B$\"\33(Bé" 0 9 (charset iso-8859-1)) iso-latin-1-dos
default "\33(Ba" (iso-2022-7bit iso-2022-7bit-lock iso-2022-8bit-ss2 iso-2022-jp) iso-2022-7bit
default undecided 12 "\33(Ba" undecided
default prefer-utf-8 12 "a" iso-2022-7bit
default utf-8-auto 12 "\33(Ba" utf-8
default undecided-dos 12 "\33(Ba" undecided-dos
default "\33a" (iso-2022-7bit) iso-2022-7bit
default undecided 13 "\33a" undecided
default prefer-utf-8 13 "\33a" prefer-utf-8
default utf-8-auto 13 "\33a" utf-8
default undecided-dos 13 "\33a" undecided-dos
default "\33" (iso-2022-7bit) iso-2022-7bit
default undecided 14 "\33" undecided
default prefer-utf-8 14 "\33" prefer-utf-8
default utf-8-auto 14 "\33" utf-8
default undecided-dos 14 "\33" undecided-dos
default "\33$" (iso-2022-7bit) iso-2022-7bit
default undecided 15 "\33$" undecided
default prefer-utf-8 15 "\33$" prefer-utf-8
default utf-8-auto 15 "\33$" utf-8
default undecided-dos 15 "\33$" undecided-dos
default "\33$(" (iso-2022-7bit) iso-2022-7bit
default undecided 16 "\33$(" undecided
default prefer-utf-8 16 "\33$(" prefer-utf-8
default utf-8-auto 16 "\33$(" utf-8
default undecided-dos 16 "\33$(" undecided-dos
default "\33$(C" (iso-2022-7bit iso-2022-7bit-lock iso-2022-8bit-ss2) iso-2022-7bit
default undecided 17 "\33$(C" undecided
default prefer-utf-8 17 "" iso-2022-7bit
default utf-8-auto 17 "\33$(C" utf-8
default undecided-dos 17 "\33$(C" undecided-dos
default "\33(\351" (iso-latin-1 iso-2022-8bit-ss2) iso-latin-1
default undecided 18 #("\33(é" 0 3 (charset iso-8859-1)) iso-latin-1
default prefer-utf-8 18 #("\33(é" 0 3 (charset iso-8859-1)) iso-latin-1
default utf-8-auto 18 "\33(\351" utf-8-auto
default undecided-dos 18 #("\33(é" 0 3 (charset iso-8859-1)) iso-latin-1-dos
default "\16a" (iso-2022-7bit-lock) iso-2022-7bit-lock
default undecided 19 "\16a" undecided
default prefer-utf-8 19 "\16a" prefer-utf-8
default utf-8-auto 19 "\16a" utf-8
default undecided-dos 19 "\16a" undecided-dos
default "\17" (iso-2022-7bit-lock) iso-2022-7bit-lock
default undecided 20 "\17" undecided
default prefer-utf-8 20 "\17" prefer-utf-8
default utf-8-auto 20 "\17" utf-8
default undecided-dos 20 "\17" undecided-dos
default "\33N" (iso-2022-7bit-lock) iso-2022-7bit-lock
default undecided 21 "\33N" undecided
default prefer-utf-8 21 "\33N" prefer-utf-8
default utf-8-auto 21 "\33N" utf-8
default undecided-dos 21 "\33N" undecided-dos
default "\0330ab\0331" (iso-2022-7bit iso-2022-7bit-lock iso-2022-8bit-ss2 iso-2022-jp in-is13194-devanagari chinese-iso-8bit) iso-2022-7bit
default undecided 22 "\0330ab\0331" undecided
default prefer-utf-8 22 "\0330ab\0331" iso-2022-7bit
default utf-8-auto 22 "\0330ab\0331" utf-8
default undecided-dos 22 "\0330ab\0331" undecided-dos
default "\0331" (iso-2022-7bit) iso-2022-7bit
default undecided 23 "\0331" undecided
default prefer-utf-8 23 "\0331" prefer-utf-8
default utf-8-auto 23 "\0331" utf-8
default undecided-dos 23 "\0331" undecided-dos
default "\33-A\351" (iso-latin-1 iso-2022-8bit-ss2) iso-latin-1
default undecided 24 #("\33-Aé" 0 4 (charset iso-8859-1)) iso-latin-1
default prefer-utf-8 24 #("\33-Aé" 0 4 (charset iso-8859-1)) iso-latin-1
default utf-8-auto 24 "\33-A\351" utf-8-auto
default undecided-dos 24 #("\33-Aé" 0 4 (charset iso-8859-1)) iso-latin-1-dos
default "\33.A\33Ni" (iso-2022-7bit-lock iso-2022-8bit-ss2) iso-2022-7bit-lock
default undecided 25 "\33.A\33Ni" undecided
default prefer-utf-8 25 "\33Ni" iso-2022-7bit-lock
default utf-8-auto 25 "\33.A\33Ni" utf-8
default undecided-dos 25 "\33.A\33Ni" undecided-dos
default "\33(I1" (iso-2022-7bit iso-2022-7bit-lock iso-2022-8bit-ss2) iso-2022-7bit
default undecided 26 "\33(I1" undecided
default prefer-utf-8 26 #("ｱ" 0 1 (charset katakana-jisx0201)) iso-2022-7bit
default utf-8-auto 26 "\33(I1" utf-8
default undecided-dos 26 "\33(I1" undecided-dos
default "\33$)C\16!!\17" (iso-2022-7bit-lock iso-2022-8bit-ss2) iso-2022-7bit-lock
default undecided 27 "\33$)C\16!!\17" undecided
default prefer-utf-8 27 #("　" 0 1 (charset korean-ksc5601)) iso-2022-7bit-lock
default utf-8-auto 27 "\33$)C\16!!\17" utf-8
default undecided-dos 27 "\33$)C\16!!\17" undecided-dos
default "\343\201\202" (utf-8 utf-8-auto raw-text) utf-8
default undecided 28 "あ" utf-8
default prefer-utf-8 28 "あ" utf-8
default utf-8-auto 28 "あ" utf-8
default undecided-dos 28 "あ" utf-8-dos
default "\343\201\202\15\n" (utf-8-dos utf-8-auto-dos raw-text-dos) utf-8-dos
default undecided 29 "あ\n" utf-8-dos
default prefer-utf-8 29 "あ\n" utf-8-dos
default utf-8-auto 29 "あ\n" utf-8-dos
default undecided-dos 29 "あ\n" utf-8-dos
default "\343\201" (japanese-shift-jis raw-text) japanese-shift-jis
default undecided 30 #("縺" 0 1 (charset japanese-jisx0208)) japanese-shift-jis
default prefer-utf-8 30 #("縺" 0 1 (charset japanese-jisx0208)) japanese-shift-jis
default utf-8-auto 30 "\343\201" utf-8-auto
default undecided-dos 30 #("縺" 0 1 (charset japanese-jisx0208)) japanese-shift-jis-dos
default "\357\273\277" (utf-8 iso-latin-1 emacs-mule in-is13194-devanagari chinese-iso-8bit utf-8-auto japanese-shift-jis iso-2022-8bit-ss2) utf-8
default undecided 31 "﻿" utf-8
default prefer-utf-8 31 "﻿" utf-8
default utf-8-auto 31 "﻿" utf-8
default undecided-dos 31 "﻿" utf-8-dos
default "\357\273\277a" (utf-8 iso-latin-1 emacs-mule in-is13194-devanagari utf-8-auto utf-8-with-signature japanese-shift-jis chinese-big5 iso-2022-8bit-ss2) utf-8
default undecided 32 "﻿a" utf-8
default prefer-utf-8 32 "﻿a" utf-8
default utf-8-auto 32 "a" utf-8-with-signature
default undecided-dos 32 "﻿a" utf-8-dos
default "\357\273\277ab" (utf-8 iso-latin-1 emacs-mule in-is13194-devanagari utf-8-auto utf-8-with-signature japanese-shift-jis chinese-big5 iso-2022-8bit-ss2) utf-8
default undecided 33 "﻿ab" utf-8
default prefer-utf-8 33 "﻿ab" utf-8
default utf-8-auto 33 "ab" utf-8-with-signature
default undecided-dos 33 "﻿ab" utf-8-dos
default "\357\273\277\343\201\202" (utf-8 utf-8-auto utf-8-with-signature raw-text) utf-8
default undecided 34 "﻿あ" utf-8
default prefer-utf-8 34 "﻿あ" utf-8
default utf-8-auto 34 "あ" utf-8-with-signature
default undecided-dos 34 "﻿あ" utf-8-dos
default "\244\242" (iso-latin-1 in-is13194-devanagari chinese-iso-8bit japanese-shift-jis chinese-big5 iso-2022-8bit-ss2) iso-latin-1
default undecided 35 #("¤¢" 0 2 (charset iso-8859-1)) iso-latin-1
default prefer-utf-8 35 #("¤¢" 0 2 (charset iso-8859-1)) iso-latin-1
default utf-8-auto 35 "\244\242" utf-8-auto
default undecided-dos 35 #("¤¢" 0 2 (charset iso-8859-1)) iso-latin-1-dos
default "\244\242\244" (iso-latin-1 emacs-mule in-is13194-devanagari chinese-iso-8bit japanese-shift-jis iso-2022-8bit-ss2) iso-latin-1
default undecided 36 #("¤¢¤" 0 3 (charset iso-8859-1)) iso-latin-1
default prefer-utf-8 36 #("¤¢¤" 0 3 (charset iso-8859-1)) iso-latin-1
default utf-8-auto 36 "\244\242\244" utf-8-auto
default undecided-dos 36 #("¤¢¤" 0 3 (charset iso-8859-1)) iso-latin-1-dos
default "\244\242\244a" (iso-latin-1 emacs-mule in-is13194-devanagari japanese-shift-jis chinese-big5 iso-2022-8bit-ss2) iso-latin-1
default undecided 37 #("¤¢¤a" 0 4 (charset iso-8859-1)) iso-latin-1
default prefer-utf-8 37 #("¤¢¤a" 0 4 (charset iso-8859-1)) iso-latin-1
default utf-8-auto 37 "\244\242\244a" utf-8-auto
default undecided-dos 37 #("¤¢¤a" 0 4 (charset iso-8859-1)) iso-latin-1-dos
default "\216\261\n" (emacs-mule-unix japanese-shift-jis-unix raw-text-unix) emacs-mule-unix
default undecided 38 #("±\n" 0 1 (charset latin-iso8859-15)) emacs-mule-unix
default prefer-utf-8 38 #("±\n" 0 1 (charset latin-iso8859-15)) emacs-mule-unix
default utf-8-auto 38 "\216\261\n" utf-8-auto-unix
default undecided-dos 38 #("±\n" 0 1 (charset latin-iso8859-15)) emacs-mule-dos
default "\217\260\241" (japanese-shift-jis raw-text) japanese-shift-jis
default undecided 39 #("床｡" 0 1 (charset japanese-jisx0208) 1 2 (charset katakana-jisx0201)) japanese-shift-jis
default prefer-utf-8 39 #("床｡" 0 1 (charset japanese-jisx0208) 1 2 (charset katakana-jisx0201)) japanese-shift-jis
default utf-8-auto 39 "\217\260\241" utf-8-auto
default undecided-dos 39 #("床｡" 0 1 (charset japanese-jisx0208) 1 2 (charset katakana-jisx0201)) japanese-shift-jis-dos
default "\202\240" (emacs-mule japanese-shift-jis raw-text) emacs-mule
default undecided 40 #(" " 0 1 (charset latin-iso8859-2)) emacs-mule
default prefer-utf-8 40 #(" " 0 1 (charset latin-iso8859-2)) emacs-mule
default utf-8-auto 40 "\202\240" utf-8-auto
default undecided-dos 40 #(" " 0 1 (charset latin-iso8859-2)) emacs-mule-dos
default "\202\240\n\202\242\15" (emacs-mule-unix japanese-shift-jis-unix raw-text-unix) emacs-mule-unix
default undecided 41 #(" \n˘\15" 0 1 (charset latin-iso8859-2) 2 3 (charset latin-iso8859-2)) emacs-mule-unix
default prefer-utf-8 41 #(" \n˘\15" 0 1 (charset latin-iso8859-2) 2 3 (charset latin-iso8859-2)) emacs-mule-unix
default utf-8-auto 41 "\202\240\n\202\242\15" utf-8-auto-unix
default undecided-dos 41 #(" \n˘\15" 0 1 (charset latin-iso8859-2) 2 3 (charset latin-iso8859-2)) emacs-mule-dos
default "\260\261" (iso-latin-1 emacs-mule in-is13194-devanagari chinese-iso-8bit japanese-shift-jis chinese-big5 iso-2022-8bit-ss2) iso-latin-1
default undecided 42 #("°±" 0 2 (charset iso-8859-1)) iso-latin-1
default prefer-utf-8 42 #("°±" 0 2 (charset iso-8859-1)) iso-latin-1
default utf-8-auto 42 "\260\261" utf-8-auto
default undecided-dos 42 #("°±" 0 2 (charset iso-8859-1)) iso-latin-1-dos
default "\260\261\262" (iso-latin-1 emacs-mule in-is13194-devanagari chinese-iso-8bit japanese-shift-jis iso-2022-8bit-ss2) iso-latin-1
default undecided 43 #("°±²" 0 3 (charset iso-8859-1)) iso-latin-1
default prefer-utf-8 43 #("°±²" 0 3 (charset iso-8859-1)) iso-latin-1
default utf-8-auto 43 "\260\261\262" utf-8-auto
default undecided-dos 43 #("°±²" 0 3 (charset iso-8859-1)) iso-latin-1-dos
default "\260\261\262\n" (iso-latin-1-unix emacs-mule-unix in-is13194-devanagari-unix japanese-shift-jis-unix iso-2022-8bit-ss2-unix) iso-latin-1-unix
default undecided 44 #("°±²\n" 0 4 (charset iso-8859-1)) iso-latin-1-unix
default prefer-utf-8 44 #("°±²\n" 0 4 (charset iso-8859-1)) iso-latin-1-unix
default utf-8-auto 44 "\260\261\262\n" utf-8-auto-unix
default undecided-dos 44 #("°±²\n" 0 4 (charset iso-8859-1)) iso-latin-1-dos
default "\201" (raw-text) raw-text
default undecided 45 "\201" raw-text
default prefer-utf-8 45 "\201" raw-text
default utf-8-auto 45 "\201" utf-8-auto
default undecided-dos 45 "\201" raw-text-dos
default "\200" (raw-text) raw-text
default undecided 46 "\200" raw-text
default prefer-utf-8 46 "\200" raw-text
default utf-8-auto 46 "\200" utf-8-auto
default undecided-dos 46 "\200" raw-text-dos
default "\202\377" (emacs-mule raw-text) emacs-mule
default undecided 47 #("˙" 0 1 (charset latin-iso8859-2)) emacs-mule
default prefer-utf-8 47 #("˙" 0 1 (charset latin-iso8859-2)) emacs-mule
default utf-8-auto 47 "\202\377" utf-8-auto
default undecided-dos 47 #("˙" 0 1 (charset latin-iso8859-2)) emacs-mule-dos
default "\360@" (iso-latin-1 in-is13194-devanagari chinese-big5 iso-2022-8bit-ss2) iso-latin-1
default undecided 48 #("ð@" 0 2 (charset iso-8859-1)) iso-latin-1
default prefer-utf-8 48 #("ð@" 0 2 (charset iso-8859-1)) iso-latin-1
default utf-8-auto 48 "\360@" utf-8-auto
default undecided-dos 48 #("ð@" 0 2 (charset iso-8859-1)) iso-latin-1-dos
default "\377\376a\0\n\0" (no-conversion) no-conversion
default undecided 49 "a\n" utf-16le-with-signature-unix
default prefer-utf-8 49 "a\n" utf-16le-with-signature-unix
default utf-8-auto 49 "\377\376a\0\n\0" utf-8-auto-unix
default undecided-dos 49 "a\n" utf-16le-with-signature-dos
default "\376\377\0a\0\n" (no-conversion) no-conversion
default undecided 50 "a\n" utf-16be-with-signature-unix
default prefer-utf-8 50 "a\n" utf-16be-with-signature-unix
default utf-8-auto 50 "\376\377\0a\0\n" utf-8-auto-unix
default undecided-dos 50 "a\n" utf-16be-with-signature-dos
default "\377\376a" (iso-latin-1 in-is13194-devanagari chinese-iso-8bit chinese-big5 iso-2022-8bit-ss2) iso-latin-1
default undecided 51 #("ÿþa" 0 3 (charset iso-8859-1)) iso-latin-1
default prefer-utf-8 51 #("ÿþa" 0 3 (charset iso-8859-1)) iso-latin-1
default utf-8-auto 51 "\377\376a" utf-8-auto
default undecided-dos 51 #("ÿþa" 0 3 (charset iso-8859-1)) iso-latin-1-dos
default "\376\377" (iso-latin-1 in-is13194-devanagari chinese-iso-8bit utf-16 utf-16be-with-signature chinese-big5 iso-2022-8bit-ss2) iso-latin-1
default undecided 52 #("þÿ" 0 2 (charset iso-8859-1)) iso-latin-1
default prefer-utf-8 52 #("þÿ" 0 2 (charset iso-8859-1)) iso-latin-1
default utf-8-auto 52 "\376\377" utf-8-auto
default undecided-dos 52 #("þÿ" 0 2 (charset iso-8859-1)) iso-latin-1-dos
default "\351" (iso-latin-1 emacs-mule in-is13194-devanagari chinese-iso-8bit iso-2022-8bit-ss2) iso-latin-1
default undecided 53 #("é" 0 1 (charset iso-8859-1)) iso-latin-1
default prefer-utf-8 53 #("é" 0 1 (charset iso-8859-1)) iso-latin-1
default utf-8-auto 53 "\351" utf-8-auto
default undecided-dos 53 #("é" 0 1 (charset iso-8859-1)) iso-latin-1-dos
default "\351t\351" (iso-latin-1 emacs-mule in-is13194-devanagari iso-2022-8bit-ss2) iso-latin-1
default undecided 54 #("été" 0 3 (charset iso-8859-1)) iso-latin-1
default prefer-utf-8 54 #("été" 0 3 (charset iso-8859-1)) iso-latin-1
default utf-8-auto 54 "\351t\351" utf-8-auto
default undecided-dos 54 #("été" 0 3 (charset iso-8859-1)) iso-latin-1-dos
default "caf\351 \340" (iso-latin-1 in-is13194-devanagari iso-2022-8bit-ss2) iso-latin-1
default undecided 55 #("café à" 0 6 (charset iso-8859-1)) iso-latin-1
default prefer-utf-8 55 #("café à" 0 6 (charset iso-8859-1)) iso-latin-1
default utf-8-auto 55 "caf\351 \340" utf-8-auto
default undecided-dos 55 #("café à" 0 6 (charset iso-8859-1)) iso-latin-1-dos
default "\225\226" (iso-latin-1 japanese-shift-jis iso-2022-8bit-ss2) iso-latin-1
default undecided 56 #("" 0 2 (charset iso-8859-1)) iso-latin-1
default prefer-utf-8 56 #("" 0 2 (charset iso-8859-1)) iso-latin-1
default utf-8-auto 56 "\225\226" utf-8-auto
default undecided-dos 56 #("" 0 2 (charset iso-8859-1)) iso-latin-1-dos
default "\222" (iso-latin-1 iso-2022-8bit-ss2) iso-latin-1
default undecided 57 #("" 0 1 (charset iso-8859-1)) iso-latin-1
default prefer-utf-8 57 #("" 0 1 (charset iso-8859-1)) iso-latin-1
default utf-8-auto 57 "\222" utf-8-auto
default undecided-dos 57 #("" 0 1 (charset iso-8859-1)) iso-latin-1-dos
default "\244@" (iso-latin-1 in-is13194-devanagari japanese-shift-jis chinese-big5 iso-2022-8bit-ss2) iso-latin-1
default undecided 58 #("¤@" 0 2 (charset iso-8859-1)) iso-latin-1
default prefer-utf-8 58 #("¤@" 0 2 (charset iso-8859-1)) iso-latin-1
default utf-8-auto 58 "\244@" utf-8-auto
default undecided-dos 58 #("¤@" 0 2 (charset iso-8859-1)) iso-latin-1-dos
default "\244@\241" (iso-latin-1 in-is13194-devanagari japanese-shift-jis iso-2022-8bit-ss2) iso-latin-1
default undecided 59 #("¤@¡" 0 3 (charset iso-8859-1)) iso-latin-1
default prefer-utf-8 59 #("¤@¡" 0 3 (charset iso-8859-1)) iso-latin-1
default utf-8-auto 59 "\244@\241" utf-8-auto
default undecided-dos 59 #("¤@¡" 0 3 (charset iso-8859-1)) iso-latin-1-dos
default "\245\177" (iso-latin-1 in-is13194-devanagari japanese-shift-jis iso-2022-8bit-ss2) iso-latin-1
default undecided 60 #("¥\177" 0 2 (charset iso-8859-1)) iso-latin-1
default prefer-utf-8 60 #("¥\177" 0 2 (charset iso-8859-1)) iso-latin-1
default utf-8-auto 60 "\245\177" utf-8-auto
default undecided-dos 60 #("¥\177" 0 2 (charset iso-8859-1)) iso-latin-1-dos
default "\370\210\200\200\200" (raw-text) raw-text
default undecided 61 "\370\210\200\200\200" raw-text
default prefer-utf-8 61 "\370\210\200\200\200" raw-text
default utf-8-auto 61 "�����" utf-8-auto
default undecided-dos 61 "\370\210\200\200\200" raw-text-dos
default "\300\200" (utf-8 utf-8-auto raw-text) utf-8
default undecided 62 "\300\200" utf-8
default prefer-utf-8 62 "\300\200" utf-8
default utf-8-auto 62 "\300\200" utf-8
default undecided-dos 62 "\300\200" utf-8-dos
default "\355\240\200" (utf-8 utf-8-auto raw-text) utf-8
default undecided 63 "\355\240\200" utf-8
default prefer-utf-8 63 "\355\240\200" utf-8
default utf-8-auto 63 "\355\240\200" utf-8
default undecided-dos 63 "\355\240\200" utf-8-dos
default "\364\220\200\200" (utf-8 utf-8-auto raw-text) utf-8
default undecided 64 "����" utf-8
default prefer-utf-8 64 "����" utf-8
default utf-8-auto 64 "����" utf-8
default undecided-dos 64 "����" utf-8-dos
default "\233a" (japanese-shift-jis raw-text) japanese-shift-jis
default undecided 65 #("嫗" 0 1 (charset japanese-jisx0208)) japanese-shift-jis
default prefer-utf-8 65 #("嫗" 0 1 (charset japanese-jisx0208)) japanese-shift-jis
default utf-8-auto 65 "\233a" utf-8-auto
default undecided-dos 65 #("嫗" 0 1 (charset japanese-jisx0208)) japanese-shift-jis-dos
default "\205" (raw-text) raw-text
default undecided 66 "\205" raw-text
default prefer-utf-8 66 "\205" raw-text
default utf-8-auto 66 "\205" utf-8-auto
default undecided-dos 66 "\205" raw-text-dos
default "\201\330\246" (emacs-mule japanese-shift-jis raw-text) emacs-mule
default undecided 67 #("Ø\246" 0 2 (charset latin-iso8859-1)) emacs-mule
default prefer-utf-8 67 #("Ø\246" 0 2 (charset latin-iso8859-1)) emacs-mule
default utf-8-auto 67 "\201ئ" utf-8-auto
default undecided-dos 67 #("Ø\246" 0 2 (charset latin-iso8859-1)) emacs-mule-dos
default "\222\244\242" (iso-latin-1 emacs-mule japanese-shift-jis iso-2022-8bit-ss2) iso-latin-1
default undecided 68 #("¤¢" 0 3 (charset iso-8859-1)) iso-latin-1
default prefer-utf-8 68 #("¤¢" 0 3 (charset iso-8859-1)) iso-latin-1
default utf-8-auto 68 "\222\244\242" utf-8-auto
default undecided-dos 68 #("¤¢" 0 3 (charset iso-8859-1)) iso-latin-1-dos
default "\200\240a" (raw-text) raw-text
default undecided 69 "\200\240a" raw-text
default prefer-utf-8 69 "\200\240a" raw-text
default utf-8-auto 69 "\200\240a" utf-8-auto
default undecided-dos 69 "\200\240a" raw-text-dos
default "\240" (iso-latin-1 in-is13194-devanagari chinese-iso-8bit japanese-shift-jis iso-2022-8bit-ss2) iso-latin-1
default undecided 70 #(" " 0 1 (charset iso-8859-1)) iso-latin-1
default prefer-utf-8 70 #(" " 0 1 (charset iso-8859-1)) iso-latin-1
default utf-8-auto 70 "\240" utf-8-auto
default undecided-dos 70 #(" " 0 1 (charset iso-8859-1)) iso-latin-1-dos
default "\377" (iso-latin-1 emacs-mule in-is13194-devanagari chinese-iso-8bit iso-2022-8bit-ss2) iso-latin-1
default undecided 71 #("ÿ" 0 1 (charset iso-8859-1)) iso-latin-1
default prefer-utf-8 71 #("ÿ" 0 1 (charset iso-8859-1)) iso-latin-1
default utf-8-auto 71 "\377" utf-8-auto
default undecided-dos 71 #("ÿ" 0 1 (charset iso-8859-1)) iso-latin-1-dos
default "あ" (utf-8 utf-8-auto iso-2022-7bit) utf-8
default undecided 72 "あ" utf-8
default prefer-utf-8 72 "あ" utf-8
default utf-8-auto 72 "あ" utf-8
default undecided-dos 72 "あ" utf-8-dos
default "é\n" (utf-8-unix utf-8-auto-unix iso-2022-7bit-unix) utf-8-unix
default undecided 73 "é\n" utf-8-unix
default prefer-utf-8 73 "é\n" utf-8-unix
default utf-8-auto 73 "é\n" utf-8-unix
default undecided-dos 73 "é\n" utf-8-dos
default "あ\33$B" (iso-2022-7bit iso-2022-7bit-lock iso-2022-8bit-ss2 iso-2022-jp) iso-2022-7bit
default undecided 74 "あ" iso-2022-7bit
default prefer-utf-8 74 "あ" iso-2022-7bit
default utf-8-auto 74 "あ\33$B" utf-8
default undecided-dos 74 "あ" iso-2022-7bit-dos
default "ab" (undecided) undecided
default undecided 75 "ab" undecided
default prefer-utf-8 75 "ab" prefer-utf-8
default utf-8-auto 75 "ab" utf-8
default undecided-dos 75 "ab" undecided-dos
default "﻿" (utf-8 utf-8-auto iso-2022-7bit) utf-8
default undecided 76 "﻿" utf-8
default prefer-utf-8 76 "﻿" utf-8
default utf-8-auto 76 "﻿" utf-8
default undecided-dos 76 "﻿" utf-8-dos
default "日本語\15\n" (utf-8-dos utf-8-auto-dos iso-2022-7bit-dos) utf-8-dos
default undecided 77 "日本語\n" utf-8-dos
default prefer-utf-8 77 "日本語\n" utf-8-dos
default utf-8-auto 77 "日本語\n" utf-8-dos
default undecided-dos 77 "日本語\n" utf-8-dos
default "\351\n" (iso-latin-1-unix emacs-mule-unix in-is13194-devanagari-unix iso-2022-8bit-ss2-unix) iso-latin-1-unix
default undecided 78 #("é\n" 0 2 (charset iso-8859-1)) iso-latin-1-unix
default prefer-utf-8 78 #("é\n" 0 2 (charset iso-8859-1)) iso-latin-1-unix
default utf-8-auto 78 "\351\n" utf-8-auto-unix
default undecided-dos 78 #("é\n" 0 2 (charset iso-8859-1)) iso-latin-1-dos
default "\244\242" (iso-latin-1 in-is13194-devanagari chinese-iso-8bit japanese-shift-jis chinese-big5 iso-2022-8bit-ss2) iso-latin-1
default undecided 79 #("¤¢" 0 2 (charset iso-8859-1)) iso-latin-1
default prefer-utf-8 79 #("¤¢" 0 2 (charset iso-8859-1)) iso-latin-1
default utf-8-auto 79 "\244\242" utf-8-auto
default undecided-dos 79 #("¤¢" 0 2 (charset iso-8859-1)) iso-latin-1-dos
default "\377" (iso-latin-1 emacs-mule in-is13194-devanagari chinese-iso-8bit iso-2022-8bit-ss2) iso-latin-1
default undecided 80 #("ÿ" 0 1 (charset iso-8859-1)) iso-latin-1
default prefer-utf-8 80 #("ÿ" 0 1 (charset iso-8859-1)) iso-latin-1
default utf-8-auto 80 "\377" utf-8-auto
default undecided-dos 80 #("ÿ" 0 1 (charset iso-8859-1)) iso-latin-1-dos
default "﻿a" (utf-8 utf-8-auto utf-8-with-signature iso-2022-7bit) utf-8
default undecided 81 "﻿a" utf-8
default prefer-utf-8 81 "﻿a" utf-8
default utf-8-auto 81 "﻿a" utf-8-with-signature
default undecided-dos 81 "﻿a" utf-8-dos
default "\1\2\3\4\5\6\7\10\11\n\13\f\15\16\17\20\21\22\23\24\25\26\27\30\31\32\33\34\35\36\37 !\"#$%&'()*+,-./0123456789:;<=>?@ABCDEFGHIJKLMNOPQRSTUVWXYZ[\\]^_`abcdefghijklmnopqrstuvwxyz{|}~\177\200\201\202\203\204\205\206\207\210\211\212\213\214\215\216\217\220\221\222\223\224\225\226\227\230\231\232\233\234\235\236\237\240\241\242\243\244\245\246\247\250\251\252\253\254\255\256\257\260\261\262\263\264\265\266\267\270\271\272\273\274\275\276\277\300\301\302\303\304\305\306\307\310\311\312\313\314\315\316\317\320\321\322\323\324\325\326\327\330\331\332\333\334\335\336\337\340\341\342\343\344\345\346\347\350\351\352\353\354\355\356\357\360\361\362\363\364\365\366\367\370\371\372\373\374\375\376\377" (raw-text-unix) raw-text-unix
default undecided 82 "\1\2\3\4\5\6\7\10\11\n\13\f\15\16\17\20\21\22\23\24\25\26\27\30\31\32\33\34\35\36\37 !\"#$%&'()*+,-./0123456789:;<=>?@ABCDEFGHIJKLMNOPQRSTUVWXYZ[\\]^_`abcdefghijklmnopqrstuvwxyz{|}~\177\200\201\202\203\204\205\206\207\210\211\212\213\214\215\216\217\220\221\222\223\224\225\226\227\230\231\232\233\234\235\236\237\240\241\242\243\244\245\246\247\250\251\252\253\254\255\256\257\260\261\262\263\264\265\266\267\270\271\272\273\274\275\276\277\300\301\302\303\304\305\306\307\310\311\312\313\314\315\316\317\320\321\322\323\324\325\326\327\330\331\332\333\334\335\336\337\340\341\342\343\344\345\346\347\350\351\352\353\354\355\356\357\360\361\362\363\364\365\366\367\370\371\372\373\374\375\376\377" raw-text-unix
default prefer-utf-8 82 "\1\2\3\4\5\6\7\10\11\n\13\f\15\16\17\20\21\22\23\24\25\26\27\30\31\32\33\34\35\36\37 !\"#$%&'()*+,-./0123456789:;<=>?@ABCDEFGHIJKLMNOPQRSTUVWXYZ[\\]^_`abcdefghijklmnopqrstuvwxyz{|}~\177\200\201\202\203\204\205\206\207\210\211\212\213\214\215\216\217\220\221\222\223\224\225\226\227\230\231\232\233\234\235\236\237\240\241\242\243\244\245\246\247\250\251\252\253\254\255\256\257\260\261\262\263\264\265\266\267\270\271\272\273\274\275\276\277\300\301\302\303\304\305\306\307\310\311\312\313\314\315\316\317\320\321\322\323\324\325\326\327\330\331\332\333\334\335\336\337\340\341\342\343\344\345\346\347\350\351\352\353\354\355\356\357\360\361\362\363\364\365\366\367\370\371\372\373\374\375\376\377" raw-text-unix
default utf-8-auto 82 "\1\2\3\4\5\6\7\10\11\n\13\f\15\16\17\20\21\22\23\24\25\26\27\30\31\32\33\34\35\36\37 !\"#$%&'()*+,-./0123456789:;<=>?@ABCDEFGHIJKLMNOPQRSTUVWXYZ[\\]^_`abcdefghijklmnopqrstuvwxyz{|}~\177\200\201\202\203\204\205\206\207\210\211\212\213\214\215\216\217\220\221\222\223\224\225\226\227\230\231\232\233\234\235\236\237\240\241\242\243\244\245\246\247\250\251\252\253\254\255\256\257\260\261\262\263\264\265\266\267\270\271\272\273\274\275\276\277\300\301\302\303\304\305\306\307\310\311\312\313\314\315\316\317\320\321\322\323\324\325\326\327\330\331\332\333\334\335\336\337\340\341\342\343\344\345\346\347\350\351\352\353\354\355\356\357\360\361\362\363\364\365\366\367\370\371\372\373\374\375\376\377" utf-8-auto-unix
default undecided-dos 82 "\1\2\3\4\5\6\7\10\11\n\13\f\15\16\17\20\21\22\23\24\25\26\27\30\31\32\33\34\35\36\37 !\"#$%&'()*+,-./0123456789:;<=>?@ABCDEFGHIJKLMNOPQRSTUVWXYZ[\\]^_`abcdefghijklmnopqrstuvwxyz{|}~\177\200\201\202\203\204\205\206\207\210\211\212\213\214\215\216\217\220\221\222\223\224\225\226\227\230\231\232\233\234\235\236\237\240\241\242\243\244\245\246\247\250\251\252\253\254\255\256\257\260\261\262\263\264\265\266\267\270\271\272\273\274\275\276\277\300\301\302\303\304\305\306\307\310\311\312\313\314\315\316\317\320\321\322\323\324\325\326\327\330\331\332\333\334\335\336\337\340\341\342\343\344\345\346\347\350\351\352\353\354\355\356\357\360\361\362\363\364\365\366\367\370\371\372\373\374\375\376\377" raw-text-dos
default "\200\201\202\203\204\205\206\207\210\211\212\213\214\215\216\217\220\221\222\223\224\225\226\227\230\231\232\233\234\235\236\237\240\241\242\243\244\245\246\247\250\251\252\253\254\255\256\257\260\261\262\263\264\265\266\267\270\271\272\273\274\275\276\277\300\301\302\303\304\305\306\307\310\311\312\313\314\315\316\317\320\321\322\323\324\325\326\327\330\331\332\333\334\335\336\337\340\341\342\343\344\345\346\347\350\351\352\353\354\355\356\357\360\361\362\363\364\365\366\367\370\371\372\373\374\375\376\377" (raw-text) raw-text
default undecided 83 "\200\201\202\203\204\205\206\207\210\211\212\213\214\215\216\217\220\221\222\223\224\225\226\227\230\231\232\233\234\235\236\237\240\241\242\243\244\245\246\247\250\251\252\253\254\255\256\257\260\261\262\263\264\265\266\267\270\271\272\273\274\275\276\277\300\301\302\303\304\305\306\307\310\311\312\313\314\315\316\317\320\321\322\323\324\325\326\327\330\331\332\333\334\335\336\337\340\341\342\343\344\345\346\347\350\351\352\353\354\355\356\357\360\361\362\363\364\365\366\367\370\371\372\373\374\375\376\377" raw-text
default prefer-utf-8 83 "\200\201\202\203\204\205\206\207\210\211\212\213\214\215\216\217\220\221\222\223\224\225\226\227\230\231\232\233\234\235\236\237\240\241\242\243\244\245\246\247\250\251\252\253\254\255\256\257\260\261\262\263\264\265\266\267\270\271\272\273\274\275\276\277\300\301\302\303\304\305\306\307\310\311\312\313\314\315\316\317\320\321\322\323\324\325\326\327\330\331\332\333\334\335\336\337\340\341\342\343\344\345\346\347\350\351\352\353\354\355\356\357\360\361\362\363\364\365\366\367\370\371\372\373\374\375\376\377" raw-text
default utf-8-auto 83 "\200\201\202\203\204\205\206\207\210\211\212\213\214\215\216\217\220\221\222\223\224\225\226\227\230\231\232\233\234\235\236\237\240\241\242\243\244\245\246\247\250\251\252\253\254\255\256\257\260\261\262\263\264\265\266\267\270\271\272\273\274\275\276\277\300\301\302\303\304\305\306\307\310\311\312\313\314\315\316\317\320\321\322\323\324\325\326\327\330\331\332\333\334\335\336\337\340\341\342\343\344\345\346\347\350\351\352\353\354\355\356\357\360\361\362\363\364\365\366\367\370\371\372\373\374\375\376\377" utf-8-auto
default undecided-dos 83 "\200\201\202\203\204\205\206\207\210\211\212\213\214\215\216\217\220\221\222\223\224\225\226\227\230\231\232\233\234\235\236\237\240\241\242\243\244\245\246\247\250\251\252\253\254\255\256\257\260\261\262\263\264\265\266\267\270\271\272\273\274\275\276\277\300\301\302\303\304\305\306\307\310\311\312\313\314\315\316\317\320\321\322\323\324\325\326\327\330\331\332\333\334\335\336\337\340\341\342\343\344\345\346\347\350\351\352\353\354\355\356\357\360\361\362\363\364\365\366\367\370\371\372\373\374\375\376\377" raw-text-dos
default "\306\374\313\334\270\354\244\316\245\306\245\255\245\271\245\310\241\242\245\253\245\277\245\253\245\312\272\256\244\270\244\352\241\243\n\264\301\273\372\n" (iso-latin-1-unix in-is13194-devanagari-unix chinese-iso-8bit-unix chinese-big5-unix iso-2022-8bit-ss2-unix) iso-latin-1-unix
default undecided 84 #("ÆüËÜ¸ì¤Î¥Æ¥­¥¹¥È¡¢¥«¥¿¥«¥Êº®¤¸¤ê¡£\n´Á»ú\n" 0 40 (charset iso-8859-1)) iso-latin-1-unix
default prefer-utf-8 84 #("ÆüËÜ¸ì¤Î¥Æ¥­¥¹¥È¡¢¥«¥¿¥«¥Êº®¤¸¤ê¡£\n´Á»ú\n" 0 40 (charset iso-8859-1)) iso-latin-1-unix
default utf-8-auto 84 "\306\374\313ܸ\354\244Υƥ\255\245\271\245ȡ\242\245\253\245\277\245\253\245ʺ\256\244\270\244ꡣ\n\264\301\273\372\n" utf-8-auto-unix
default undecided-dos 84 #("ÆüËÜ¸ì¤Î¥Æ¥­¥¹¥È¡¢¥«¥¿¥«¥Êº®¤¸¤ê¡£\n´Á»ú\n" 0 40 (charset iso-8859-1)) iso-latin-1-dos
default "\223\372\226{\214\352\202\314\203e\203L\203X\203g\201A\203J\203^\203J\203i\215\254\202\266\202\350\201B\n\212\277\216\232\n" (japanese-shift-jis-unix raw-text-unix) japanese-shift-jis-unix
default undecided 85 #("日本語のテキスト、カタカナ混じり。\n漢字\n" 0 21 (charset japanese-jisx0208)) japanese-shift-jis-unix
default prefer-utf-8 85 #("日本語のテキスト、カタカナ混じり。\n漢字\n" 0 21 (charset japanese-jisx0208)) japanese-shift-jis-unix
default utf-8-auto 85 "\223\372\226{\214\352\202̃e\203L\203X\203g\201A\203J\203^\203J\203i\215\254\202\266\202\350\201B\n\212\277\216\232\n" utf-8-auto-unix
default undecided-dos 85 #("日本語のテキスト、カタカナ混じり。\n漢字\n" 0 21 (charset japanese-jisx0208)) japanese-shift-jis-dos
default "\33$BF|K\\8l$N%F%-%9%H!\"%+%?%+%J:.$8$j!#\33(B\15\n\33$B4A;z\33(B\15\n" (iso-2022-7bit-dos iso-2022-7bit-lock-dos iso-2022-8bit-ss2-dos iso-2022-jp-dos) iso-2022-7bit-dos
default undecided 86 #("日本語のテキスト、カタカナ混じり。\n漢字\n" 0 21 (charset japanese-jisx0208)) iso-2022-7bit-dos
default prefer-utf-8 86 #("日本語のテキスト、カタカナ混じり。\n漢字\n" 0 21 (charset japanese-jisx0208)) iso-2022-7bit-dos
default utf-8-auto 86 "\33$BF|K\\8l$N%F%-%9%H!\"%+%?%+%J:.$8$j!#\33(B\n\33$B4A;z\33(B\n" utf-8-dos
default undecided-dos 86 #("日本語のテキスト、カタカナ混じり。\n漢字\n" 0 21 (charset japanese-jisx0208)) iso-2022-7bit-dos
default "\376\377e\345g,\212\2360n0\3060\2550\2710\3100\0010\2530\2770\2530\312m\3670X0\2120\2\0\no\"[W\0\n" (no-conversion) no-conversion
default undecided 87 "日本語のテキスト、カタカナ混じり。\n漢字\n" utf-16be-with-signature-unix
default prefer-utf-8 87 "日本語のテキスト、カタカナ混じり。\n漢字\n" utf-16be-with-signature-unix
default utf-8-auto 87 "\376\377e\345g,\212\2360n0\3060\2550\2710\3100\0010\2530\2770\2530\312m\3670X0\2120\2\0\no\"[W\0\n" utf-8-auto-unix
default undecided-dos 87 "日本語のテキスト、カタカナ混じり。\n漢字\n" utf-16be-with-signature-dos
default "\345e,g\236\212n0\3060\2550\2710\3100\0010\2530\2770\2530\3120\367mX0\2120\0020\n\0\"oW[\n\0" (no-conversion) no-conversion
default undecided 88 "\345e,g\236\212n0\3060\2550\2710\3100\0010\2530\2770\2530\3120\367mX0\2120\0020\n\0\"oW[\n\0" no-conversion
default prefer-utf-8 88 "\345e,g\236\212n0\3060\2550\2710\3100\0010\2530\2770\2530\3120\367mX0\2120\0020\n\0\"oW[\n\0" no-conversion
default utf-8-auto 88 "\345e,g\236\212n0\3060\2550\2710\3100\0010\2530\2770\2530\3120\367mX0\2120\0020\n\0\"oW[\n\0" utf-8-auto-unix
default undecided-dos 88 "\345e,g\236\212n0\3060\2550\2710\3100\0010\2530\2770\2530\3120\367mX0\2120\0020\n\0\"oW[\n\0" no-conversion
default "\326\320\316\304\274\362\314\345\327\326\n" (iso-latin-1-unix emacs-mule-unix in-is13194-devanagari-unix chinese-iso-8bit-unix chinese-big5-unix iso-2022-8bit-ss2-unix) iso-latin-1-unix
default undecided 89 #("ÖÐÎÄ¼òÌå×Ö\n" 0 11 (charset iso-8859-1)) iso-latin-1-unix
default prefer-utf-8 89 #("ÖÐÎÄ¼òÌå×Ö\n" 0 11 (charset iso-8859-1)) iso-latin-1-unix
default utf-8-auto 89 "\326\320\316ļ\362\314\345\327\326\n" utf-8-auto-unix
default undecided-dos 89 #("ÖÐÎÄ¼òÌå×Ö\n" 0 11 (charset iso-8859-1)) iso-latin-1-dos
default "\244\244\244\345\301c\305\351\246r\n" (iso-latin-1-unix emacs-mule-unix in-is13194-devanagari-unix japanese-shift-jis-unix chinese-big5-unix iso-2022-8bit-ss2-unix) iso-latin-1-unix
default undecided 90 #("¤¤¤åÁcÅé¦r\n" 0 11 (charset iso-8859-1)) iso-latin-1-unix
default prefer-utf-8 90 #("¤¤¤åÁcÅé¦r\n" 0 11 (charset iso-8859-1)) iso-latin-1-unix
default utf-8-auto 90 "\244\244\244\345\301c\305\351\246r\n" utf-8-auto-unix
default undecided-dos 90 #("¤¤¤åÁcÅé¦r\n" 0 11 (charset iso-8859-1)) iso-latin-1-dos
default "\307\321\261\271\276\356 \305\330\275\272\306\256\n" (iso-latin-1-unix emacs-mule-unix in-is13194-devanagari-unix chinese-iso-8bit-unix chinese-big5-unix iso-2022-8bit-ss2-unix) iso-latin-1-unix
default undecided 91 #("ÇÑ±¹¾î ÅØ½ºÆ®\n" 0 14 (charset iso-8859-1)) iso-latin-1-unix
default prefer-utf-8 91 #("ÇÑ±¹¾î ÅØ½ºÆ®\n" 0 14 (charset iso-8859-1)) iso-latin-1-unix
default utf-8-auto 91 "\307ѱ\271\276\356 \305ؽ\272Ʈ\n" utf-8-auto-unix
default undecided-dos 91 #("ÇÑ±¹¾î ÅØ½ºÆ®\n" 0 14 (charset iso-8859-1)) iso-latin-1-dos
default "\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202" (utf-8 utf-8-auto japanese-shift-jis raw-text) utf-8
default undecided 92 "ああああああああああああああああああああああああああああああああああああああああああああああああああああああああああああああああああああああああああああああああああああああああああああああああああああ" utf-8
default prefer-utf-8 92 "ああああああああああああああああああああああああああああああああああああああああああああああああああああああああああああああああああああああああああああああああああああああああああああああああああああ" utf-8
default utf-8-auto 92 "ああああああああああああああああああああああああああああああああああああああああああああああああああああああああああああああああああああああああああああああああああああああああああああああああああああ" utf-8
default undecided-dos 92 "ああああああああああああああああああああああああああああああああああああああああああああああああああああああああああああああああああああああああああああああああああああああああああああああああああああ" utf-8-dos
default "\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201\202\343\201" (japanese-shift-jis raw-text) japanese-shift-jis
default undecided 93 #("縺ゅ≠縺ゅ≠縺ゅ≠縺ゅ≠縺ゅ≠縺ゅ≠縺ゅ≠縺ゅ≠縺ゅ≠縺ゅ≠縺ゅ≠縺ゅ≠縺ゅ≠縺ゅ≠縺ゅ≠縺ゅ≠縺ゅ≠縺ゅ≠縺ゅ≠縺ゅ≠縺ゅ≠縺ゅ≠縺ゅ≠縺ゅ≠縺ゅ≠縺ゅ≠縺ゅ≠縺ゅ≠縺ゅ≠縺ゅ≠縺ゅ≠縺ゅ≠縺ゅ≠縺ゅ≠縺ゅ≠縺ゅ≠縺ゅ≠縺ゅ≠縺ゅ≠縺ゅ≠縺ゅ≠縺ゅ≠縺ゅ≠縺ゅ≠縺ゅ≠縺ゅ≠縺ゅ≠縺ゅ≠縺ゅ≠縺ゅ≠縺" 0 151 (charset japanese-jisx0208)) japanese-shift-jis
default prefer-utf-8 93 #("縺ゅ≠縺ゅ≠縺ゅ≠縺ゅ≠縺ゅ≠縺ゅ≠縺ゅ≠縺ゅ≠縺ゅ≠縺ゅ≠縺ゅ≠縺ゅ≠縺ゅ≠縺ゅ≠縺ゅ≠縺ゅ≠縺ゅ≠縺ゅ≠縺ゅ≠縺ゅ≠縺ゅ≠縺ゅ≠縺ゅ≠縺ゅ≠縺ゅ≠縺ゅ≠縺ゅ≠縺ゅ≠縺ゅ≠縺ゅ≠縺ゅ≠縺ゅ≠縺ゅ≠縺ゅ≠縺ゅ≠縺ゅ≠縺ゅ≠縺ゅ≠縺ゅ≠縺ゅ≠縺ゅ≠縺ゅ≠縺ゅ≠縺ゅ≠縺ゅ≠縺ゅ≠縺ゅ≠縺ゅ≠縺ゅ≠縺ゅ≠縺" 0 151 (charset japanese-jisx0208)) japanese-shift-jis
default utf-8-auto 93 "ああああああああああああああああああああああああああああああああああああああああああああああああああああああああああああああああああああああああああああああああああああああああああああああああああああ\343\201" utf-8-auto
default undecided-dos 93 #("縺ゅ≠縺ゅ≠縺ゅ≠縺ゅ≠縺ゅ≠縺ゅ≠縺ゅ≠縺ゅ≠縺ゅ≠縺ゅ≠縺ゅ≠縺ゅ≠縺ゅ≠縺ゅ≠縺ゅ≠縺ゅ≠縺ゅ≠縺ゅ≠縺ゅ≠縺ゅ≠縺ゅ≠縺ゅ≠縺ゅ≠縺ゅ≠縺ゅ≠縺ゅ≠縺ゅ≠縺ゅ≠縺ゅ≠縺ゅ≠縺ゅ≠縺ゅ≠縺ゅ≠縺ゅ≠縺ゅ≠縺ゅ≠縺ゅ≠縺ゅ≠縺ゅ≠縺ゅ≠縺ゅ≠縺ゅ≠縺ゅ≠縺ゅ≠縺ゅ≠縺ゅ≠縺ゅ≠縺ゅ≠縺ゅ≠縺ゅ≠縺" 0 151 (charset japanese-jisx0208)) japanese-shift-jis-dos
(iso-latin-1 in-is13194-devanagari chinese-iso-8bit japanese-shift-jis chinese-big5 iso-2022-8bit-ss2) iso-latin-1
("Japanese" euc-jp) (utf-8 iso-2022-jp japanese-iso-8bit japanese-shift-jis iso-2022-jp-2 iso-2022-7bit iso-latin-1 iso-2022-8bit-ss2 emacs-mule raw-text in-is13194-devanagari utf-8-auto utf-8-with-signature utf-16 utf-16be-with-signature utf-16le-with-signature utf-16be utf-16le chinese-big5 undecided)
Japanese 0 (undecided) undecided
Japanese undecided 0 0 undecided
Japanese 1 (undecided) undecided
Japanese undecided 1 3 undecided
Japanese 2 (undecided-unix) undecided-unix
Japanese undecided 2 3 undecided
Japanese 3 (undecided-dos) undecided-dos
Japanese undecided 3 4 undecided-dos
Japanese 4 (undecided-mac) undecided-mac
Japanese undecided 4 3 undecided-mac
Japanese 5 (undecided-unix) undecided-unix
Japanese undecided 5 8 undecided-unix
Japanese 6 (no-conversion) no-conversion
Japanese undecided 6 3 undecided
Japanese 7 (no-conversion) no-conversion
Japanese undecided 7 3 no-conversion
Japanese 8 (no-conversion) no-conversion
Japanese undecided 8 3 no-conversion
Japanese 9 (iso-2022-jp iso-2022-jp-2 iso-2022-7bit iso-2022-8bit-ss2) iso-2022-jp
Japanese undecided 9 8 undecided
Japanese 10 (iso-2022-jp iso-2022-jp-2 iso-2022-7bit iso-2022-8bit-ss2) iso-2022-jp
Japanese undecided 10 9 undecided
Japanese 11 (iso-latin-1 iso-2022-8bit-ss2) iso-latin-1
Japanese undecided 11 9 iso-latin-1
Japanese 12 (iso-2022-jp iso-2022-jp-2 iso-2022-7bit iso-2022-8bit-ss2) iso-2022-jp
Japanese undecided 12 4 undecided
Japanese 13 (iso-2022-jp) iso-2022-jp
Japanese undecided 13 2 undecided
Japanese 14 (iso-2022-jp) iso-2022-jp
Japanese undecided 14 1 undecided
Japanese 15 (iso-2022-jp) iso-2022-jp
Japanese undecided 15 2 undecided
Japanese 16 (iso-2022-jp) iso-2022-jp
Japanese undecided 16 3 undecided
Japanese 17 (iso-2022-jp-2 iso-2022-7bit iso-2022-8bit-ss2) iso-2022-jp-2
Japanese undecided 17 4 undecided
Japanese 18 (iso-latin-1 iso-2022-8bit-ss2) iso-latin-1
Japanese undecided 18 3 iso-latin-1
Japanese 19 (iso-2022-jp-2) iso-2022-jp-2
Japanese undecided 19 2 undecided
Japanese 20 (iso-2022-jp-2) iso-2022-jp-2
Japanese undecided 20 1 undecided
Japanese 21 (iso-2022-jp-2) iso-2022-jp-2
Japanese undecided 21 2 undecided
Japanese 22 (iso-2022-jp japanese-iso-8bit iso-2022-jp-2 iso-2022-7bit iso-2022-8bit-ss2 in-is13194-devanagari) iso-2022-jp
Japanese undecided 22 6 undecided
Japanese 23 (iso-2022-jp) iso-2022-jp
Japanese undecided 23 2 undecided
Japanese 24 (iso-latin-1 iso-2022-8bit-ss2) iso-latin-1
Japanese undecided 24 4 iso-latin-1
Japanese 25 (iso-2022-jp-2 iso-2022-8bit-ss2) iso-2022-jp-2
Japanese undecided 25 6 undecided
Japanese 26 (iso-2022-7bit iso-2022-8bit-ss2) iso-2022-7bit
Japanese undecided 26 4 undecided
Japanese 27 (iso-2022-jp-2 iso-2022-8bit-ss2) iso-2022-jp-2
Japanese undecided 27 8 undecided
Japanese 28 (utf-8 utf-8-auto raw-text) utf-8
Japanese undecided 28 1 utf-8
Japanese 29 (utf-8-dos utf-8-auto-dos raw-text-dos) utf-8-dos
Japanese undecided 29 2 utf-8-dos
Japanese 30 (japanese-shift-jis raw-text) japanese-shift-jis
Japanese undecided 30 1 japanese-shift-jis
Japanese 31 (utf-8 japanese-iso-8bit japanese-shift-jis iso-latin-1 emacs-mule in-is13194-devanagari utf-8-auto iso-2022-8bit-ss2) utf-8
Japanese undecided 31 1 utf-8
Japanese 32 (utf-8 japanese-shift-jis iso-latin-1 emacs-mule in-is13194-devanagari utf-8-auto utf-8-with-signature chinese-big5 iso-2022-8bit-ss2) utf-8
Japanese undecided 32 2 utf-8
Japanese 33 (utf-8 japanese-shift-jis iso-latin-1 emacs-mule in-is13194-devanagari utf-8-auto utf-8-with-signature chinese-big5 iso-2022-8bit-ss2) utf-8
Japanese undecided 33 3 utf-8
Japanese 34 (utf-8 utf-8-auto utf-8-with-signature raw-text) utf-8
Japanese undecided 34 2 utf-8
Japanese 35 (japanese-iso-8bit japanese-shift-jis iso-latin-1 in-is13194-devanagari chinese-big5 iso-2022-8bit-ss2) japanese-iso-8bit
Japanese undecided 35 1 japanese-iso-8bit
Japanese 36 (japanese-iso-8bit japanese-shift-jis iso-latin-1 emacs-mule in-is13194-devanagari iso-2022-8bit-ss2) japanese-iso-8bit
Japanese undecided 36 2 japanese-iso-8bit
Japanese 37 (japanese-shift-jis iso-latin-1 emacs-mule in-is13194-devanagari chinese-big5 iso-2022-8bit-ss2) japanese-shift-jis
Japanese undecided 37 4 japanese-shift-jis
Japanese 38 (japanese-iso-8bit-unix japanese-shift-jis-unix emacs-mule-unix in-is13194-devanagari-unix iso-2022-8bit-ss2-unix) japanese-iso-8bit-unix
Japanese undecided 38 2 japanese-iso-8bit-unix
Japanese 39 (japanese-iso-8bit japanese-shift-jis in-is13194-devanagari iso-2022-8bit-ss2) japanese-iso-8bit
Japanese undecided 39 1 japanese-iso-8bit
Japanese 40 (japanese-shift-jis emacs-mule raw-text) japanese-shift-jis
Japanese undecided 40 1 japanese-shift-jis
Japanese 41 (japanese-shift-jis-unix emacs-mule-unix raw-text-unix) japanese-shift-jis-unix
Japanese undecided 41 4 japanese-shift-jis-unix
Japanese 42 (japanese-iso-8bit japanese-shift-jis iso-latin-1 emacs-mule in-is13194-devanagari chinese-big5 iso-2022-8bit-ss2) japanese-iso-8bit
Japanese undecided 42 1 japanese-iso-8bit
Japanese 43 (japanese-iso-8bit japanese-shift-jis iso-latin-1 emacs-mule in-is13194-devanagari iso-2022-8bit-ss2) japanese-iso-8bit
Japanese undecided 43 2 japanese-iso-8bit
Japanese 44 (japanese-shift-jis-unix iso-latin-1-unix emacs-mule-unix in-is13194-devanagari-unix iso-2022-8bit-ss2-unix) japanese-shift-jis-unix
Japanese undecided 44 4 japanese-shift-jis-unix
Japanese 45 (raw-text) raw-text
Japanese undecided 45 1 raw-text
Japanese 46 (raw-text) raw-text
Japanese undecided 46 1 raw-text
Japanese 47 (emacs-mule raw-text) emacs-mule
Japanese undecided 47 1 emacs-mule
Japanese 48 (iso-latin-1 in-is13194-devanagari chinese-big5 iso-2022-8bit-ss2) iso-latin-1
Japanese undecided 48 2 iso-latin-1
Japanese 49 (no-conversion) no-conversion
Japanese undecided 49 2 utf-16le-with-signature-unix
Japanese 50 (no-conversion) no-conversion
Japanese undecided 50 2 utf-16be-with-signature-unix
Japanese 51 (japanese-iso-8bit iso-latin-1 in-is13194-devanagari chinese-big5 iso-2022-8bit-ss2) japanese-iso-8bit
Japanese undecided 51 3 japanese-iso-8bit
Japanese 52 (japanese-iso-8bit iso-latin-1 in-is13194-devanagari utf-16 utf-16be-with-signature chinese-big5 iso-2022-8bit-ss2) japanese-iso-8bit
Japanese undecided 52 2 japanese-iso-8bit
Japanese 53 (japanese-iso-8bit iso-latin-1 emacs-mule in-is13194-devanagari iso-2022-8bit-ss2) japanese-iso-8bit
Japanese undecided 53 1 japanese-iso-8bit
Japanese 54 (iso-latin-1 emacs-mule in-is13194-devanagari iso-2022-8bit-ss2) iso-latin-1
Japanese undecided 54 3 iso-latin-1
Japanese 55 (iso-latin-1 in-is13194-devanagari iso-2022-8bit-ss2) iso-latin-1
Japanese undecided 55 6 iso-latin-1
Japanese 56 (japanese-shift-jis iso-latin-1 iso-2022-8bit-ss2) japanese-shift-jis
Japanese undecided 56 1 japanese-shift-jis
Japanese 57 (iso-latin-1 iso-2022-8bit-ss2) iso-latin-1
Japanese undecided 57 1 iso-latin-1
Japanese 58 (japanese-shift-jis iso-latin-1 in-is13194-devanagari chinese-big5 iso-2022-8bit-ss2) japanese-shift-jis
Japanese undecided 58 2 japanese-shift-jis
Japanese 59 (japanese-shift-jis iso-latin-1 in-is13194-devanagari iso-2022-8bit-ss2) japanese-shift-jis
Japanese undecided 59 3 japanese-shift-jis
Japanese 60 (japanese-shift-jis iso-latin-1 in-is13194-devanagari iso-2022-8bit-ss2) japanese-shift-jis
Japanese undecided 60 2 japanese-shift-jis
Japanese 61 (raw-text) raw-text
Japanese undecided 61 5 raw-text
Japanese 62 (utf-8 utf-8-auto raw-text) utf-8
Japanese undecided 62 2 utf-8
Japanese 63 (utf-8 utf-8-auto raw-text) utf-8
Japanese undecided 63 3 utf-8
Japanese 64 (utf-8 utf-8-auto raw-text) utf-8
Japanese undecided 64 1 utf-8
Japanese 65 (japanese-shift-jis raw-text) japanese-shift-jis
Japanese undecided 65 1 japanese-shift-jis
Japanese 66 (raw-text) raw-text
Japanese undecided 66 1 raw-text
Japanese 67 (japanese-shift-jis emacs-mule raw-text) japanese-shift-jis
Japanese undecided 67 2 japanese-shift-jis
Japanese 68 (japanese-shift-jis iso-latin-1 emacs-mule iso-2022-8bit-ss2) japanese-shift-jis
Japanese undecided 68 2 japanese-shift-jis
Japanese 69 (raw-text) raw-text
Japanese undecided 69 3 raw-text
Japanese 70 (japanese-iso-8bit japanese-shift-jis iso-latin-1 in-is13194-devanagari iso-2022-8bit-ss2) japanese-iso-8bit
Japanese undecided 70 1 japanese-iso-8bit
Japanese 71 (japanese-iso-8bit iso-latin-1 emacs-mule in-is13194-devanagari iso-2022-8bit-ss2) japanese-iso-8bit
Japanese undecided 71 1 japanese-iso-8bit
Japanese 72 (utf-8 utf-8-auto iso-2022-jp) utf-8
Japanese undecided 72 1 utf-8
Japanese 73 (utf-8-unix utf-8-auto-unix iso-2022-jp-unix) utf-8-unix
Japanese undecided 73 2 utf-8-unix
Japanese 74 (iso-2022-jp iso-2022-jp-2 iso-2022-7bit iso-2022-8bit-ss2) iso-2022-jp
Japanese undecided 74 1 iso-2022-jp
Japanese 75 (undecided) undecided
Japanese undecided 75 2 undecided
Japanese 76 (utf-8 utf-8-auto iso-2022-jp) utf-8
Japanese undecided 76 1 utf-8
Japanese 77 (utf-8-dos utf-8-auto-dos iso-2022-jp-dos) utf-8-dos
Japanese undecided 77 4 utf-8-dos
Japanese 78 (iso-latin-1-unix emacs-mule-unix in-is13194-devanagari-unix iso-2022-8bit-ss2-unix) iso-latin-1-unix
Japanese undecided 78 2 iso-latin-1-unix
Japanese 79 (japanese-iso-8bit japanese-shift-jis iso-latin-1 in-is13194-devanagari chinese-big5 iso-2022-8bit-ss2) japanese-iso-8bit
Japanese undecided 79 1 japanese-iso-8bit
Japanese 80 (japanese-iso-8bit iso-latin-1 emacs-mule in-is13194-devanagari iso-2022-8bit-ss2) japanese-iso-8bit
Japanese undecided 80 1 japanese-iso-8bit
Japanese 81 (utf-8 utf-8-auto utf-8-with-signature iso-2022-jp) utf-8
Japanese undecided 81 2 utf-8
Japanese 82 (raw-text-unix) raw-text-unix
Japanese undecided 82 255 raw-text-unix
Japanese 83 (raw-text) raw-text
Japanese undecided 83 128 raw-text
Japanese 84 (japanese-iso-8bit-unix iso-latin-1-unix in-is13194-devanagari-unix chinese-big5-unix iso-2022-8bit-ss2-unix) japanese-iso-8bit-unix
Japanese undecided 84 21 japanese-iso-8bit-unix
Japanese 85 (japanese-shift-jis-unix raw-text-unix) japanese-shift-jis-unix
Japanese undecided 85 21 japanese-shift-jis-unix
Japanese 86 (iso-2022-jp-dos iso-2022-jp-2-dos iso-2022-7bit-dos iso-2022-8bit-ss2-dos) iso-2022-jp-dos
Japanese undecided 86 21 iso-2022-jp-dos
Japanese 87 (no-conversion) no-conversion
Japanese undecided 87 21 utf-16be-with-signature-unix
Japanese 88 (no-conversion) no-conversion
Japanese undecided 88 42 no-conversion
Japanese 89 (japanese-iso-8bit-unix iso-latin-1-unix emacs-mule-unix in-is13194-devanagari-unix chinese-big5-unix iso-2022-8bit-ss2-unix) japanese-iso-8bit-unix
Japanese undecided 89 6 japanese-iso-8bit-unix
Japanese 90 (japanese-shift-jis-unix iso-latin-1-unix emacs-mule-unix in-is13194-devanagari-unix chinese-big5-unix iso-2022-8bit-ss2-unix) japanese-shift-jis-unix
Japanese undecided 90 9 japanese-shift-jis-unix
Japanese 91 (japanese-iso-8bit-unix iso-latin-1-unix emacs-mule-unix in-is13194-devanagari-unix chinese-big5-unix iso-2022-8bit-ss2-unix) japanese-iso-8bit-unix
Japanese undecided 91 8 japanese-iso-8bit-unix
Japanese 92 (utf-8 japanese-shift-jis utf-8-auto raw-text) utf-8
Japanese undecided 92 100 utf-8
Japanese 93 (japanese-shift-jis raw-text) japanese-shift-jis
Japanese undecided 93 151 japanese-shift-jis
(japanese-iso-8bit japanese-shift-jis iso-latin-1 in-is13194-devanagari chinese-big5 iso-2022-8bit-ss2) japanese-iso-8bit
("Korean") (korean-iso-8bit korean-cp949 iso-2022-kr utf-8 iso-2022-7bit iso-2022-8bit-ss2 emacs-mule raw-text iso-2022-jp japanese-shift-jis in-is13194-devanagari utf-8-auto utf-8-with-signature utf-16 utf-16be-with-signature utf-16le-with-signature utf-16be utf-16le chinese-big5 undecided)
Korean 0 (undecided) undecided
Korean undecided 0 0 undecided
Korean 1 (undecided) undecided
Korean undecided 1 3 undecided
Korean 2 (undecided-unix) undecided-unix
Korean undecided 2 3 undecided
Korean 3 (undecided-dos) undecided-dos
Korean undecided 3 4 undecided-dos
Korean 4 (undecided-mac) undecided-mac
Korean undecided 4 3 undecided-mac
Korean 5 (undecided-unix) undecided-unix
Korean undecided 5 8 undecided-unix
Korean 6 (no-conversion) no-conversion
Korean undecided 6 3 undecided
Korean 7 (no-conversion) no-conversion
Korean undecided 7 3 no-conversion
Korean 8 (no-conversion) no-conversion
Korean undecided 8 3 no-conversion
Korean 9 (iso-2022-7bit iso-2022-8bit-ss2 iso-2022-jp) iso-2022-7bit
Korean undecided 9 8 undecided
Korean 10 (iso-2022-7bit iso-2022-8bit-ss2 iso-2022-jp) iso-2022-7bit
Korean undecided 10 9 undecided
Korean 11 (iso-2022-8bit-ss2) iso-2022-8bit-ss2
Korean undecided 11 2 iso-2022-8bit-ss2
Korean 12 (iso-2022-kr iso-2022-7bit iso-2022-8bit-ss2 iso-2022-jp) iso-2022-kr
Korean undecided 12 4 undecided
Korean 13 (iso-2022-kr) iso-2022-kr
Korean undecided 13 2 undecided
Korean 14 (iso-2022-kr) iso-2022-kr
Korean undecided 14 1 undecided
Korean 15 (iso-2022-kr) iso-2022-kr
Korean undecided 15 2 undecided
Korean 16 (iso-2022-kr) iso-2022-kr
Korean undecided 16 3 undecided
Korean 17 (iso-2022-kr iso-2022-7bit iso-2022-8bit-ss2) iso-2022-kr
Korean undecided 17 4 undecided
Korean 18 (iso-2022-8bit-ss2) iso-2022-8bit-ss2
Korean undecided 18 3 iso-2022-8bit-ss2
Korean 19 (iso-2022-kr) iso-2022-kr
Korean undecided 19 2 undecided
Korean 20 (iso-2022-kr) iso-2022-kr
Korean undecided 20 1 undecided
Korean 21 (iso-2022-kr) iso-2022-kr
Korean undecided 21 2 undecided
Korean 22 (korean-iso-8bit iso-2022-kr iso-2022-7bit iso-2022-8bit-ss2 iso-2022-jp in-is13194-devanagari) korean-iso-8bit
Korean undecided 22 6 undecided
Korean 23 (iso-2022-kr) iso-2022-kr
Korean undecided 23 2 undecided
Korean 24 (iso-2022-8bit-ss2) iso-2022-8bit-ss2
Korean undecided 24 1 iso-2022-8bit-ss2
Korean 25 (iso-2022-8bit-ss2) iso-2022-8bit-ss2
Korean undecided 25 6 undecided
Korean 26 (iso-2022-7bit iso-2022-8bit-ss2) iso-2022-7bit
Korean undecided 26 4 undecided
Korean 27 (iso-2022-kr iso-2022-8bit-ss2) iso-2022-kr
Korean undecided 27 8 undecided
Korean 28 (utf-8 utf-8-auto raw-text) utf-8
Korean undecided 28 1 utf-8
Korean 29 (korean-cp949-dos utf-8-dos utf-8-auto-dos raw-text-dos) korean-cp949-dos
Korean undecided 29 3 korean-cp949-dos
Korean 30 (korean-cp949 japanese-shift-jis raw-text) korean-cp949
Korean undecided 30 2 korean-cp949
Korean 31 (korean-iso-8bit utf-8 emacs-mule japanese-shift-jis in-is13194-devanagari utf-8-auto iso-2022-8bit-ss2) korean-iso-8bit
Korean undecided 31 2 korean-iso-8bit
Korean 32 (korean-cp949 utf-8 emacs-mule japanese-shift-jis in-is13194-devanagari utf-8-auto utf-8-with-signature chinese-big5 iso-2022-8bit-ss2) korean-cp949
Korean undecided 32 2 korean-cp949
Korean 33 (korean-cp949 utf-8 emacs-mule japanese-shift-jis in-is13194-devanagari utf-8-auto utf-8-with-signature chinese-big5 iso-2022-8bit-ss2) korean-cp949
Korean undecided 33 3 korean-cp949
Korean 34 (korean-cp949 utf-8 utf-8-auto utf-8-with-signature raw-text) korean-cp949
Korean undecided 34 3 korean-cp949
Korean 35 (korean-iso-8bit korean-cp949 japanese-shift-jis in-is13194-devanagari chinese-big5 iso-2022-8bit-ss2) korean-iso-8bit
Korean undecided 35 1 korean-iso-8bit
Korean 36 (korean-iso-8bit emacs-mule japanese-shift-jis in-is13194-devanagari iso-2022-8bit-ss2) korean-iso-8bit
Korean undecided 36 2 korean-iso-8bit
Korean 37 (korean-cp949 emacs-mule japanese-shift-jis in-is13194-devanagari chinese-big5 iso-2022-8bit-ss2) korean-cp949
Korean undecided 37 2 korean-cp949
Korean 38 (korean-cp949-unix emacs-mule-unix japanese-shift-jis-unix raw-text-unix) korean-cp949-unix
Korean undecided 38 2 korean-cp949-unix
Korean 39 (japanese-shift-jis raw-text) japanese-shift-jis
Korean undecided 39 2 japanese-shift-jis
Korean 40 (korean-cp949 emacs-mule japanese-shift-jis raw-text) korean-cp949
Korean undecided 40 1 korean-cp949
Korean 41 (korean-cp949-unix emacs-mule-unix japanese-shift-jis-unix raw-text-unix) korean-cp949-unix
Korean undecided 41 4 korean-cp949-unix
Korean 42 (korean-iso-8bit korean-cp949 emacs-mule japanese-shift-jis in-is13194-devanagari chinese-big5 iso-2022-8bit-ss2) korean-iso-8bit
Korean undecided 42 1 korean-iso-8bit
Korean 43 (korean-iso-8bit emacs-mule japanese-shift-jis in-is13194-devanagari iso-2022-8bit-ss2) korean-iso-8bit
Korean undecided 43 2 korean-iso-8bit
Korean 44 (korean-cp949-unix emacs-mule-unix japanese-shift-jis-unix in-is13194-devanagari-unix iso-2022-8bit-ss2-unix) korean-cp949-unix
Korean undecided 44 3 korean-cp949-unix
Korean 45 (raw-text) raw-text
Korean undecided 45 1 raw-text
Korean 46 (raw-text) raw-text
Korean undecided 46 1 raw-text
Korean 47 (emacs-mule raw-text) emacs-mule
Korean undecided 47 1 emacs-mule
Korean 48 (korean-cp949 in-is13194-devanagari chinese-big5 iso-2022-8bit-ss2) korean-cp949
Korean undecided 48 2 korean-cp949
Korean 49 (no-conversion) no-conversion
Korean undecided 49 2 utf-16le-with-signature-unix
Korean 50 (no-conversion) no-conversion
Korean undecided 50 2 utf-16be-with-signature-unix
Korean 51 (korean-iso-8bit in-is13194-devanagari chinese-big5 iso-2022-8bit-ss2) korean-iso-8bit
Korean undecided 51 3 korean-iso-8bit
Korean 52 (korean-iso-8bit in-is13194-devanagari utf-16 utf-16be-with-signature chinese-big5 iso-2022-8bit-ss2) korean-iso-8bit
Korean undecided 52 2 korean-iso-8bit
Korean 53 (korean-iso-8bit emacs-mule in-is13194-devanagari iso-2022-8bit-ss2) korean-iso-8bit
Korean undecided 53 1 korean-iso-8bit
Korean 54 (emacs-mule in-is13194-devanagari iso-2022-8bit-ss2) emacs-mule
Korean undecided 54 3 emacs-mule
Korean 55 (in-is13194-devanagari iso-2022-8bit-ss2) in-is13194-devanagari
Korean undecided 55 6 in-is13194-devanagari
Korean 56 (korean-cp949 japanese-shift-jis iso-2022-8bit-ss2) korean-cp949
Korean undecided 56 1 korean-cp949
Korean 57 (iso-2022-8bit-ss2) iso-2022-8bit-ss2
Korean undecided 57 1 iso-2022-8bit-ss2
Korean 58 (korean-cp949 japanese-shift-jis in-is13194-devanagari chinese-big5 iso-2022-8bit-ss2) korean-cp949
Korean undecided 58 2 korean-cp949
Korean 59 (japanese-shift-jis in-is13194-devanagari iso-2022-8bit-ss2) japanese-shift-jis
Korean undecided 59 3 japanese-shift-jis
Korean 60 (korean-cp949 japanese-shift-jis in-is13194-devanagari iso-2022-8bit-ss2) korean-cp949
Korean undecided 60 2 korean-cp949
Korean 61 (raw-text) raw-text
Korean undecided 61 5 raw-text
Korean 62 (korean-cp949 utf-8 utf-8-auto raw-text) korean-cp949
Korean undecided 62 2 korean-cp949
Korean 63 (utf-8 utf-8-auto raw-text) utf-8
Korean undecided 63 3 utf-8
Korean 64 (korean-cp949 utf-8 utf-8-auto raw-text) korean-cp949
Korean undecided 64 4 korean-cp949
Korean 65 (korean-cp949 japanese-shift-jis raw-text) korean-cp949
Korean undecided 65 1 korean-cp949
Korean 66 (raw-text) raw-text
Korean undecided 66 1 raw-text
Korean 67 (emacs-mule japanese-shift-jis raw-text) emacs-mule
Korean undecided 67 2 emacs-mule
Korean 68 (emacs-mule japanese-shift-jis iso-2022-8bit-ss2) emacs-mule
Korean undecided 68 1 emacs-mule
Korean 69 (korean-cp949 raw-text) korean-cp949
Korean undecided 69 2 korean-cp949
Korean 70 (korean-iso-8bit japanese-shift-jis in-is13194-devanagari iso-2022-8bit-ss2) korean-iso-8bit
Korean undecided 70 1 korean-iso-8bit
Korean 71 (korean-iso-8bit emacs-mule in-is13194-devanagari iso-2022-8bit-ss2) korean-iso-8bit
Korean undecided 71 1 korean-iso-8bit
Korean 72 (utf-8 utf-8-auto korean-iso-8bit) utf-8
Korean undecided 72 1 utf-8
Korean 73 (utf-8-unix utf-8-auto-unix korean-iso-8bit-unix) utf-8-unix
Korean undecided 73 2 utf-8-unix
Korean 74 (utf-8 iso-2022-7bit iso-2022-8bit-ss2 iso-2022-jp utf-8-auto) utf-8
Korean undecided 74 4 utf-8
Korean 75 (undecided) undecided
Korean undecided 75 2 undecided
Korean 76 (utf-8 utf-8-auto korean-iso-8bit) utf-8
Korean undecided 76 1 utf-8
Korean 77 (utf-8-dos utf-8-auto-dos korean-iso-8bit-dos) utf-8-dos
Korean undecided 77 4 utf-8-dos
Korean 78 (korean-cp949-unix emacs-mule-unix in-is13194-devanagari-unix iso-2022-8bit-ss2-unix) korean-cp949-unix
Korean undecided 78 2 korean-cp949-unix
Korean 79 (korean-iso-8bit korean-cp949 japanese-shift-jis in-is13194-devanagari chinese-big5 iso-2022-8bit-ss2) korean-iso-8bit
Korean undecided 79 1 korean-iso-8bit
Korean 80 (korean-iso-8bit emacs-mule in-is13194-devanagari iso-2022-8bit-ss2) korean-iso-8bit
Korean undecided 80 1 korean-iso-8bit
Korean 81 (utf-8 utf-8-auto utf-8-with-signature korean-iso-8bit) utf-8
Korean undecided 81 2 utf-8
Korean 82 (raw-text-unix) raw-text-unix
Korean undecided 82 255 raw-text-unix
Korean 83 (raw-text) raw-text
Korean undecided 83 128 raw-text
Korean 84 (korean-iso-8bit-unix korean-cp949-unix in-is13194-devanagari-unix chinese-big5-unix iso-2022-8bit-ss2-unix) korean-iso-8bit-unix
Korean undecided 84 21 korean-iso-8bit-unix
Korean 85 (korean-cp949-unix japanese-shift-jis-unix raw-text-unix) korean-cp949-unix
Korean undecided 85 23 korean-cp949-unix
Korean 86 (iso-2022-7bit-dos iso-2022-8bit-ss2-dos iso-2022-jp-dos) iso-2022-7bit-dos
Korean undecided 86 21 iso-2022-7bit-dos
Korean 87 (no-conversion) no-conversion
Korean undecided 87 21 utf-16be-with-signature-unix
Korean 88 (no-conversion) no-conversion
Korean undecided 88 42 no-conversion
Korean 89 (korean-iso-8bit-unix korean-cp949-unix emacs-mule-unix in-is13194-devanagari-unix chinese-big5-unix iso-2022-8bit-ss2-unix) korean-iso-8bit-unix
Korean undecided 89 6 korean-iso-8bit-unix
Korean 90 (korean-cp949-unix emacs-mule-unix japanese-shift-jis-unix in-is13194-devanagari-unix chinese-big5-unix iso-2022-8bit-ss2-unix) korean-cp949-unix
Korean undecided 90 6 korean-cp949-unix
Korean 91 (korean-iso-8bit-unix korean-cp949-unix emacs-mule-unix in-is13194-devanagari-unix chinese-big5-unix iso-2022-8bit-ss2-unix) korean-iso-8bit-unix
Korean undecided 91 8 korean-iso-8bit-unix
Korean 92 (korean-cp949 utf-8 japanese-shift-jis utf-8-auto raw-text) korean-cp949
Korean undecided 92 200 korean-cp949
Korean 93 (korean-cp949 japanese-shift-jis raw-text) korean-cp949
Korean undecided 93 202 korean-cp949
(korean-iso-8bit korean-cp949 japanese-shift-jis in-is13194-devanagari chinese-big5 iso-2022-8bit-ss2) korean-iso-8bit
("Chinese-GB") (chinese-iso-8bit chinese-gbk chinese-big5 iso-2022-cn utf-8 iso-2022-7bit iso-2022-8bit-ss2 emacs-mule raw-text iso-2022-jp japanese-shift-jis in-is13194-devanagari utf-8-auto utf-8-with-signature utf-16 utf-16be-with-signature utf-16le-with-signature utf-16be utf-16le undecided)
Chinese-GB 0 (undecided) undecided
Chinese-GB undecided 0 0 undecided
Chinese-GB 1 (undecided) undecided
Chinese-GB undecided 1 3 undecided
Chinese-GB 2 (undecided-unix) undecided-unix
Chinese-GB undecided 2 3 undecided
Chinese-GB 3 (undecided-dos) undecided-dos
Chinese-GB undecided 3 4 undecided-dos
Chinese-GB 4 (undecided-mac) undecided-mac
Chinese-GB undecided 4 3 undecided-mac
Chinese-GB 5 (undecided-unix) undecided-unix
Chinese-GB undecided 5 8 undecided-unix
Chinese-GB 6 (no-conversion) no-conversion
Chinese-GB undecided 6 3 undecided
Chinese-GB 7 (no-conversion) no-conversion
Chinese-GB undecided 7 3 no-conversion
Chinese-GB 8 (no-conversion) no-conversion
Chinese-GB undecided 8 3 no-conversion
Chinese-GB 9 (iso-2022-7bit iso-2022-8bit-ss2 iso-2022-jp) iso-2022-7bit
Chinese-GB undecided 9 8 undecided
Chinese-GB 10 (iso-2022-7bit iso-2022-8bit-ss2 iso-2022-jp) iso-2022-7bit
Chinese-GB undecided 10 9 undecided
Chinese-GB 11 (iso-2022-8bit-ss2) iso-2022-8bit-ss2
Chinese-GB undecided 11 2 iso-2022-8bit-ss2
Chinese-GB 12 (iso-2022-cn iso-2022-7bit iso-2022-8bit-ss2 iso-2022-jp) iso-2022-cn
Chinese-GB undecided 12 4 undecided
Chinese-GB 13 (iso-2022-cn) iso-2022-cn
Chinese-GB undecided 13 2 undecided
Chinese-GB 14 (iso-2022-cn) iso-2022-cn
Chinese-GB undecided 14 1 undecided
Chinese-GB 15 (iso-2022-cn) iso-2022-cn
Chinese-GB undecided 15 2 undecided
Chinese-GB 16 (iso-2022-cn) iso-2022-cn
Chinese-GB undecided 16 3 undecided
Chinese-GB 17 (iso-2022-7bit iso-2022-8bit-ss2) iso-2022-7bit
Chinese-GB undecided 17 4 undecided
Chinese-GB 18 (iso-2022-8bit-ss2) iso-2022-8bit-ss2
Chinese-GB undecided 18 3 iso-2022-8bit-ss2
Chinese-GB 19 (iso-2022-cn) iso-2022-cn
Chinese-GB undecided 19 2 undecided
Chinese-GB 20 (iso-2022-cn) iso-2022-cn
Chinese-GB undecided 20 1 undecided
Chinese-GB 21 (iso-2022-cn) iso-2022-cn
Chinese-GB undecided 21 2 undecided
Chinese-GB 22 (chinese-iso-8bit iso-2022-cn iso-2022-7bit iso-2022-8bit-ss2 iso-2022-jp in-is13194-devanagari) chinese-iso-8bit
Chinese-GB undecided 22 6 undecided
Chinese-GB 23 (iso-2022-cn) iso-2022-cn
Chinese-GB undecided 23 2 undecided
Chinese-GB 24 (iso-2022-8bit-ss2) iso-2022-8bit-ss2
Chinese-GB undecided 24 1 iso-2022-8bit-ss2
Chinese-GB 25 (iso-2022-8bit-ss2) iso-2022-8bit-ss2
Chinese-GB undecided 25 6 undecided
Chinese-GB 26 (iso-2022-7bit iso-2022-8bit-ss2) iso-2022-7bit
Chinese-GB undecided 26 4 undecided
Chinese-GB 27 (iso-2022-8bit-ss2) iso-2022-8bit-ss2
Chinese-GB undecided 27 8 undecided
Chinese-GB 28 (utf-8 utf-8-auto chinese-big5) utf-8
Chinese-GB undecided 28 1 utf-8
Chinese-GB 29 (utf-8-dos utf-8-auto-dos chinese-big5-dos) utf-8-dos
Chinese-GB undecided 29 2 utf-8-dos
Chinese-GB 30 (chinese-gbk japanese-shift-jis chinese-big5) chinese-gbk
Chinese-GB undecided 30 1 chinese-gbk
Chinese-GB 31 (chinese-iso-8bit utf-8 emacs-mule japanese-shift-jis in-is13194-devanagari utf-8-auto iso-2022-8bit-ss2) chinese-iso-8bit
Chinese-GB undecided 31 2 chinese-iso-8bit
Chinese-GB 32 (chinese-gbk chinese-big5 utf-8 emacs-mule japanese-shift-jis in-is13194-devanagari utf-8-auto utf-8-with-signature iso-2022-8bit-ss2) chinese-gbk
Chinese-GB undecided 32 2 chinese-gbk
Chinese-GB 33 (chinese-gbk chinese-big5 utf-8 emacs-mule japanese-shift-jis in-is13194-devanagari utf-8-auto utf-8-with-signature iso-2022-8bit-ss2) chinese-gbk
Chinese-GB undecided 33 3 chinese-gbk
Chinese-GB 34 (chinese-gbk utf-8 utf-8-auto utf-8-with-signature raw-text) chinese-gbk
Chinese-GB undecided 34 3 chinese-gbk
Chinese-GB 35 (chinese-iso-8bit chinese-gbk chinese-big5 japanese-shift-jis in-is13194-devanagari iso-2022-8bit-ss2) chinese-iso-8bit
Chinese-GB undecided 35 1 chinese-iso-8bit
Chinese-GB 36 (chinese-iso-8bit emacs-mule japanese-shift-jis in-is13194-devanagari iso-2022-8bit-ss2) chinese-iso-8bit
Chinese-GB undecided 36 2 chinese-iso-8bit
Chinese-GB 37 (chinese-gbk chinese-big5 emacs-mule japanese-shift-jis in-is13194-devanagari iso-2022-8bit-ss2) chinese-gbk
Chinese-GB undecided 37 2 chinese-gbk
Chinese-GB 38 (chinese-gbk-unix emacs-mule-unix japanese-shift-jis-unix raw-text-unix) chinese-gbk-unix
Chinese-GB undecided 38 2 chinese-gbk-unix
Chinese-GB 39 (japanese-shift-jis raw-text) japanese-shift-jis
Chinese-GB undecided 39 2 japanese-shift-jis
Chinese-GB 40 (chinese-gbk emacs-mule japanese-shift-jis raw-text) chinese-gbk
Chinese-GB undecided 40 1 chinese-gbk
Chinese-GB 41 (chinese-gbk-unix emacs-mule-unix japanese-shift-jis-unix raw-text-unix) chinese-gbk-unix
Chinese-GB undecided 41 4 chinese-gbk-unix
Chinese-GB 42 (chinese-iso-8bit chinese-gbk chinese-big5 emacs-mule japanese-shift-jis in-is13194-devanagari iso-2022-8bit-ss2) chinese-iso-8bit
Chinese-GB undecided 42 1 chinese-iso-8bit
Chinese-GB 43 (chinese-iso-8bit emacs-mule japanese-shift-jis in-is13194-devanagari iso-2022-8bit-ss2) chinese-iso-8bit
Chinese-GB undecided 43 2 chinese-iso-8bit
Chinese-GB 44 (emacs-mule-unix japanese-shift-jis-unix in-is13194-devanagari-unix chinese-big5-unix) emacs-mule-unix
Chinese-GB undecided 44 4 emacs-mule-unix
Chinese-GB 45 (raw-text) raw-text
Chinese-GB undecided 45 1 raw-text
Chinese-GB 46 (raw-text) raw-text
Chinese-GB undecided 46 1 raw-text
Chinese-GB 47 (emacs-mule raw-text) emacs-mule
Chinese-GB undecided 47 1 emacs-mule
Chinese-GB 48 (chinese-gbk chinese-big5 in-is13194-devanagari iso-2022-8bit-ss2) chinese-gbk
Chinese-GB undecided 48 1 chinese-gbk
Chinese-GB 49 (no-conversion) no-conversion
Chinese-GB undecided 49 2 utf-16le-with-signature-unix
Chinese-GB 50 (no-conversion) no-conversion
Chinese-GB undecided 50 2 utf-16be-with-signature-unix
Chinese-GB 51 (chinese-iso-8bit chinese-big5 in-is13194-devanagari iso-2022-8bit-ss2) chinese-iso-8bit
Chinese-GB undecided 51 3 chinese-iso-8bit
Chinese-GB 52 (chinese-iso-8bit chinese-big5 in-is13194-devanagari utf-16 utf-16be-with-signature iso-2022-8bit-ss2) chinese-iso-8bit
Chinese-GB undecided 52 2 chinese-iso-8bit
Chinese-GB 53 (chinese-iso-8bit emacs-mule in-is13194-devanagari iso-2022-8bit-ss2) chinese-iso-8bit
Chinese-GB undecided 53 1 chinese-iso-8bit
Chinese-GB 54 (emacs-mule in-is13194-devanagari iso-2022-8bit-ss2) emacs-mule
Chinese-GB undecided 54 3 emacs-mule
Chinese-GB 55 (in-is13194-devanagari chinese-big5) in-is13194-devanagari
Chinese-GB undecided 55 6 in-is13194-devanagari
Chinese-GB 56 (chinese-gbk japanese-shift-jis iso-2022-8bit-ss2) chinese-gbk
Chinese-GB undecided 56 1 chinese-gbk
Chinese-GB 57 (iso-2022-8bit-ss2) iso-2022-8bit-ss2
Chinese-GB undecided 57 1 iso-2022-8bit-ss2
Chinese-GB 58 (chinese-gbk chinese-big5 japanese-shift-jis in-is13194-devanagari iso-2022-8bit-ss2) chinese-gbk
Chinese-GB undecided 58 1 chinese-gbk
Chinese-GB 59 (japanese-shift-jis in-is13194-devanagari iso-2022-8bit-ss2) japanese-shift-jis
Chinese-GB undecided 59 3 japanese-shift-jis
Chinese-GB 60 (chinese-gbk japanese-shift-jis in-is13194-devanagari chinese-big5) chinese-gbk
Chinese-GB undecided 60 1 chinese-gbk
Chinese-GB 61 (chinese-big5) chinese-big5
Chinese-GB undecided 61 5 chinese-big5
Chinese-GB 62 (chinese-gbk utf-8 utf-8-auto chinese-big5) chinese-gbk
Chinese-GB undecided 62 1 chinese-gbk
Chinese-GB 63 (utf-8 utf-8-auto chinese-big5) utf-8
Chinese-GB undecided 63 3 utf-8
Chinese-GB 64 (utf-8 utf-8-auto chinese-big5) utf-8
Chinese-GB undecided 64 1 utf-8
Chinese-GB 65 (chinese-gbk japanese-shift-jis raw-text) chinese-gbk
Chinese-GB undecided 65 1 chinese-gbk
Chinese-GB 66 (raw-text) raw-text
Chinese-GB undecided 66 1 raw-text
Chinese-GB 67 (emacs-mule japanese-shift-jis raw-text) emacs-mule
Chinese-GB undecided 67 2 emacs-mule
Chinese-GB 68 (emacs-mule japanese-shift-jis iso-2022-8bit-ss2) emacs-mule
Chinese-GB undecided 68 1 emacs-mule
Chinese-GB 69 (raw-text) raw-text
Chinese-GB undecided 69 3 raw-text
Chinese-GB 70 (chinese-iso-8bit japanese-shift-jis in-is13194-devanagari iso-2022-8bit-ss2) chinese-iso-8bit
Chinese-GB undecided 70 1 chinese-iso-8bit
Chinese-GB 71 (chinese-iso-8bit emacs-mule in-is13194-devanagari iso-2022-8bit-ss2) chinese-iso-8bit
Chinese-GB undecided 71 1 chinese-iso-8bit
Chinese-GB 72 (utf-8 utf-8-auto chinese-iso-8bit) utf-8
Chinese-GB undecided 72 1 utf-8
Chinese-GB 73 (utf-8-unix utf-8-auto-unix chinese-iso-8bit-unix) utf-8-unix
Chinese-GB undecided 73 2 utf-8-unix
Chinese-GB 74 (utf-8 iso-2022-7bit iso-2022-8bit-ss2 iso-2022-jp utf-8-auto) utf-8
Chinese-GB undecided 74 4 utf-8
Chinese-GB 75 (undecided) undecided
Chinese-GB undecided 75 2 undecided
Chinese-GB 76 (utf-8 utf-8-auto chinese-iso-8bit) utf-8
Chinese-GB undecided 76 1 utf-8
Chinese-GB 77 (utf-8-dos utf-8-auto-dos chinese-iso-8bit-dos) utf-8-dos
Chinese-GB undecided 77 4 utf-8-dos
Chinese-GB 78 (emacs-mule-unix in-is13194-devanagari-unix chinese-big5-unix) emacs-mule-unix
Chinese-GB undecided 78 2 emacs-mule-unix
Chinese-GB 79 (chinese-iso-8bit chinese-gbk chinese-big5 japanese-shift-jis in-is13194-devanagari iso-2022-8bit-ss2) chinese-iso-8bit
Chinese-GB undecided 79 1 chinese-iso-8bit
Chinese-GB 80 (chinese-iso-8bit emacs-mule in-is13194-devanagari iso-2022-8bit-ss2) chinese-iso-8bit
Chinese-GB undecided 80 1 chinese-iso-8bit
Chinese-GB 81 (utf-8 utf-8-auto utf-8-with-signature chinese-iso-8bit) utf-8
Chinese-GB undecided 81 2 utf-8
Chinese-GB 82 (raw-text-unix) raw-text-unix
Chinese-GB undecided 82 255 raw-text-unix
Chinese-GB 83 (raw-text) raw-text
Chinese-GB undecided 83 128 raw-text
Chinese-GB 84 (chinese-iso-8bit-unix chinese-gbk-unix chinese-big5-unix in-is13194-devanagari-unix iso-2022-8bit-ss2-unix) chinese-iso-8bit-unix
Chinese-GB undecided 84 21 chinese-iso-8bit-unix
Chinese-GB 85 (chinese-gbk-unix japanese-shift-jis-unix raw-text-unix) chinese-gbk-unix
Chinese-GB undecided 85 21 chinese-gbk-unix
Chinese-GB 86 (iso-2022-7bit-dos iso-2022-8bit-ss2-dos iso-2022-jp-dos) iso-2022-7bit-dos
Chinese-GB undecided 86 21 iso-2022-7bit-dos
Chinese-GB 87 (no-conversion) no-conversion
Chinese-GB undecided 87 21 utf-16be-with-signature-unix
Chinese-GB 88 (no-conversion) no-conversion
Chinese-GB undecided 88 42 no-conversion
Chinese-GB 89 (chinese-iso-8bit-unix chinese-gbk-unix chinese-big5-unix emacs-mule-unix in-is13194-devanagari-unix iso-2022-8bit-ss2-unix) chinese-iso-8bit-unix
Chinese-GB undecided 89 6 chinese-iso-8bit-unix
Chinese-GB 90 (chinese-gbk-unix chinese-big5-unix emacs-mule-unix japanese-shift-jis-unix in-is13194-devanagari-unix iso-2022-8bit-ss2-unix) chinese-gbk-unix
Chinese-GB undecided 90 6 chinese-gbk-unix
Chinese-GB 91 (chinese-iso-8bit-unix chinese-gbk-unix chinese-big5-unix emacs-mule-unix in-is13194-devanagari-unix iso-2022-8bit-ss2-unix) chinese-iso-8bit-unix
Chinese-GB undecided 91 8 chinese-iso-8bit-unix
Chinese-GB 92 (chinese-gbk utf-8 japanese-shift-jis utf-8-auto chinese-big5) chinese-gbk
Chinese-GB undecided 92 150 chinese-gbk
Chinese-GB 93 (chinese-gbk japanese-shift-jis chinese-big5) chinese-gbk
Chinese-GB undecided 93 151 chinese-gbk
(chinese-iso-8bit chinese-gbk chinese-big5 japanese-shift-jis in-is13194-devanagari iso-2022-8bit-ss2) chinese-iso-8bit
("Chinese-BIG5") (chinese-big5 iso-2022-cn chinese-iso-8bit chinese-gbk utf-8 iso-2022-7bit iso-2022-8bit-ss2 emacs-mule raw-text iso-2022-jp japanese-shift-jis in-is13194-devanagari utf-8-auto utf-8-with-signature utf-16 utf-16be-with-signature utf-16le-with-signature utf-16be utf-16le undecided)
Chinese-BIG5 0 (undecided) undecided
Chinese-BIG5 undecided 0 0 undecided
Chinese-BIG5 1 (undecided) undecided
Chinese-BIG5 undecided 1 3 undecided
Chinese-BIG5 2 (undecided-unix) undecided-unix
Chinese-BIG5 undecided 2 3 undecided
Chinese-BIG5 3 (undecided-dos) undecided-dos
Chinese-BIG5 undecided 3 4 undecided-dos
Chinese-BIG5 4 (undecided-mac) undecided-mac
Chinese-BIG5 undecided 4 3 undecided-mac
Chinese-BIG5 5 (undecided-unix) undecided-unix
Chinese-BIG5 undecided 5 8 undecided-unix
Chinese-BIG5 6 (no-conversion) no-conversion
Chinese-BIG5 undecided 6 3 undecided
Chinese-BIG5 7 (no-conversion) no-conversion
Chinese-BIG5 undecided 7 3 no-conversion
Chinese-BIG5 8 (no-conversion) no-conversion
Chinese-BIG5 undecided 8 3 no-conversion
Chinese-BIG5 9 (iso-2022-7bit iso-2022-8bit-ss2 iso-2022-jp) iso-2022-7bit
Chinese-BIG5 undecided 9 8 undecided
Chinese-BIG5 10 (iso-2022-7bit iso-2022-8bit-ss2 iso-2022-jp) iso-2022-7bit
Chinese-BIG5 undecided 10 9 undecided
Chinese-BIG5 11 (iso-2022-8bit-ss2) iso-2022-8bit-ss2
Chinese-BIG5 undecided 11 2 iso-2022-8bit-ss2
Chinese-BIG5 12 (iso-2022-cn iso-2022-7bit iso-2022-8bit-ss2 iso-2022-jp) iso-2022-cn
Chinese-BIG5 undecided 12 4 undecided
Chinese-BIG5 13 (iso-2022-cn) iso-2022-cn
Chinese-BIG5 undecided 13 2 undecided
Chinese-BIG5 14 (iso-2022-cn) iso-2022-cn
Chinese-BIG5 undecided 14 1 undecided
Chinese-BIG5 15 (iso-2022-cn) iso-2022-cn
Chinese-BIG5 undecided 15 2 undecided
Chinese-BIG5 16 (iso-2022-cn) iso-2022-cn
Chinese-BIG5 undecided 16 3 undecided
Chinese-BIG5 17 (iso-2022-7bit iso-2022-8bit-ss2) iso-2022-7bit
Chinese-BIG5 undecided 17 4 undecided
Chinese-BIG5 18 (iso-2022-8bit-ss2) iso-2022-8bit-ss2
Chinese-BIG5 undecided 18 3 iso-2022-8bit-ss2
Chinese-BIG5 19 (iso-2022-cn) iso-2022-cn
Chinese-BIG5 undecided 19 2 undecided
Chinese-BIG5 20 (iso-2022-cn) iso-2022-cn
Chinese-BIG5 undecided 20 1 undecided
Chinese-BIG5 21 (iso-2022-cn) iso-2022-cn
Chinese-BIG5 undecided 21 2 undecided
Chinese-BIG5 22 (iso-2022-cn chinese-iso-8bit iso-2022-7bit iso-2022-8bit-ss2 iso-2022-jp in-is13194-devanagari) iso-2022-cn
Chinese-BIG5 undecided 22 6 undecided
Chinese-BIG5 23 (iso-2022-cn) iso-2022-cn
Chinese-BIG5 undecided 23 2 undecided
Chinese-BIG5 24 (iso-2022-8bit-ss2) iso-2022-8bit-ss2
Chinese-BIG5 undecided 24 1 iso-2022-8bit-ss2
Chinese-BIG5 25 (iso-2022-8bit-ss2) iso-2022-8bit-ss2
Chinese-BIG5 undecided 25 6 undecided
Chinese-BIG5 26 (iso-2022-7bit iso-2022-8bit-ss2) iso-2022-7bit
Chinese-BIG5 undecided 26 4 undecided
Chinese-BIG5 27 (iso-2022-8bit-ss2) iso-2022-8bit-ss2
Chinese-BIG5 undecided 27 8 undecided
Chinese-BIG5 28 (utf-8 utf-8-auto chinese-big5) utf-8
Chinese-BIG5 undecided 28 1 utf-8
Chinese-BIG5 29 (utf-8-dos utf-8-auto-dos chinese-big5-dos) utf-8-dos
Chinese-BIG5 undecided 29 2 utf-8-dos
Chinese-BIG5 30 (chinese-gbk japanese-shift-jis chinese-big5) chinese-gbk
Chinese-BIG5 undecided 30 1 chinese-gbk
Chinese-BIG5 31 (chinese-iso-8bit utf-8 emacs-mule japanese-shift-jis in-is13194-devanagari utf-8-auto iso-2022-8bit-ss2) chinese-iso-8bit
Chinese-BIG5 undecided 31 2 chinese-iso-8bit
Chinese-BIG5 32 (chinese-big5 chinese-gbk utf-8 emacs-mule japanese-shift-jis in-is13194-devanagari utf-8-auto utf-8-with-signature iso-2022-8bit-ss2) chinese-big5
Chinese-BIG5 undecided 32 2 chinese-big5
Chinese-BIG5 33 (chinese-big5 chinese-gbk utf-8 emacs-mule japanese-shift-jis in-is13194-devanagari utf-8-auto utf-8-with-signature iso-2022-8bit-ss2) chinese-big5
Chinese-BIG5 undecided 33 3 chinese-big5
Chinese-BIG5 34 (chinese-gbk utf-8 utf-8-auto utf-8-with-signature raw-text) chinese-gbk
Chinese-BIG5 undecided 34 3 chinese-gbk
Chinese-BIG5 35 (chinese-big5 chinese-iso-8bit chinese-gbk japanese-shift-jis in-is13194-devanagari iso-2022-8bit-ss2) chinese-big5
Chinese-BIG5 undecided 35 1 chinese-big5
Chinese-BIG5 36 (chinese-iso-8bit emacs-mule japanese-shift-jis in-is13194-devanagari iso-2022-8bit-ss2) chinese-iso-8bit
Chinese-BIG5 undecided 36 2 chinese-iso-8bit
Chinese-BIG5 37 (chinese-big5 chinese-gbk emacs-mule japanese-shift-jis in-is13194-devanagari iso-2022-8bit-ss2) chinese-big5
Chinese-BIG5 undecided 37 2 chinese-big5
Chinese-BIG5 38 (chinese-gbk-unix emacs-mule-unix japanese-shift-jis-unix raw-text-unix) chinese-gbk-unix
Chinese-BIG5 undecided 38 2 chinese-gbk-unix
Chinese-BIG5 39 (japanese-shift-jis raw-text) japanese-shift-jis
Chinese-BIG5 undecided 39 2 japanese-shift-jis
Chinese-BIG5 40 (chinese-gbk emacs-mule japanese-shift-jis raw-text) chinese-gbk
Chinese-BIG5 undecided 40 1 chinese-gbk
Chinese-BIG5 41 (chinese-gbk-unix emacs-mule-unix japanese-shift-jis-unix raw-text-unix) chinese-gbk-unix
Chinese-BIG5 undecided 41 4 chinese-gbk-unix
Chinese-BIG5 42 (chinese-big5 chinese-iso-8bit chinese-gbk emacs-mule japanese-shift-jis in-is13194-devanagari iso-2022-8bit-ss2) chinese-big5
Chinese-BIG5 undecided 42 1 chinese-big5
Chinese-BIG5 43 (chinese-iso-8bit emacs-mule japanese-shift-jis in-is13194-devanagari iso-2022-8bit-ss2) chinese-iso-8bit
Chinese-BIG5 undecided 43 2 chinese-iso-8bit
Chinese-BIG5 44 (emacs-mule-unix japanese-shift-jis-unix in-is13194-devanagari-unix chinese-big5-unix) emacs-mule-unix
Chinese-BIG5 undecided 44 4 emacs-mule-unix
Chinese-BIG5 45 (raw-text) raw-text
Chinese-BIG5 undecided 45 1 raw-text
Chinese-BIG5 46 (raw-text) raw-text
Chinese-BIG5 undecided 46 1 raw-text
Chinese-BIG5 47 (emacs-mule raw-text) emacs-mule
Chinese-BIG5 undecided 47 1 emacs-mule
Chinese-BIG5 48 (chinese-big5 chinese-gbk in-is13194-devanagari iso-2022-8bit-ss2) chinese-big5
Chinese-BIG5 undecided 48 1 chinese-big5
Chinese-BIG5 49 (no-conversion) no-conversion
Chinese-BIG5 undecided 49 2 utf-16le-with-signature-unix
Chinese-BIG5 50 (no-conversion) no-conversion
Chinese-BIG5 undecided 50 2 utf-16be-with-signature-unix
Chinese-BIG5 51 (chinese-big5 chinese-iso-8bit in-is13194-devanagari iso-2022-8bit-ss2) chinese-big5
Chinese-BIG5 undecided 51 2 chinese-big5
Chinese-BIG5 52 (chinese-big5 chinese-iso-8bit in-is13194-devanagari utf-16 utf-16be-with-signature iso-2022-8bit-ss2) chinese-big5
Chinese-BIG5 undecided 52 2 chinese-big5
Chinese-BIG5 53 (chinese-iso-8bit emacs-mule in-is13194-devanagari iso-2022-8bit-ss2) chinese-iso-8bit
Chinese-BIG5 undecided 53 1 chinese-iso-8bit
Chinese-BIG5 54 (emacs-mule in-is13194-devanagari iso-2022-8bit-ss2) emacs-mule
Chinese-BIG5 undecided 54 3 emacs-mule
Chinese-BIG5 55 (in-is13194-devanagari chinese-big5) in-is13194-devanagari
Chinese-BIG5 undecided 55 6 in-is13194-devanagari
Chinese-BIG5 56 (chinese-gbk japanese-shift-jis iso-2022-8bit-ss2) chinese-gbk
Chinese-BIG5 undecided 56 1 chinese-gbk
Chinese-BIG5 57 (iso-2022-8bit-ss2) iso-2022-8bit-ss2
Chinese-BIG5 undecided 57 1 iso-2022-8bit-ss2
Chinese-BIG5 58 (chinese-big5 chinese-gbk japanese-shift-jis in-is13194-devanagari iso-2022-8bit-ss2) chinese-big5
Chinese-BIG5 undecided 58 1 chinese-big5
Chinese-BIG5 59 (japanese-shift-jis in-is13194-devanagari iso-2022-8bit-ss2) japanese-shift-jis
Chinese-BIG5 undecided 59 3 japanese-shift-jis
Chinese-BIG5 60 (chinese-gbk japanese-shift-jis in-is13194-devanagari chinese-big5) chinese-gbk
Chinese-BIG5 undecided 60 1 chinese-gbk
Chinese-BIG5 61 (chinese-big5) chinese-big5
Chinese-BIG5 undecided 61 5 chinese-big5
Chinese-BIG5 62 (chinese-gbk utf-8 utf-8-auto chinese-big5) chinese-gbk
Chinese-BIG5 undecided 62 1 chinese-gbk
Chinese-BIG5 63 (utf-8 utf-8-auto chinese-big5) utf-8
Chinese-BIG5 undecided 63 3 utf-8
Chinese-BIG5 64 (utf-8 utf-8-auto chinese-big5) utf-8
Chinese-BIG5 undecided 64 1 utf-8
Chinese-BIG5 65 (chinese-gbk japanese-shift-jis raw-text) chinese-gbk
Chinese-BIG5 undecided 65 1 chinese-gbk
Chinese-BIG5 66 (raw-text) raw-text
Chinese-BIG5 undecided 66 1 raw-text
Chinese-BIG5 67 (emacs-mule japanese-shift-jis raw-text) emacs-mule
Chinese-BIG5 undecided 67 2 emacs-mule
Chinese-BIG5 68 (emacs-mule japanese-shift-jis iso-2022-8bit-ss2) emacs-mule
Chinese-BIG5 undecided 68 1 emacs-mule
Chinese-BIG5 69 (raw-text) raw-text
Chinese-BIG5 undecided 69 3 raw-text
Chinese-BIG5 70 (chinese-iso-8bit japanese-shift-jis in-is13194-devanagari iso-2022-8bit-ss2) chinese-iso-8bit
Chinese-BIG5 undecided 70 1 chinese-iso-8bit
Chinese-BIG5 71 (chinese-iso-8bit emacs-mule in-is13194-devanagari iso-2022-8bit-ss2) chinese-iso-8bit
Chinese-BIG5 undecided 71 1 chinese-iso-8bit
Chinese-BIG5 72 (utf-8 utf-8-auto chinese-big5) utf-8
Chinese-BIG5 undecided 72 1 utf-8
Chinese-BIG5 73 (utf-8-unix utf-8-auto-unix chinese-big5-unix) utf-8-unix
Chinese-BIG5 undecided 73 2 utf-8-unix
Chinese-BIG5 74 (utf-8 iso-2022-7bit iso-2022-8bit-ss2 iso-2022-jp utf-8-auto) utf-8
Chinese-BIG5 undecided 74 4 utf-8
Chinese-BIG5 75 (undecided) undecided
Chinese-BIG5 undecided 75 2 undecided
Chinese-BIG5 76 (utf-8 utf-8-auto chinese-big5) utf-8
Chinese-BIG5 undecided 76 1 utf-8
Chinese-BIG5 77 (utf-8-dos utf-8-auto-dos chinese-big5-dos) utf-8-dos
Chinese-BIG5 undecided 77 4 utf-8-dos
Chinese-BIG5 78 (emacs-mule-unix in-is13194-devanagari-unix chinese-big5-unix) emacs-mule-unix
Chinese-BIG5 undecided 78 2 emacs-mule-unix
Chinese-BIG5 79 (chinese-big5 chinese-iso-8bit chinese-gbk japanese-shift-jis in-is13194-devanagari iso-2022-8bit-ss2) chinese-big5
Chinese-BIG5 undecided 79 1 chinese-big5
Chinese-BIG5 80 (chinese-iso-8bit emacs-mule in-is13194-devanagari iso-2022-8bit-ss2) chinese-iso-8bit
Chinese-BIG5 undecided 80 1 chinese-iso-8bit
Chinese-BIG5 81 (utf-8 utf-8-auto utf-8-with-signature chinese-big5) utf-8
Chinese-BIG5 undecided 81 2 utf-8
Chinese-BIG5 82 (raw-text-unix) raw-text-unix
Chinese-BIG5 undecided 82 255 raw-text-unix
Chinese-BIG5 83 (raw-text) raw-text
Chinese-BIG5 undecided 83 128 raw-text
Chinese-BIG5 84 (chinese-big5-unix chinese-iso-8bit-unix chinese-gbk-unix in-is13194-devanagari-unix iso-2022-8bit-ss2-unix) chinese-big5-unix
Chinese-BIG5 undecided 84 21 chinese-big5-unix
Chinese-BIG5 85 (chinese-gbk-unix japanese-shift-jis-unix raw-text-unix) chinese-gbk-unix
Chinese-BIG5 undecided 85 21 chinese-gbk-unix
Chinese-BIG5 86 (iso-2022-7bit-dos iso-2022-8bit-ss2-dos iso-2022-jp-dos) iso-2022-7bit-dos
Chinese-BIG5 undecided 86 21 iso-2022-7bit-dos
Chinese-BIG5 87 (no-conversion) no-conversion
Chinese-BIG5 undecided 87 21 utf-16be-with-signature-unix
Chinese-BIG5 88 (no-conversion) no-conversion
Chinese-BIG5 undecided 88 42 no-conversion
Chinese-BIG5 89 (chinese-big5-unix chinese-iso-8bit-unix chinese-gbk-unix emacs-mule-unix in-is13194-devanagari-unix iso-2022-8bit-ss2-unix) chinese-big5-unix
Chinese-BIG5 undecided 89 6 chinese-big5-unix
Chinese-BIG5 90 (chinese-big5-unix chinese-gbk-unix emacs-mule-unix japanese-shift-jis-unix in-is13194-devanagari-unix iso-2022-8bit-ss2-unix) chinese-big5-unix
Chinese-BIG5 undecided 90 6 chinese-big5-unix
Chinese-BIG5 91 (chinese-big5-unix chinese-iso-8bit-unix chinese-gbk-unix emacs-mule-unix in-is13194-devanagari-unix iso-2022-8bit-ss2-unix) chinese-big5-unix
Chinese-BIG5 undecided 91 8 chinese-big5-unix
Chinese-BIG5 92 (chinese-gbk utf-8 japanese-shift-jis utf-8-auto chinese-big5) chinese-gbk
Chinese-BIG5 undecided 92 150 chinese-gbk
Chinese-BIG5 93 (chinese-gbk japanese-shift-jis chinese-big5) chinese-gbk
Chinese-BIG5 undecided 93 151 chinese-gbk
(chinese-big5 chinese-iso-8bit chinese-gbk japanese-shift-jis in-is13194-devanagari iso-2022-8bit-ss2) chinese-big5
("Latin-1") (iso-latin-1 utf-8 iso-2022-7bit iso-2022-7bit-lock iso-2022-8bit-ss2 emacs-mule raw-text chinese-big5 chinese-iso-8bit iso-2022-jp japanese-shift-jis in-is13194-devanagari utf-8-auto utf-8-with-signature utf-16 utf-16be-with-signature utf-16le-with-signature utf-16be utf-16le undecided)
Latin-1 0 (undecided) undecided
Latin-1 undecided 0 0 undecided
Latin-1 1 (undecided) undecided
Latin-1 undecided 1 3 undecided
Latin-1 2 (undecided-unix) undecided-unix
Latin-1 undecided 2 3 undecided
Latin-1 3 (undecided-dos) undecided-dos
Latin-1 undecided 3 4 undecided-dos
Latin-1 4 (undecided-mac) undecided-mac
Latin-1 undecided 4 3 undecided-mac
Latin-1 5 (undecided-unix) undecided-unix
Latin-1 undecided 5 8 undecided-unix
Latin-1 6 (no-conversion) no-conversion
Latin-1 undecided 6 3 undecided
Latin-1 7 (no-conversion) no-conversion
Latin-1 undecided 7 3 no-conversion
Latin-1 8 (no-conversion) no-conversion
Latin-1 undecided 8 3 no-conversion
Latin-1 9 (iso-2022-7bit iso-2022-7bit-lock iso-2022-8bit-ss2 iso-2022-jp) iso-2022-7bit
Latin-1 undecided 9 8 undecided
Latin-1 10 (iso-2022-7bit iso-2022-7bit-lock iso-2022-8bit-ss2 iso-2022-jp) iso-2022-7bit
Latin-1 undecided 10 9 undecided
Latin-1 11 (iso-latin-1 iso-2022-8bit-ss2) iso-latin-1
Latin-1 undecided 11 9 iso-latin-1
Latin-1 12 (iso-2022-7bit iso-2022-7bit-lock iso-2022-8bit-ss2 iso-2022-jp) iso-2022-7bit
Latin-1 undecided 12 4 undecided
Latin-1 13 (iso-2022-7bit) iso-2022-7bit
Latin-1 undecided 13 2 undecided
Latin-1 14 (iso-2022-7bit) iso-2022-7bit
Latin-1 undecided 14 1 undecided
Latin-1 15 (iso-2022-7bit) iso-2022-7bit
Latin-1 undecided 15 2 undecided
Latin-1 16 (iso-2022-7bit) iso-2022-7bit
Latin-1 undecided 16 3 undecided
Latin-1 17 (iso-2022-7bit iso-2022-7bit-lock iso-2022-8bit-ss2) iso-2022-7bit
Latin-1 undecided 17 4 undecided
Latin-1 18 (iso-latin-1 iso-2022-8bit-ss2) iso-latin-1
Latin-1 undecided 18 3 iso-latin-1
Latin-1 19 (iso-2022-7bit-lock) iso-2022-7bit-lock
Latin-1 undecided 19 2 undecided
Latin-1 20 (iso-2022-7bit-lock) iso-2022-7bit-lock
Latin-1 undecided 20 1 undecided
Latin-1 21 (iso-2022-7bit-lock) iso-2022-7bit-lock
Latin-1 undecided 21 2 undecided
Latin-1 22 (iso-2022-7bit iso-2022-7bit-lock iso-2022-8bit-ss2 chinese-iso-8bit iso-2022-jp in-is13194-devanagari) iso-2022-7bit
Latin-1 undecided 22 6 undecided
Latin-1 23 (iso-2022-7bit) iso-2022-7bit
Latin-1 undecided 23 2 undecided
Latin-1 24 (iso-latin-1 iso-2022-8bit-ss2) iso-latin-1
Latin-1 undecided 24 4 iso-latin-1
Latin-1 25 (iso-2022-7bit-lock iso-2022-8bit-ss2) iso-2022-7bit-lock
Latin-1 undecided 25 6 undecided
Latin-1 26 (iso-2022-7bit iso-2022-7bit-lock iso-2022-8bit-ss2) iso-2022-7bit
Latin-1 undecided 26 4 undecided
Latin-1 27 (iso-2022-7bit-lock iso-2022-8bit-ss2) iso-2022-7bit-lock
Latin-1 undecided 27 8 undecided
Latin-1 28 (utf-8 utf-8-auto raw-text) utf-8
Latin-1 undecided 28 1 utf-8
Latin-1 29 (utf-8-dos utf-8-auto-dos raw-text-dos) utf-8-dos
Latin-1 undecided 29 2 utf-8-dos
Latin-1 30 (japanese-shift-jis raw-text) japanese-shift-jis
Latin-1 undecided 30 1 japanese-shift-jis
Latin-1 31 (iso-latin-1 utf-8 emacs-mule chinese-iso-8bit japanese-shift-jis in-is13194-devanagari utf-8-auto iso-2022-8bit-ss2) iso-latin-1
Latin-1 undecided 31 3 iso-latin-1
Latin-1 32 (iso-latin-1 utf-8 emacs-mule chinese-big5 japanese-shift-jis in-is13194-devanagari utf-8-auto utf-8-with-signature iso-2022-8bit-ss2) iso-latin-1
Latin-1 undecided 32 4 iso-latin-1
Latin-1 33 (iso-latin-1 utf-8 emacs-mule chinese-big5 japanese-shift-jis in-is13194-devanagari utf-8-auto utf-8-with-signature iso-2022-8bit-ss2) iso-latin-1
Latin-1 undecided 33 5 iso-latin-1
Latin-1 34 (utf-8 utf-8-auto utf-8-with-signature raw-text) utf-8
Latin-1 undecided 34 2 utf-8
Latin-1 35 (iso-latin-1 chinese-big5 chinese-iso-8bit japanese-shift-jis in-is13194-devanagari iso-2022-8bit-ss2) iso-latin-1
Latin-1 undecided 35 2 iso-latin-1
Latin-1 36 (iso-latin-1 emacs-mule chinese-iso-8bit japanese-shift-jis in-is13194-devanagari iso-2022-8bit-ss2) iso-latin-1
Latin-1 undecided 36 3 iso-latin-1
Latin-1 37 (iso-latin-1 emacs-mule chinese-big5 japanese-shift-jis in-is13194-devanagari iso-2022-8bit-ss2) iso-latin-1
Latin-1 undecided 37 4 iso-latin-1
Latin-1 38 (emacs-mule-unix japanese-shift-jis-unix raw-text-unix) emacs-mule-unix
Latin-1 undecided 38 2 emacs-mule-unix
Latin-1 39 (japanese-shift-jis raw-text) japanese-shift-jis
Latin-1 undecided 39 2 japanese-shift-jis
Latin-1 40 (emacs-mule japanese-shift-jis raw-text) emacs-mule
Latin-1 undecided 40 1 emacs-mule
Latin-1 41 (emacs-mule-unix japanese-shift-jis-unix raw-text-unix) emacs-mule-unix
Latin-1 undecided 41 4 emacs-mule-unix
Latin-1 42 (iso-latin-1 emacs-mule chinese-big5 chinese-iso-8bit japanese-shift-jis in-is13194-devanagari iso-2022-8bit-ss2) iso-latin-1
Latin-1 undecided 42 2 iso-latin-1
Latin-1 43 (iso-latin-1 emacs-mule chinese-iso-8bit japanese-shift-jis in-is13194-devanagari iso-2022-8bit-ss2) iso-latin-1
Latin-1 undecided 43 3 iso-latin-1
Latin-1 44 (iso-latin-1-unix emacs-mule-unix japanese-shift-jis-unix in-is13194-devanagari-unix iso-2022-8bit-ss2-unix) iso-latin-1-unix
Latin-1 undecided 44 4 iso-latin-1-unix
Latin-1 45 (raw-text) raw-text
Latin-1 undecided 45 1 raw-text
Latin-1 46 (raw-text) raw-text
Latin-1 undecided 46 1 raw-text
Latin-1 47 (emacs-mule raw-text) emacs-mule
Latin-1 undecided 47 1 emacs-mule
Latin-1 48 (iso-latin-1 chinese-big5 in-is13194-devanagari iso-2022-8bit-ss2) iso-latin-1
Latin-1 undecided 48 2 iso-latin-1
Latin-1 49 (no-conversion) no-conversion
Latin-1 undecided 49 2 utf-16le-with-signature-unix
Latin-1 50 (no-conversion) no-conversion
Latin-1 undecided 50 2 utf-16be-with-signature-unix
Latin-1 51 (iso-latin-1 chinese-big5 chinese-iso-8bit in-is13194-devanagari iso-2022-8bit-ss2) iso-latin-1
Latin-1 undecided 51 3 iso-latin-1
Latin-1 52 (iso-latin-1 chinese-big5 chinese-iso-8bit in-is13194-devanagari utf-16 utf-16be-with-signature iso-2022-8bit-ss2) iso-latin-1
Latin-1 undecided 52 2 iso-latin-1
Latin-1 53 (iso-latin-1 emacs-mule chinese-iso-8bit in-is13194-devanagari iso-2022-8bit-ss2) iso-latin-1
Latin-1 undecided 53 1 iso-latin-1
Latin-1 54 (iso-latin-1 emacs-mule in-is13194-devanagari iso-2022-8bit-ss2) iso-latin-1
Latin-1 undecided 54 3 iso-latin-1
Latin-1 55 (iso-latin-1 in-is13194-devanagari iso-2022-8bit-ss2) iso-latin-1
Latin-1 undecided 55 6 iso-latin-1
Latin-1 56 (iso-latin-1 japanese-shift-jis iso-2022-8bit-ss2) iso-latin-1
Latin-1 undecided 56 2 iso-latin-1
Latin-1 57 (iso-latin-1 iso-2022-8bit-ss2) iso-latin-1
Latin-1 undecided 57 1 iso-latin-1
Latin-1 58 (iso-latin-1 chinese-big5 japanese-shift-jis in-is13194-devanagari iso-2022-8bit-ss2) iso-latin-1
Latin-1 undecided 58 2 iso-latin-1
Latin-1 59 (iso-latin-1 japanese-shift-jis in-is13194-devanagari iso-2022-8bit-ss2) iso-latin-1
Latin-1 undecided 59 3 iso-latin-1
Latin-1 60 (iso-latin-1 japanese-shift-jis in-is13194-devanagari iso-2022-8bit-ss2) iso-latin-1
Latin-1 undecided 60 2 iso-latin-1
Latin-1 61 (raw-text) raw-text
Latin-1 undecided 61 5 raw-text
Latin-1 62 (utf-8 utf-8-auto raw-text) utf-8
Latin-1 undecided 62 2 utf-8
Latin-1 63 (utf-8 utf-8-auto raw-text) utf-8
Latin-1 undecided 63 3 utf-8
Latin-1 64 (utf-8 utf-8-auto raw-text) utf-8
Latin-1 undecided 64 1 utf-8
Latin-1 65 (japanese-shift-jis raw-text) japanese-shift-jis
Latin-1 undecided 65 1 japanese-shift-jis
Latin-1 66 (raw-text) raw-text
Latin-1 undecided 66 1 raw-text
Latin-1 67 (emacs-mule japanese-shift-jis raw-text) emacs-mule
Latin-1 undecided 67 2 emacs-mule
Latin-1 68 (iso-latin-1 emacs-mule japanese-shift-jis iso-2022-8bit-ss2) iso-latin-1
Latin-1 undecided 68 3 iso-latin-1
Latin-1 69 (raw-text) raw-text
Latin-1 undecided 69 3 raw-text
Latin-1 70 (iso-latin-1 chinese-iso-8bit japanese-shift-jis in-is13194-devanagari iso-2022-8bit-ss2) iso-latin-1
Latin-1 undecided 70 1 iso-latin-1
Latin-1 71 (iso-latin-1 emacs-mule chinese-iso-8bit in-is13194-devanagari iso-2022-8bit-ss2) iso-latin-1
Latin-1 undecided 71 1 iso-latin-1
Latin-1 72 (utf-8 utf-8-auto iso-latin-1) utf-8
Latin-1 undecided 72 1 utf-8
Latin-1 73 (utf-8-unix utf-8-auto-unix iso-latin-1-unix) utf-8-unix
Latin-1 undecided 73 2 utf-8-unix
Latin-1 74 (iso-2022-7bit iso-2022-7bit-lock iso-2022-8bit-ss2 iso-2022-jp) iso-2022-7bit
Latin-1 undecided 74 1 iso-2022-7bit
Latin-1 75 (undecided) undecided
Latin-1 undecided 75 2 undecided
Latin-1 76 (utf-8 utf-8-auto iso-latin-1) utf-8
Latin-1 undecided 76 1 utf-8
Latin-1 77 (utf-8-dos utf-8-auto-dos iso-latin-1-dos) utf-8-dos
Latin-1 undecided 77 4 utf-8-dos
Latin-1 78 (iso-latin-1-unix emacs-mule-unix in-is13194-devanagari-unix iso-2022-8bit-ss2-unix) iso-latin-1-unix
Latin-1 undecided 78 2 iso-latin-1-unix
Latin-1 79 (iso-latin-1 chinese-big5 chinese-iso-8bit japanese-shift-jis in-is13194-devanagari iso-2022-8bit-ss2) iso-latin-1
Latin-1 undecided 79 2 iso-latin-1
Latin-1 80 (iso-latin-1 emacs-mule chinese-iso-8bit in-is13194-devanagari iso-2022-8bit-ss2) iso-latin-1
Latin-1 undecided 80 1 iso-latin-1
Latin-1 81 (utf-8 utf-8-auto utf-8-with-signature iso-latin-1) utf-8
Latin-1 undecided 81 2 utf-8
Latin-1 82 (raw-text-unix) raw-text-unix
Latin-1 undecided 82 255 raw-text-unix
Latin-1 83 (raw-text) raw-text
Latin-1 undecided 83 128 raw-text
Latin-1 84 (iso-latin-1-unix chinese-big5-unix chinese-iso-8bit-unix in-is13194-devanagari-unix iso-2022-8bit-ss2-unix) iso-latin-1-unix
Latin-1 undecided 84 40 iso-latin-1-unix
Latin-1 85 (japanese-shift-jis-unix raw-text-unix) japanese-shift-jis-unix
Latin-1 undecided 85 21 japanese-shift-jis-unix
Latin-1 86 (iso-2022-7bit-dos iso-2022-7bit-lock-dos iso-2022-8bit-ss2-dos iso-2022-jp-dos) iso-2022-7bit-dos
Latin-1 undecided 86 21 iso-2022-7bit-dos
Latin-1 87 (no-conversion) no-conversion
Latin-1 undecided 87 21 utf-16be-with-signature-unix
Latin-1 88 (no-conversion) no-conversion
Latin-1 undecided 88 42 no-conversion
Latin-1 89 (iso-latin-1-unix emacs-mule-unix chinese-big5-unix chinese-iso-8bit-unix in-is13194-devanagari-unix iso-2022-8bit-ss2-unix) iso-latin-1-unix
Latin-1 undecided 89 11 iso-latin-1-unix
Latin-1 90 (iso-latin-1-unix emacs-mule-unix chinese-big5-unix japanese-shift-jis-unix in-is13194-devanagari-unix iso-2022-8bit-ss2-unix) iso-latin-1-unix
Latin-1 undecided 90 11 iso-latin-1-unix
Latin-1 91 (iso-latin-1-unix emacs-mule-unix chinese-big5-unix chinese-iso-8bit-unix in-is13194-devanagari-unix iso-2022-8bit-ss2-unix) iso-latin-1-unix
Latin-1 undecided 91 14 iso-latin-1-unix
Latin-1 92 (utf-8 japanese-shift-jis utf-8-auto raw-text) utf-8
Latin-1 undecided 92 100 utf-8
Latin-1 93 (japanese-shift-jis raw-text) japanese-shift-jis
Latin-1 undecided 93 151 japanese-shift-jis
(iso-latin-1 chinese-big5 chinese-iso-8bit japanese-shift-jis in-is13194-devanagari iso-2022-8bit-ss2) iso-latin-1
("Russian") (cyrillic-koi8 utf-8 iso-2022-7bit iso-2022-7bit-lock iso-2022-8bit-ss2 emacs-mule raw-text chinese-big5 chinese-iso-8bit iso-2022-jp japanese-shift-jis in-is13194-devanagari utf-8-auto utf-8-with-signature utf-16 utf-16be-with-signature utf-16le-with-signature utf-16be utf-16le undecided)
Russian 0 (undecided) undecided
Russian undecided 0 0 undecided
Russian 1 (undecided) undecided
Russian undecided 1 3 undecided
Russian 2 (undecided-unix) undecided-unix
Russian undecided 2 3 undecided
Russian 3 (undecided-dos) undecided-dos
Russian undecided 3 4 undecided-dos
Russian 4 (undecided-mac) undecided-mac
Russian undecided 4 3 undecided-mac
Russian 5 (undecided-unix) undecided-unix
Russian undecided 5 8 undecided-unix
Russian 6 (no-conversion) no-conversion
Russian undecided 6 3 undecided
Russian 7 (no-conversion) no-conversion
Russian undecided 7 3 no-conversion
Russian 8 (no-conversion) no-conversion
Russian undecided 8 3 no-conversion
Russian 9 (iso-2022-7bit iso-2022-7bit-lock iso-2022-8bit-ss2 iso-2022-jp) iso-2022-7bit
Russian undecided 9 8 undecided
Russian 10 (iso-2022-7bit iso-2022-7bit-lock iso-2022-8bit-ss2 iso-2022-jp) iso-2022-7bit
Russian undecided 10 9 undecided
Russian 11 (cyrillic-koi8 iso-2022-8bit-ss2) cyrillic-koi8
Russian undecided 11 9 cyrillic-koi8
Russian 12 (iso-2022-7bit iso-2022-7bit-lock iso-2022-8bit-ss2 iso-2022-jp) iso-2022-7bit
Russian undecided 12 4 undecided
Russian 13 (iso-2022-7bit) iso-2022-7bit
Russian undecided 13 2 undecided
Russian 14 (iso-2022-7bit) iso-2022-7bit
Russian undecided 14 1 undecided
Russian 15 (iso-2022-7bit) iso-2022-7bit
Russian undecided 15 2 undecided
Russian 16 (iso-2022-7bit) iso-2022-7bit
Russian undecided 16 3 undecided
Russian 17 (iso-2022-7bit iso-2022-7bit-lock iso-2022-8bit-ss2) iso-2022-7bit
Russian undecided 17 4 undecided
Russian 18 (cyrillic-koi8 iso-2022-8bit-ss2) cyrillic-koi8
Russian undecided 18 3 cyrillic-koi8
Russian 19 (iso-2022-7bit-lock) iso-2022-7bit-lock
Russian undecided 19 2 undecided
Russian 20 (iso-2022-7bit-lock) iso-2022-7bit-lock
Russian undecided 20 1 undecided
Russian 21 (iso-2022-7bit-lock) iso-2022-7bit-lock
Russian undecided 21 2 undecided
Russian 22 (iso-2022-7bit iso-2022-7bit-lock iso-2022-8bit-ss2 chinese-iso-8bit iso-2022-jp in-is13194-devanagari) iso-2022-7bit
Russian undecided 22 6 undecided
Russian 23 (iso-2022-7bit) iso-2022-7bit
Russian undecided 23 2 undecided
Russian 24 (cyrillic-koi8 iso-2022-8bit-ss2) cyrillic-koi8
Russian undecided 24 4 cyrillic-koi8
Russian 25 (iso-2022-7bit-lock iso-2022-8bit-ss2) iso-2022-7bit-lock
Russian undecided 25 6 undecided
Russian 26 (iso-2022-7bit iso-2022-7bit-lock iso-2022-8bit-ss2) iso-2022-7bit
Russian undecided 26 4 undecided
Russian 27 (iso-2022-7bit-lock iso-2022-8bit-ss2) iso-2022-7bit-lock
Russian undecided 27 8 undecided
Russian 28 (cyrillic-koi8 utf-8 utf-8-auto raw-text) cyrillic-koi8
Russian undecided 28 3 cyrillic-koi8
Russian 29 (cyrillic-koi8-dos utf-8-dos utf-8-auto-dos raw-text-dos) cyrillic-koi8-dos
Russian undecided 29 4 cyrillic-koi8-dos
Russian 30 (cyrillic-koi8 japanese-shift-jis raw-text) cyrillic-koi8
Russian undecided 30 2 cyrillic-koi8
Russian 31 (cyrillic-koi8 utf-8 emacs-mule chinese-iso-8bit japanese-shift-jis in-is13194-devanagari utf-8-auto iso-2022-8bit-ss2) cyrillic-koi8
Russian undecided 31 3 cyrillic-koi8
Russian 32 (cyrillic-koi8 utf-8 emacs-mule chinese-big5 japanese-shift-jis in-is13194-devanagari utf-8-auto utf-8-with-signature iso-2022-8bit-ss2) cyrillic-koi8
Russian undecided 32 4 cyrillic-koi8
Russian 33 (cyrillic-koi8 utf-8 emacs-mule chinese-big5 japanese-shift-jis in-is13194-devanagari utf-8-auto utf-8-with-signature iso-2022-8bit-ss2) cyrillic-koi8
Russian undecided 33 5 cyrillic-koi8
Russian 34 (cyrillic-koi8 utf-8 utf-8-auto utf-8-with-signature raw-text) cyrillic-koi8
Russian undecided 34 6 cyrillic-koi8
Russian 35 (cyrillic-koi8 chinese-big5 chinese-iso-8bit japanese-shift-jis in-is13194-devanagari iso-2022-8bit-ss2) cyrillic-koi8
Russian undecided 35 2 cyrillic-koi8
Russian 36 (cyrillic-koi8 emacs-mule chinese-iso-8bit japanese-shift-jis in-is13194-devanagari iso-2022-8bit-ss2) cyrillic-koi8
Russian undecided 36 3 cyrillic-koi8
Russian 37 (cyrillic-koi8 emacs-mule chinese-big5 japanese-shift-jis in-is13194-devanagari iso-2022-8bit-ss2) cyrillic-koi8
Russian undecided 37 4 cyrillic-koi8
Russian 38 (cyrillic-koi8-unix emacs-mule-unix japanese-shift-jis-unix raw-text-unix) cyrillic-koi8-unix
Russian undecided 38 3 cyrillic-koi8-unix
Russian 39 (cyrillic-koi8 japanese-shift-jis raw-text) cyrillic-koi8
Russian undecided 39 3 cyrillic-koi8
Russian 40 (cyrillic-koi8 emacs-mule japanese-shift-jis raw-text) cyrillic-koi8
Russian undecided 40 2 cyrillic-koi8
Russian 41 (cyrillic-koi8-unix emacs-mule-unix japanese-shift-jis-unix raw-text-unix) cyrillic-koi8-unix
Russian undecided 41 6 cyrillic-koi8-unix
Russian 42 (cyrillic-koi8 emacs-mule chinese-big5 chinese-iso-8bit japanese-shift-jis in-is13194-devanagari iso-2022-8bit-ss2) cyrillic-koi8
Russian undecided 42 2 cyrillic-koi8
Russian 43 (cyrillic-koi8 emacs-mule chinese-iso-8bit japanese-shift-jis in-is13194-devanagari iso-2022-8bit-ss2) cyrillic-koi8
Russian undecided 43 3 cyrillic-koi8
Russian 44 (cyrillic-koi8-unix emacs-mule-unix japanese-shift-jis-unix in-is13194-devanagari-unix iso-2022-8bit-ss2-unix) cyrillic-koi8-unix
Russian undecided 44 4 cyrillic-koi8-unix
Russian 45 (cyrillic-koi8 raw-text) cyrillic-koi8
Russian undecided 45 1 cyrillic-koi8
Russian 46 (cyrillic-koi8 raw-text) cyrillic-koi8
Russian undecided 46 1 cyrillic-koi8
Russian 47 (cyrillic-koi8 emacs-mule raw-text) cyrillic-koi8
Russian undecided 47 2 cyrillic-koi8
Russian 48 (cyrillic-koi8 chinese-big5 in-is13194-devanagari iso-2022-8bit-ss2) cyrillic-koi8
Russian undecided 48 2 cyrillic-koi8
Russian 49 (no-conversion) no-conversion
Russian undecided 49 2 utf-16le-with-signature-unix
Russian 50 (no-conversion) no-conversion
Russian undecided 50 2 utf-16be-with-signature-unix
Russian 51 (cyrillic-koi8 chinese-big5 chinese-iso-8bit in-is13194-devanagari iso-2022-8bit-ss2) cyrillic-koi8
Russian undecided 51 3 cyrillic-koi8
Russian 52 (cyrillic-koi8 chinese-big5 chinese-iso-8bit in-is13194-devanagari utf-16 utf-16be-with-signature iso-2022-8bit-ss2) cyrillic-koi8
Russian undecided 52 2 cyrillic-koi8
Russian 53 (cyrillic-koi8 emacs-mule chinese-iso-8bit in-is13194-devanagari iso-2022-8bit-ss2) cyrillic-koi8
Russian undecided 53 1 cyrillic-koi8
Russian 54 (cyrillic-koi8 emacs-mule in-is13194-devanagari iso-2022-8bit-ss2) cyrillic-koi8
Russian undecided 54 3 cyrillic-koi8
Russian 55 (cyrillic-koi8 in-is13194-devanagari iso-2022-8bit-ss2) cyrillic-koi8
Russian undecided 55 6 cyrillic-koi8
Russian 56 (cyrillic-koi8 japanese-shift-jis iso-2022-8bit-ss2) cyrillic-koi8
Russian undecided 56 2 cyrillic-koi8
Russian 57 (cyrillic-koi8 iso-2022-8bit-ss2) cyrillic-koi8
Russian undecided 57 1 cyrillic-koi8
Russian 58 (cyrillic-koi8 chinese-big5 japanese-shift-jis in-is13194-devanagari iso-2022-8bit-ss2) cyrillic-koi8
Russian undecided 58 2 cyrillic-koi8
Russian 59 (cyrillic-koi8 japanese-shift-jis in-is13194-devanagari iso-2022-8bit-ss2) cyrillic-koi8
Russian undecided 59 3 cyrillic-koi8
Russian 60 (cyrillic-koi8 japanese-shift-jis in-is13194-devanagari iso-2022-8bit-ss2) cyrillic-koi8
Russian undecided 60 2 cyrillic-koi8
Russian 61 (cyrillic-koi8 raw-text) cyrillic-koi8
Russian undecided 61 5 cyrillic-koi8
Russian 62 (cyrillic-koi8 utf-8 utf-8-auto raw-text) cyrillic-koi8
Russian undecided 62 2 cyrillic-koi8
Russian 63 (cyrillic-koi8 utf-8 utf-8-auto raw-text) cyrillic-koi8
Russian undecided 63 3 cyrillic-koi8
Russian 64 (cyrillic-koi8 utf-8 utf-8-auto raw-text) cyrillic-koi8
Russian undecided 64 4 cyrillic-koi8
Russian 65 (cyrillic-koi8 japanese-shift-jis raw-text) cyrillic-koi8
Russian undecided 65 2 cyrillic-koi8
Russian 66 (cyrillic-koi8 raw-text) cyrillic-koi8
Russian undecided 66 1 cyrillic-koi8
Russian 67 (cyrillic-koi8 emacs-mule japanese-shift-jis raw-text) cyrillic-koi8
Russian undecided 67 3 cyrillic-koi8
Russian 68 (cyrillic-koi8 emacs-mule japanese-shift-jis iso-2022-8bit-ss2) cyrillic-koi8
Russian undecided 68 3 cyrillic-koi8
Russian 69 (cyrillic-koi8 raw-text) cyrillic-koi8
Russian undecided 69 3 cyrillic-koi8
Russian 70 (cyrillic-koi8 chinese-iso-8bit japanese-shift-jis in-is13194-devanagari iso-2022-8bit-ss2) cyrillic-koi8
Russian undecided 70 1 cyrillic-koi8
Russian 71 (cyrillic-koi8 emacs-mule chinese-iso-8bit in-is13194-devanagari iso-2022-8bit-ss2) cyrillic-koi8
Russian undecided 71 1 cyrillic-koi8
Russian 72 (utf-8 utf-8-auto cyrillic-koi8) utf-8
Russian undecided 72 1 utf-8
Russian 73 (utf-8-unix utf-8-auto-unix cyrillic-koi8-unix) utf-8-unix
Russian undecided 73 2 utf-8-unix
Russian 74 (iso-2022-7bit iso-2022-7bit-lock iso-2022-8bit-ss2 iso-2022-jp) iso-2022-7bit
Russian undecided 74 1 iso-2022-7bit
Russian 75 (undecided) undecided
Russian undecided 75 2 undecided
Russian 76 (utf-8 utf-8-auto cyrillic-koi8) utf-8
Russian undecided 76 1 utf-8
Russian 77 (utf-8-dos utf-8-auto-dos cyrillic-koi8-dos) utf-8-dos
Russian undecided 77 4 utf-8-dos
Russian 78 (cyrillic-koi8-unix emacs-mule-unix in-is13194-devanagari-unix iso-2022-8bit-ss2-unix) cyrillic-koi8-unix
Russian undecided 78 2 cyrillic-koi8-unix
Russian 79 (cyrillic-koi8 chinese-big5 chinese-iso-8bit japanese-shift-jis in-is13194-devanagari iso-2022-8bit-ss2) cyrillic-koi8
Russian undecided 79 2 cyrillic-koi8
Russian 80 (cyrillic-koi8 emacs-mule chinese-iso-8bit in-is13194-devanagari iso-2022-8bit-ss2) cyrillic-koi8
Russian undecided 80 1 cyrillic-koi8
Russian 81 (utf-8 utf-8-auto utf-8-with-signature cyrillic-koi8) utf-8
Russian undecided 81 2 utf-8
Russian 82 (cyrillic-koi8-unix raw-text-unix) cyrillic-koi8-unix
Russian undecided 82 255 cyrillic-koi8-unix
Russian 83 (cyrillic-koi8 raw-text) cyrillic-koi8
Russian undecided 83 128 cyrillic-koi8
Russian 84 (cyrillic-koi8-unix chinese-big5-unix chinese-iso-8bit-unix in-is13194-devanagari-unix iso-2022-8bit-ss2-unix) cyrillic-koi8-unix
Russian undecided 84 40 cyrillic-koi8-unix
Russian 85 (cyrillic-koi8-unix japanese-shift-jis-unix raw-text-unix) cyrillic-koi8-unix
Russian undecided 85 40 cyrillic-koi8-unix
Russian 86 (iso-2022-7bit-dos iso-2022-7bit-lock-dos iso-2022-8bit-ss2-dos iso-2022-jp-dos) iso-2022-7bit-dos
Russian undecided 86 21 iso-2022-7bit-dos
Russian 87 (no-conversion) no-conversion
Russian undecided 87 21 utf-16be-with-signature-unix
Russian 88 (no-conversion) no-conversion
Russian undecided 88 42 no-conversion
Russian 89 (cyrillic-koi8-unix emacs-mule-unix chinese-big5-unix chinese-iso-8bit-unix in-is13194-devanagari-unix iso-2022-8bit-ss2-unix) cyrillic-koi8-unix
Russian undecided 89 11 cyrillic-koi8-unix
Russian 90 (cyrillic-koi8-unix emacs-mule-unix chinese-big5-unix japanese-shift-jis-unix in-is13194-devanagari-unix iso-2022-8bit-ss2-unix) cyrillic-koi8-unix
Russian undecided 90 11 cyrillic-koi8-unix
Russian 91 (cyrillic-koi8-unix emacs-mule-unix chinese-big5-unix chinese-iso-8bit-unix in-is13194-devanagari-unix iso-2022-8bit-ss2-unix) cyrillic-koi8-unix
Russian undecided 91 14 cyrillic-koi8-unix
Russian 92 (cyrillic-koi8 utf-8 japanese-shift-jis utf-8-auto raw-text) cyrillic-koi8
Russian undecided 92 300 cyrillic-koi8
Russian 93 (cyrillic-koi8 japanese-shift-jis raw-text) cyrillic-koi8
Russian undecided 93 302 cyrillic-koi8
(cyrillic-koi8 chinese-big5 chinese-iso-8bit japanese-shift-jis in-is13194-devanagari iso-2022-8bit-ss2) cyrillic-koi8
("UTF-8") (utf-8 iso-2022-7bit iso-latin-1 iso-2022-7bit-lock iso-2022-8bit-ss2 emacs-mule raw-text chinese-big5 chinese-iso-8bit iso-2022-jp japanese-shift-jis in-is13194-devanagari utf-8-auto utf-8-with-signature utf-16 utf-16be-with-signature utf-16le-with-signature utf-16be utf-16le undecided)
UTF-8 0 (undecided) undecided
UTF-8 undecided 0 0 undecided
UTF-8 1 (undecided) undecided
UTF-8 undecided 1 3 undecided
UTF-8 2 (undecided-unix) undecided-unix
UTF-8 undecided 2 3 undecided
UTF-8 3 (undecided-dos) undecided-dos
UTF-8 undecided 3 4 undecided-dos
UTF-8 4 (undecided-mac) undecided-mac
UTF-8 undecided 4 3 undecided-mac
UTF-8 5 (undecided-unix) undecided-unix
UTF-8 undecided 5 8 undecided-unix
UTF-8 6 (no-conversion) no-conversion
UTF-8 undecided 6 3 undecided
UTF-8 7 (no-conversion) no-conversion
UTF-8 undecided 7 3 no-conversion
UTF-8 8 (no-conversion) no-conversion
UTF-8 undecided 8 3 no-conversion
UTF-8 9 (iso-2022-7bit iso-2022-7bit-lock iso-2022-8bit-ss2 iso-2022-jp) iso-2022-7bit
UTF-8 undecided 9 8 undecided
UTF-8 10 (iso-2022-7bit iso-2022-7bit-lock iso-2022-8bit-ss2 iso-2022-jp) iso-2022-7bit
UTF-8 undecided 10 9 undecided
UTF-8 11 (iso-latin-1 iso-2022-8bit-ss2) iso-latin-1
UTF-8 undecided 11 9 iso-latin-1
UTF-8 12 (iso-2022-7bit iso-2022-7bit-lock iso-2022-8bit-ss2 iso-2022-jp) iso-2022-7bit
UTF-8 undecided 12 4 undecided
UTF-8 13 (iso-2022-7bit) iso-2022-7bit
UTF-8 undecided 13 2 undecided
UTF-8 14 (iso-2022-7bit) iso-2022-7bit
UTF-8 undecided 14 1 undecided
UTF-8 15 (iso-2022-7bit) iso-2022-7bit
UTF-8 undecided 15 2 undecided
UTF-8 16 (iso-2022-7bit) iso-2022-7bit
UTF-8 undecided 16 3 undecided
UTF-8 17 (iso-2022-7bit iso-2022-7bit-lock iso-2022-8bit-ss2) iso-2022-7bit
UTF-8 undecided 17 4 undecided
UTF-8 18 (iso-latin-1 iso-2022-8bit-ss2) iso-latin-1
UTF-8 undecided 18 3 iso-latin-1
UTF-8 19 (iso-2022-7bit-lock) iso-2022-7bit-lock
UTF-8 undecided 19 2 undecided
UTF-8 20 (iso-2022-7bit-lock) iso-2022-7bit-lock
UTF-8 undecided 20 1 undecided
UTF-8 21 (iso-2022-7bit-lock) iso-2022-7bit-lock
UTF-8 undecided 21 2 undecided
UTF-8 22 (iso-2022-7bit iso-2022-7bit-lock iso-2022-8bit-ss2 chinese-iso-8bit iso-2022-jp in-is13194-devanagari) iso-2022-7bit
UTF-8 undecided 22 6 undecided
UTF-8 23 (iso-2022-7bit) iso-2022-7bit
UTF-8 undecided 23 2 undecided
UTF-8 24 (iso-latin-1 iso-2022-8bit-ss2) iso-latin-1
UTF-8 undecided 24 4 iso-latin-1
UTF-8 25 (iso-2022-7bit-lock iso-2022-8bit-ss2) iso-2022-7bit-lock
UTF-8 undecided 25 6 undecided
UTF-8 26 (iso-2022-7bit iso-2022-7bit-lock iso-2022-8bit-ss2) iso-2022-7bit
UTF-8 undecided 26 4 undecided
UTF-8 27 (iso-2022-7bit-lock iso-2022-8bit-ss2) iso-2022-7bit-lock
UTF-8 undecided 27 8 undecided
UTF-8 28 (utf-8 utf-8-auto raw-text) utf-8
UTF-8 undecided 28 1 utf-8
UTF-8 29 (utf-8-dos utf-8-auto-dos raw-text-dos) utf-8-dos
UTF-8 undecided 29 2 utf-8-dos
UTF-8 30 (japanese-shift-jis raw-text) japanese-shift-jis
UTF-8 undecided 30 1 japanese-shift-jis
UTF-8 31 (utf-8 iso-latin-1 emacs-mule chinese-iso-8bit japanese-shift-jis in-is13194-devanagari utf-8-auto iso-2022-8bit-ss2) utf-8
UTF-8 undecided 31 1 utf-8
UTF-8 32 (utf-8 iso-latin-1 emacs-mule chinese-big5 japanese-shift-jis in-is13194-devanagari utf-8-auto utf-8-with-signature iso-2022-8bit-ss2) utf-8
UTF-8 undecided 32 2 utf-8
UTF-8 33 (utf-8 iso-latin-1 emacs-mule chinese-big5 japanese-shift-jis in-is13194-devanagari utf-8-auto utf-8-with-signature iso-2022-8bit-ss2) utf-8
UTF-8 undecided 33 3 utf-8
UTF-8 34 (utf-8 utf-8-auto utf-8-with-signature raw-text) utf-8
UTF-8 undecided 34 2 utf-8
UTF-8 35 (iso-latin-1 chinese-big5 chinese-iso-8bit japanese-shift-jis in-is13194-devanagari iso-2022-8bit-ss2) iso-latin-1
UTF-8 undecided 35 2 iso-latin-1
UTF-8 36 (iso-latin-1 emacs-mule chinese-iso-8bit japanese-shift-jis in-is13194-devanagari iso-2022-8bit-ss2) iso-latin-1
UTF-8 undecided 36 3 iso-latin-1
UTF-8 37 (iso-latin-1 emacs-mule chinese-big5 japanese-shift-jis in-is13194-devanagari iso-2022-8bit-ss2) iso-latin-1
UTF-8 undecided 37 4 iso-latin-1
UTF-8 38 (emacs-mule-unix japanese-shift-jis-unix raw-text-unix) emacs-mule-unix
UTF-8 undecided 38 2 emacs-mule-unix
UTF-8 39 (japanese-shift-jis raw-text) japanese-shift-jis
UTF-8 undecided 39 2 japanese-shift-jis
UTF-8 40 (emacs-mule japanese-shift-jis raw-text) emacs-mule
UTF-8 undecided 40 1 emacs-mule
UTF-8 41 (emacs-mule-unix japanese-shift-jis-unix raw-text-unix) emacs-mule-unix
UTF-8 undecided 41 4 emacs-mule-unix
UTF-8 42 (iso-latin-1 emacs-mule chinese-big5 chinese-iso-8bit japanese-shift-jis in-is13194-devanagari iso-2022-8bit-ss2) iso-latin-1
UTF-8 undecided 42 2 iso-latin-1
UTF-8 43 (iso-latin-1 emacs-mule chinese-iso-8bit japanese-shift-jis in-is13194-devanagari iso-2022-8bit-ss2) iso-latin-1
UTF-8 undecided 43 3 iso-latin-1
UTF-8 44 (iso-latin-1-unix emacs-mule-unix japanese-shift-jis-unix in-is13194-devanagari-unix iso-2022-8bit-ss2-unix) iso-latin-1-unix
UTF-8 undecided 44 4 iso-latin-1-unix
UTF-8 45 (raw-text) raw-text
UTF-8 undecided 45 1 raw-text
UTF-8 46 (raw-text) raw-text
UTF-8 undecided 46 1 raw-text
UTF-8 47 (emacs-mule raw-text) emacs-mule
UTF-8 undecided 47 1 emacs-mule
UTF-8 48 (iso-latin-1 chinese-big5 in-is13194-devanagari iso-2022-8bit-ss2) iso-latin-1
UTF-8 undecided 48 2 iso-latin-1
UTF-8 49 (no-conversion) no-conversion
UTF-8 undecided 49 2 utf-16le-with-signature-unix
UTF-8 50 (no-conversion) no-conversion
UTF-8 undecided 50 2 utf-16be-with-signature-unix
UTF-8 51 (iso-latin-1 chinese-big5 chinese-iso-8bit in-is13194-devanagari iso-2022-8bit-ss2) iso-latin-1
UTF-8 undecided 51 3 iso-latin-1
UTF-8 52 (iso-latin-1 chinese-big5 chinese-iso-8bit in-is13194-devanagari utf-16 utf-16be-with-signature iso-2022-8bit-ss2) iso-latin-1
UTF-8 undecided 52 2 iso-latin-1
UTF-8 53 (iso-latin-1 emacs-mule chinese-iso-8bit in-is13194-devanagari iso-2022-8bit-ss2) iso-latin-1
UTF-8 undecided 53 1 iso-latin-1
UTF-8 54 (iso-latin-1 emacs-mule in-is13194-devanagari iso-2022-8bit-ss2) iso-latin-1
UTF-8 undecided 54 3 iso-latin-1
UTF-8 55 (iso-latin-1 in-is13194-devanagari iso-2022-8bit-ss2) iso-latin-1
UTF-8 undecided 55 6 iso-latin-1
UTF-8 56 (iso-latin-1 japanese-shift-jis iso-2022-8bit-ss2) iso-latin-1
UTF-8 undecided 56 2 iso-latin-1
UTF-8 57 (iso-latin-1 iso-2022-8bit-ss2) iso-latin-1
UTF-8 undecided 57 1 iso-latin-1
UTF-8 58 (iso-latin-1 chinese-big5 japanese-shift-jis in-is13194-devanagari iso-2022-8bit-ss2) iso-latin-1
UTF-8 undecided 58 2 iso-latin-1
UTF-8 59 (iso-latin-1 japanese-shift-jis in-is13194-devanagari iso-2022-8bit-ss2) iso-latin-1
UTF-8 undecided 59 3 iso-latin-1
UTF-8 60 (iso-latin-1 japanese-shift-jis in-is13194-devanagari iso-2022-8bit-ss2) iso-latin-1
UTF-8 undecided 60 2 iso-latin-1
UTF-8 61 (raw-text) raw-text
UTF-8 undecided 61 5 raw-text
UTF-8 62 (utf-8 utf-8-auto raw-text) utf-8
UTF-8 undecided 62 2 utf-8
UTF-8 63 (utf-8 utf-8-auto raw-text) utf-8
UTF-8 undecided 63 3 utf-8
UTF-8 64 (utf-8 utf-8-auto raw-text) utf-8
UTF-8 undecided 64 1 utf-8
UTF-8 65 (japanese-shift-jis raw-text) japanese-shift-jis
UTF-8 undecided 65 1 japanese-shift-jis
UTF-8 66 (raw-text) raw-text
UTF-8 undecided 66 1 raw-text
UTF-8 67 (emacs-mule japanese-shift-jis raw-text) emacs-mule
UTF-8 undecided 67 2 emacs-mule
UTF-8 68 (iso-latin-1 emacs-mule japanese-shift-jis iso-2022-8bit-ss2) iso-latin-1
UTF-8 undecided 68 3 iso-latin-1
UTF-8 69 (raw-text) raw-text
UTF-8 undecided 69 3 raw-text
UTF-8 70 (iso-latin-1 chinese-iso-8bit japanese-shift-jis in-is13194-devanagari iso-2022-8bit-ss2) iso-latin-1
UTF-8 undecided 70 1 iso-latin-1
UTF-8 71 (iso-latin-1 emacs-mule chinese-iso-8bit in-is13194-devanagari iso-2022-8bit-ss2) iso-latin-1
UTF-8 undecided 71 1 iso-latin-1
UTF-8 72 (utf-8 utf-8-auto iso-2022-7bit) utf-8
UTF-8 undecided 72 1 utf-8
UTF-8 73 (utf-8-unix utf-8-auto-unix iso-2022-7bit-unix) utf-8-unix
UTF-8 undecided 73 2 utf-8-unix
UTF-8 74 (iso-2022-7bit iso-2022-7bit-lock iso-2022-8bit-ss2 iso-2022-jp) iso-2022-7bit
UTF-8 undecided 74 1 iso-2022-7bit
UTF-8 75 (undecided) undecided
UTF-8 undecided 75 2 undecided
UTF-8 76 (utf-8 utf-8-auto iso-2022-7bit) utf-8
UTF-8 undecided 76 1 utf-8
UTF-8 77 (utf-8-dos utf-8-auto-dos iso-2022-7bit-dos) utf-8-dos
UTF-8 undecided 77 4 utf-8-dos
UTF-8 78 (iso-latin-1-unix emacs-mule-unix in-is13194-devanagari-unix iso-2022-8bit-ss2-unix) iso-latin-1-unix
UTF-8 undecided 78 2 iso-latin-1-unix
UTF-8 79 (iso-latin-1 chinese-big5 chinese-iso-8bit japanese-shift-jis in-is13194-devanagari iso-2022-8bit-ss2) iso-latin-1
UTF-8 undecided 79 2 iso-latin-1
UTF-8 80 (iso-latin-1 emacs-mule chinese-iso-8bit in-is13194-devanagari iso-2022-8bit-ss2) iso-latin-1
UTF-8 undecided 80 1 iso-latin-1
UTF-8 81 (utf-8 utf-8-auto utf-8-with-signature iso-2022-7bit) utf-8
UTF-8 undecided 81 2 utf-8
UTF-8 82 (raw-text-unix) raw-text-unix
UTF-8 undecided 82 255 raw-text-unix
UTF-8 83 (raw-text) raw-text
UTF-8 undecided 83 128 raw-text
UTF-8 84 (iso-latin-1-unix chinese-big5-unix chinese-iso-8bit-unix in-is13194-devanagari-unix iso-2022-8bit-ss2-unix) iso-latin-1-unix
UTF-8 undecided 84 40 iso-latin-1-unix
UTF-8 85 (japanese-shift-jis-unix raw-text-unix) japanese-shift-jis-unix
UTF-8 undecided 85 21 japanese-shift-jis-unix
UTF-8 86 (iso-2022-7bit-dos iso-2022-7bit-lock-dos iso-2022-8bit-ss2-dos iso-2022-jp-dos) iso-2022-7bit-dos
UTF-8 undecided 86 21 iso-2022-7bit-dos
UTF-8 87 (no-conversion) no-conversion
UTF-8 undecided 87 21 utf-16be-with-signature-unix
UTF-8 88 (no-conversion) no-conversion
UTF-8 undecided 88 42 no-conversion
UTF-8 89 (iso-latin-1-unix emacs-mule-unix chinese-big5-unix chinese-iso-8bit-unix in-is13194-devanagari-unix iso-2022-8bit-ss2-unix) iso-latin-1-unix
UTF-8 undecided 89 11 iso-latin-1-unix
UTF-8 90 (iso-latin-1-unix emacs-mule-unix chinese-big5-unix japanese-shift-jis-unix in-is13194-devanagari-unix iso-2022-8bit-ss2-unix) iso-latin-1-unix
UTF-8 undecided 90 11 iso-latin-1-unix
UTF-8 91 (iso-latin-1-unix emacs-mule-unix chinese-big5-unix chinese-iso-8bit-unix in-is13194-devanagari-unix iso-2022-8bit-ss2-unix) iso-latin-1-unix
UTF-8 undecided 91 14 iso-latin-1-unix
UTF-8 92 (utf-8 japanese-shift-jis utf-8-auto raw-text) utf-8
UTF-8 undecided 92 100 utf-8
UTF-8 93 (japanese-shift-jis raw-text) japanese-shift-jis
UTF-8 undecided 93 151 japanese-shift-jis
(iso-latin-1 chinese-big5 chinese-iso-8bit japanese-shift-jis in-is13194-devanagari iso-2022-8bit-ss2) iso-latin-1
(japanese-shift-jis utf-8 iso-2022-7bit iso-latin-1 iso-2022-7bit-lock iso-2022-8bit-ss2 emacs-mule raw-text chinese-big5 chinese-iso-8bit iso-2022-jp in-is13194-devanagari utf-8-auto utf-8-with-signature utf-16 utf-16be-with-signature utf-16le-with-signature utf-16be utf-16le undecided)
sj 0 (undecided) undecided
sj undecided 0 0 undecided
sj 1 (undecided) undecided
sj undecided 1 3 undecided
sj 2 (undecided-unix) undecided-unix
sj undecided 2 3 undecided
sj 3 (undecided-dos) undecided-dos
sj undecided 3 4 undecided-dos
sj 4 (undecided-mac) undecided-mac
sj undecided 4 3 undecided-mac
sj 5 (undecided-unix) undecided-unix
sj undecided 5 8 undecided-unix
sj 6 (no-conversion) no-conversion
sj undecided 6 3 undecided
sj 7 (no-conversion) no-conversion
sj undecided 7 3 no-conversion
sj 8 (no-conversion) no-conversion
sj undecided 8 3 no-conversion
sj 9 (iso-2022-7bit iso-2022-7bit-lock iso-2022-8bit-ss2 iso-2022-jp) iso-2022-7bit
sj undecided 9 8 undecided
sj 10 (iso-2022-7bit iso-2022-7bit-lock iso-2022-8bit-ss2 iso-2022-jp) iso-2022-7bit
sj undecided 10 9 undecided
sj 11 (iso-latin-1 iso-2022-8bit-ss2) iso-latin-1
sj undecided 11 9 iso-latin-1
sj 12 (iso-2022-7bit iso-2022-7bit-lock iso-2022-8bit-ss2 iso-2022-jp) iso-2022-7bit
sj undecided 12 4 undecided
sj 13 (iso-2022-7bit) iso-2022-7bit
sj undecided 13 2 undecided
sj 14 (iso-2022-7bit) iso-2022-7bit
sj undecided 14 1 undecided
sj 15 (iso-2022-7bit) iso-2022-7bit
sj undecided 15 2 undecided
sj 16 (iso-2022-7bit) iso-2022-7bit
sj undecided 16 3 undecided
sj 17 (iso-2022-7bit iso-2022-7bit-lock iso-2022-8bit-ss2) iso-2022-7bit
sj undecided 17 4 undecided
sj 18 (iso-latin-1 iso-2022-8bit-ss2) iso-latin-1
sj undecided 18 3 iso-latin-1
sj 19 (iso-2022-7bit-lock) iso-2022-7bit-lock
sj undecided 19 2 undecided
sj 20 (iso-2022-7bit-lock) iso-2022-7bit-lock
sj undecided 20 1 undecided
sj 21 (iso-2022-7bit-lock) iso-2022-7bit-lock
sj undecided 21 2 undecided
sj 22 (iso-2022-7bit iso-2022-7bit-lock iso-2022-8bit-ss2 chinese-iso-8bit iso-2022-jp in-is13194-devanagari) iso-2022-7bit
sj undecided 22 6 undecided
sj 23 (iso-2022-7bit) iso-2022-7bit
sj undecided 23 2 undecided
sj 24 (iso-latin-1 iso-2022-8bit-ss2) iso-latin-1
sj undecided 24 4 iso-latin-1
sj 25 (iso-2022-7bit-lock iso-2022-8bit-ss2) iso-2022-7bit-lock
sj undecided 25 6 undecided
sj 26 (iso-2022-7bit iso-2022-7bit-lock iso-2022-8bit-ss2) iso-2022-7bit
sj undecided 26 4 undecided
sj 27 (iso-2022-7bit-lock iso-2022-8bit-ss2) iso-2022-7bit-lock
sj undecided 27 8 undecided
sj 28 (utf-8 utf-8-auto raw-text) utf-8
sj undecided 28 1 utf-8
sj 29 (utf-8-dos utf-8-auto-dos raw-text-dos) utf-8-dos
sj undecided 29 2 utf-8-dos
sj 30 (japanese-shift-jis raw-text) japanese-shift-jis
sj undecided 30 1 japanese-shift-jis
sj 31 (japanese-shift-jis utf-8 iso-latin-1 emacs-mule chinese-iso-8bit in-is13194-devanagari utf-8-auto iso-2022-8bit-ss2) japanese-shift-jis
sj undecided 31 2 japanese-shift-jis
sj 32 (japanese-shift-jis utf-8 iso-latin-1 emacs-mule chinese-big5 in-is13194-devanagari utf-8-auto utf-8-with-signature iso-2022-8bit-ss2) japanese-shift-jis
sj undecided 32 3 japanese-shift-jis
sj 33 (japanese-shift-jis utf-8 iso-latin-1 emacs-mule chinese-big5 in-is13194-devanagari utf-8-auto utf-8-with-signature iso-2022-8bit-ss2) japanese-shift-jis
sj undecided 33 4 japanese-shift-jis
sj 34 (utf-8 utf-8-auto utf-8-with-signature raw-text) utf-8
sj undecided 34 2 utf-8
sj 35 (japanese-shift-jis iso-latin-1 chinese-big5 chinese-iso-8bit in-is13194-devanagari iso-2022-8bit-ss2) japanese-shift-jis
sj undecided 35 2 japanese-shift-jis
sj 36 (japanese-shift-jis iso-latin-1 emacs-mule chinese-iso-8bit in-is13194-devanagari iso-2022-8bit-ss2) japanese-shift-jis
sj undecided 36 3 japanese-shift-jis
sj 37 (japanese-shift-jis iso-latin-1 emacs-mule chinese-big5 in-is13194-devanagari iso-2022-8bit-ss2) japanese-shift-jis
sj undecided 37 4 japanese-shift-jis
sj 38 (japanese-shift-jis-unix emacs-mule-unix raw-text-unix) japanese-shift-jis-unix
sj undecided 38 2 japanese-shift-jis-unix
sj 39 (japanese-shift-jis raw-text) japanese-shift-jis
sj undecided 39 2 japanese-shift-jis
sj 40 (japanese-shift-jis emacs-mule raw-text) japanese-shift-jis
sj undecided 40 1 japanese-shift-jis
sj 41 (japanese-shift-jis-unix emacs-mule-unix raw-text-unix) japanese-shift-jis-unix
sj undecided 41 4 japanese-shift-jis-unix
sj 42 (japanese-shift-jis iso-latin-1 emacs-mule chinese-big5 chinese-iso-8bit in-is13194-devanagari iso-2022-8bit-ss2) japanese-shift-jis
sj undecided 42 2 japanese-shift-jis
sj 43 (japanese-shift-jis iso-latin-1 emacs-mule chinese-iso-8bit in-is13194-devanagari iso-2022-8bit-ss2) japanese-shift-jis
sj undecided 43 3 japanese-shift-jis
sj 44 (japanese-shift-jis-unix iso-latin-1-unix emacs-mule-unix in-is13194-devanagari-unix iso-2022-8bit-ss2-unix) japanese-shift-jis-unix
sj undecided 44 4 japanese-shift-jis-unix
sj 45 (raw-text) raw-text
sj undecided 45 1 raw-text
sj 46 (raw-text) raw-text
sj undecided 46 1 raw-text
sj 47 (emacs-mule raw-text) emacs-mule
sj undecided 47 1 emacs-mule
sj 48 (iso-latin-1 chinese-big5 in-is13194-devanagari iso-2022-8bit-ss2) iso-latin-1
sj undecided 48 2 iso-latin-1
sj 49 (no-conversion) no-conversion
sj undecided 49 2 utf-16le-with-signature-unix
sj 50 (no-conversion) no-conversion
sj undecided 50 2 utf-16be-with-signature-unix
sj 51 (iso-latin-1 chinese-big5 chinese-iso-8bit in-is13194-devanagari iso-2022-8bit-ss2) iso-latin-1
sj undecided 51 3 iso-latin-1
sj 52 (iso-latin-1 chinese-big5 chinese-iso-8bit in-is13194-devanagari utf-16 utf-16be-with-signature iso-2022-8bit-ss2) iso-latin-1
sj undecided 52 2 iso-latin-1
sj 53 (iso-latin-1 emacs-mule chinese-iso-8bit in-is13194-devanagari iso-2022-8bit-ss2) iso-latin-1
sj undecided 53 1 iso-latin-1
sj 54 (iso-latin-1 emacs-mule in-is13194-devanagari iso-2022-8bit-ss2) iso-latin-1
sj undecided 54 3 iso-latin-1
sj 55 (iso-latin-1 in-is13194-devanagari iso-2022-8bit-ss2) iso-latin-1
sj undecided 55 6 iso-latin-1
sj 56 (japanese-shift-jis iso-latin-1 iso-2022-8bit-ss2) japanese-shift-jis
sj undecided 56 1 japanese-shift-jis
sj 57 (iso-latin-1 iso-2022-8bit-ss2) iso-latin-1
sj undecided 57 1 iso-latin-1
sj 58 (japanese-shift-jis iso-latin-1 chinese-big5 in-is13194-devanagari iso-2022-8bit-ss2) japanese-shift-jis
sj undecided 58 2 japanese-shift-jis
sj 59 (japanese-shift-jis iso-latin-1 in-is13194-devanagari iso-2022-8bit-ss2) japanese-shift-jis
sj undecided 59 3 japanese-shift-jis
sj 60 (japanese-shift-jis iso-latin-1 in-is13194-devanagari iso-2022-8bit-ss2) japanese-shift-jis
sj undecided 60 2 japanese-shift-jis
sj 61 (raw-text) raw-text
sj undecided 61 5 raw-text
sj 62 (utf-8 utf-8-auto raw-text) utf-8
sj undecided 62 2 utf-8
sj 63 (utf-8 utf-8-auto raw-text) utf-8
sj undecided 63 3 utf-8
sj 64 (utf-8 utf-8-auto raw-text) utf-8
sj undecided 64 1 utf-8
sj 65 (japanese-shift-jis raw-text) japanese-shift-jis
sj undecided 65 1 japanese-shift-jis
sj 66 (raw-text) raw-text
sj undecided 66 1 raw-text
sj 67 (japanese-shift-jis emacs-mule raw-text) japanese-shift-jis
sj undecided 67 2 japanese-shift-jis
sj 68 (japanese-shift-jis iso-latin-1 emacs-mule iso-2022-8bit-ss2) japanese-shift-jis
sj undecided 68 2 japanese-shift-jis
sj 69 (raw-text) raw-text
sj undecided 69 3 raw-text
sj 70 (japanese-shift-jis iso-latin-1 chinese-iso-8bit in-is13194-devanagari iso-2022-8bit-ss2) japanese-shift-jis
sj undecided 70 1 japanese-shift-jis
sj 71 (iso-latin-1 emacs-mule chinese-iso-8bit in-is13194-devanagari iso-2022-8bit-ss2) iso-latin-1
sj undecided 71 1 iso-latin-1
sj 72 (utf-8 utf-8-auto japanese-shift-jis) utf-8
sj undecided 72 1 utf-8
sj 73 (utf-8-unix utf-8-auto-unix japanese-shift-jis-unix) utf-8-unix
sj undecided 73 2 utf-8-unix
sj 74 (iso-2022-7bit iso-2022-7bit-lock iso-2022-8bit-ss2 iso-2022-jp) iso-2022-7bit
sj undecided 74 1 iso-2022-7bit
sj 75 (undecided) undecided
sj undecided 75 2 undecided
sj 76 (utf-8 utf-8-auto japanese-shift-jis) utf-8
sj undecided 76 1 utf-8
sj 77 (utf-8-dos utf-8-auto-dos japanese-shift-jis-dos) utf-8-dos
sj undecided 77 4 utf-8-dos
sj 78 (iso-latin-1-unix emacs-mule-unix in-is13194-devanagari-unix iso-2022-8bit-ss2-unix) iso-latin-1-unix
sj undecided 78 2 iso-latin-1-unix
sj 79 (japanese-shift-jis iso-latin-1 chinese-big5 chinese-iso-8bit in-is13194-devanagari iso-2022-8bit-ss2) japanese-shift-jis
sj undecided 79 2 japanese-shift-jis
sj 80 (iso-latin-1 emacs-mule chinese-iso-8bit in-is13194-devanagari iso-2022-8bit-ss2) iso-latin-1
sj undecided 80 1 iso-latin-1
sj 81 (utf-8 utf-8-auto utf-8-with-signature japanese-shift-jis) utf-8
sj undecided 81 2 utf-8
sj 82 (raw-text-unix) raw-text-unix
sj undecided 82 255 raw-text-unix
sj 83 (raw-text) raw-text
sj undecided 83 128 raw-text
sj 84 (iso-latin-1-unix chinese-big5-unix chinese-iso-8bit-unix in-is13194-devanagari-unix iso-2022-8bit-ss2-unix) iso-latin-1-unix
sj undecided 84 40 iso-latin-1-unix
sj 85 (japanese-shift-jis-unix raw-text-unix) japanese-shift-jis-unix
sj undecided 85 21 japanese-shift-jis-unix
sj 86 (iso-2022-7bit-dos iso-2022-7bit-lock-dos iso-2022-8bit-ss2-dos iso-2022-jp-dos) iso-2022-7bit-dos
sj undecided 86 21 iso-2022-7bit-dos
sj 87 (no-conversion) no-conversion
sj undecided 87 21 utf-16be-with-signature-unix
sj 88 (no-conversion) no-conversion
sj undecided 88 42 no-conversion
sj 89 (iso-latin-1-unix emacs-mule-unix chinese-big5-unix chinese-iso-8bit-unix in-is13194-devanagari-unix iso-2022-8bit-ss2-unix) iso-latin-1-unix
sj undecided 89 11 iso-latin-1-unix
sj 90 (japanese-shift-jis-unix iso-latin-1-unix emacs-mule-unix chinese-big5-unix in-is13194-devanagari-unix iso-2022-8bit-ss2-unix) japanese-shift-jis-unix
sj undecided 90 9 japanese-shift-jis-unix
sj 91 (iso-latin-1-unix emacs-mule-unix chinese-big5-unix chinese-iso-8bit-unix in-is13194-devanagari-unix iso-2022-8bit-ss2-unix) iso-latin-1-unix
sj undecided 91 14 iso-latin-1-unix
sj 92 (japanese-shift-jis utf-8 utf-8-auto raw-text) japanese-shift-jis
sj undecided 92 150 japanese-shift-jis
sj 93 (japanese-shift-jis raw-text) japanese-shift-jis
sj undecided 93 151 japanese-shift-jis
(japanese-shift-jis iso-latin-1 chinese-big5 chinese-iso-8bit in-is13194-devanagari iso-2022-8bit-ss2) japanese-shift-jis
cp932 0 (undecided) undecided
cp932 undecided 0 0 undecided
cp932 1 (undecided) undecided
cp932 undecided 1 3 undecided
cp932 2 (undecided-unix) undecided-unix
cp932 undecided 2 3 undecided
cp932 3 (undecided-dos) undecided-dos
cp932 undecided 3 4 undecided-dos
cp932 4 (undecided-mac) undecided-mac
cp932 undecided 4 3 undecided-mac
cp932 5 (undecided-unix) undecided-unix
cp932 undecided 5 8 undecided-unix
cp932 6 (no-conversion) no-conversion
cp932 undecided 6 3 undecided
cp932 7 (no-conversion) no-conversion
cp932 undecided 7 3 no-conversion
cp932 8 (no-conversion) no-conversion
cp932 undecided 8 3 no-conversion
cp932 9 (iso-2022-7bit iso-2022-7bit-lock iso-2022-8bit-ss2 iso-2022-jp) iso-2022-7bit
cp932 undecided 9 8 undecided
cp932 10 (iso-2022-7bit iso-2022-7bit-lock iso-2022-8bit-ss2 iso-2022-jp) iso-2022-7bit
cp932 undecided 10 9 undecided
cp932 11 (iso-2022-8bit-ss2) iso-2022-8bit-ss2
cp932 undecided 11 2 iso-2022-8bit-ss2
cp932 12 (iso-2022-7bit iso-2022-7bit-lock iso-2022-8bit-ss2 iso-2022-jp) iso-2022-7bit
cp932 undecided 12 4 undecided
cp932 13 (iso-2022-7bit) iso-2022-7bit
cp932 undecided 13 2 undecided
cp932 14 (iso-2022-7bit) iso-2022-7bit
cp932 undecided 14 1 undecided
cp932 15 (iso-2022-7bit) iso-2022-7bit
cp932 undecided 15 2 undecided
cp932 16 (iso-2022-7bit) iso-2022-7bit
cp932 undecided 16 3 undecided
cp932 17 (iso-2022-7bit iso-2022-7bit-lock iso-2022-8bit-ss2) iso-2022-7bit
cp932 undecided 17 4 undecided
cp932 18 (iso-2022-8bit-ss2) iso-2022-8bit-ss2
cp932 undecided 18 3 iso-2022-8bit-ss2
cp932 19 (iso-2022-7bit-lock) iso-2022-7bit-lock
cp932 undecided 19 2 undecided
cp932 20 (iso-2022-7bit-lock) iso-2022-7bit-lock
cp932 undecided 20 1 undecided
cp932 21 (iso-2022-7bit-lock) iso-2022-7bit-lock
cp932 undecided 21 2 undecided
cp932 22 (iso-2022-7bit iso-2022-7bit-lock iso-2022-8bit-ss2 chinese-iso-8bit iso-2022-jp in-is13194-devanagari) iso-2022-7bit
cp932 undecided 22 6 undecided
cp932 23 (iso-2022-7bit) iso-2022-7bit
cp932 undecided 23 2 undecided
cp932 24 (iso-2022-8bit-ss2) iso-2022-8bit-ss2
cp932 undecided 24 1 iso-2022-8bit-ss2
cp932 25 (iso-2022-7bit-lock iso-2022-8bit-ss2) iso-2022-7bit-lock
cp932 undecided 25 6 undecided
cp932 26 (iso-2022-7bit iso-2022-7bit-lock iso-2022-8bit-ss2) iso-2022-7bit
cp932 undecided 26 4 undecided
cp932 27 (iso-2022-7bit-lock iso-2022-8bit-ss2) iso-2022-7bit-lock
cp932 undecided 27 8 undecided
cp932 28 (utf-8 utf-8-auto raw-text) utf-8
cp932 undecided 28 1 utf-8
cp932 29 (utf-8-dos utf-8-auto-dos raw-text-dos) utf-8-dos
cp932 undecided 29 2 utf-8-dos
cp932 30 (japanese-cp932 japanese-shift-jis raw-text) japanese-cp932
cp932 undecided 30 1 japanese-cp932
cp932 31 (japanese-cp932 japanese-shift-jis utf-8 emacs-mule chinese-iso-8bit in-is13194-devanagari utf-8-auto iso-2022-8bit-ss2) japanese-cp932
cp932 undecided 31 3 japanese-cp932
cp932 32 (japanese-cp932 japanese-shift-jis utf-8 emacs-mule chinese-big5 in-is13194-devanagari utf-8-auto utf-8-with-signature iso-2022-8bit-ss2) japanese-cp932
cp932 undecided 32 4 japanese-cp932
cp932 33 (japanese-cp932 japanese-shift-jis utf-8 emacs-mule chinese-big5 in-is13194-devanagari utf-8-auto utf-8-with-signature iso-2022-8bit-ss2) japanese-cp932
cp932 undecided 33 5 japanese-cp932
cp932 34 (utf-8 utf-8-auto utf-8-with-signature raw-text) utf-8
cp932 undecided 34 2 utf-8
cp932 35 (japanese-cp932 japanese-shift-jis chinese-big5 chinese-iso-8bit in-is13194-devanagari iso-2022-8bit-ss2) japanese-cp932
cp932 undecided 35 2 japanese-cp932
cp932 36 (japanese-cp932 japanese-shift-jis emacs-mule chinese-iso-8bit in-is13194-devanagari iso-2022-8bit-ss2) japanese-cp932
cp932 undecided 36 3 japanese-cp932
cp932 37 (japanese-cp932 japanese-shift-jis emacs-mule chinese-big5 in-is13194-devanagari iso-2022-8bit-ss2) japanese-cp932
cp932 undecided 37 4 japanese-cp932
cp932 38 (japanese-cp932-unix japanese-shift-jis-unix emacs-mule-unix raw-text-unix) japanese-cp932-unix
cp932 undecided 38 2 japanese-cp932-unix
cp932 39 (japanese-cp932 japanese-shift-jis raw-text) japanese-cp932
cp932 undecided 39 2 japanese-cp932
cp932 40 (japanese-cp932 japanese-shift-jis emacs-mule raw-text) japanese-cp932
cp932 undecided 40 1 japanese-cp932
cp932 41 (japanese-cp932-unix japanese-shift-jis-unix emacs-mule-unix raw-text-unix) japanese-cp932-unix
cp932 undecided 41 4 japanese-cp932-unix
cp932 42 (japanese-cp932 japanese-shift-jis emacs-mule chinese-big5 chinese-iso-8bit in-is13194-devanagari iso-2022-8bit-ss2) japanese-cp932
cp932 undecided 42 2 japanese-cp932
cp932 43 (japanese-cp932 japanese-shift-jis emacs-mule chinese-iso-8bit in-is13194-devanagari iso-2022-8bit-ss2) japanese-cp932
cp932 undecided 43 3 japanese-cp932
cp932 44 (japanese-cp932-unix japanese-shift-jis-unix emacs-mule-unix in-is13194-devanagari-unix iso-2022-8bit-ss2-unix) japanese-cp932-unix
cp932 undecided 44 4 japanese-cp932-unix
cp932 45 (raw-text) raw-text
cp932 undecided 45 1 raw-text
cp932 46 (raw-text) raw-text
cp932 undecided 46 1 raw-text
cp932 47 (emacs-mule raw-text) emacs-mule
cp932 undecided 47 1 emacs-mule
cp932 48 (japanese-cp932 chinese-big5 in-is13194-devanagari iso-2022-8bit-ss2) japanese-cp932
cp932 undecided 48 1 japanese-cp932
cp932 49 (no-conversion) no-conversion
cp932 undecided 49 2 utf-16le-with-signature-unix
cp932 50 (no-conversion) no-conversion
cp932 undecided 50 2 utf-16be-with-signature-unix
cp932 51 (chinese-big5 chinese-iso-8bit in-is13194-devanagari iso-2022-8bit-ss2) chinese-big5
cp932 undecided 51 2 chinese-big5
cp932 52 (chinese-big5 chinese-iso-8bit in-is13194-devanagari utf-16 utf-16be-with-signature iso-2022-8bit-ss2) chinese-big5
cp932 undecided 52 2 chinese-big5
cp932 53 (emacs-mule chinese-iso-8bit in-is13194-devanagari iso-2022-8bit-ss2) emacs-mule
cp932 undecided 53 1 emacs-mule
cp932 54 (emacs-mule in-is13194-devanagari iso-2022-8bit-ss2) emacs-mule
cp932 undecided 54 3 emacs-mule
cp932 55 (in-is13194-devanagari iso-2022-8bit-ss2) in-is13194-devanagari
cp932 undecided 55 6 in-is13194-devanagari
cp932 56 (japanese-cp932 japanese-shift-jis iso-2022-8bit-ss2) japanese-cp932
cp932 undecided 56 1 japanese-cp932
cp932 57 (iso-2022-8bit-ss2) iso-2022-8bit-ss2
cp932 undecided 57 1 iso-2022-8bit-ss2
cp932 58 (japanese-cp932 japanese-shift-jis chinese-big5 in-is13194-devanagari iso-2022-8bit-ss2) japanese-cp932
cp932 undecided 58 2 japanese-cp932
cp932 59 (japanese-cp932 japanese-shift-jis in-is13194-devanagari iso-2022-8bit-ss2) japanese-cp932
cp932 undecided 59 3 japanese-cp932
cp932 60 (japanese-cp932 japanese-shift-jis in-is13194-devanagari iso-2022-8bit-ss2) japanese-cp932
cp932 undecided 60 2 japanese-cp932
cp932 61 (raw-text) raw-text
cp932 undecided 61 5 raw-text
cp932 62 (utf-8 utf-8-auto raw-text) utf-8
cp932 undecided 62 2 utf-8
cp932 63 (utf-8 utf-8-auto raw-text) utf-8
cp932 undecided 63 3 utf-8
cp932 64 (utf-8 utf-8-auto raw-text) utf-8
cp932 undecided 64 1 utf-8
cp932 65 (japanese-cp932 japanese-shift-jis raw-text) japanese-cp932
cp932 undecided 65 1 japanese-cp932
cp932 66 (raw-text) raw-text
cp932 undecided 66 1 raw-text
cp932 67 (japanese-cp932 japanese-shift-jis emacs-mule raw-text) japanese-cp932
cp932 undecided 67 3 japanese-cp932
cp932 68 (japanese-cp932 japanese-shift-jis emacs-mule iso-2022-8bit-ss2) japanese-cp932
cp932 undecided 68 2 japanese-cp932
cp932 69 (raw-text) raw-text
cp932 undecided 69 3 raw-text
cp932 70 (japanese-shift-jis chinese-iso-8bit in-is13194-devanagari iso-2022-8bit-ss2) japanese-shift-jis
cp932 undecided 70 1 japanese-shift-jis
cp932 71 (emacs-mule chinese-iso-8bit in-is13194-devanagari iso-2022-8bit-ss2) emacs-mule
cp932 undecided 71 1 emacs-mule
cp932 72 (utf-8 utf-8-auto japanese-cp932) utf-8
cp932 undecided 72 1 utf-8
cp932 73 (utf-8-unix utf-8-auto-unix japanese-cp932-unix) utf-8-unix
cp932 undecided 73 2 utf-8-unix
cp932 74 (iso-2022-7bit iso-2022-7bit-lock iso-2022-8bit-ss2 iso-2022-jp) iso-2022-7bit
cp932 undecided 74 1 iso-2022-7bit
cp932 75 (undecided) undecided
cp932 undecided 75 2 undecided
cp932 76 (utf-8 utf-8-auto japanese-cp932) utf-8
cp932 undecided 76 1 utf-8
cp932 77 (utf-8-dos utf-8-auto-dos japanese-cp932-dos) utf-8-dos
cp932 undecided 77 4 utf-8-dos
cp932 78 (emacs-mule-unix in-is13194-devanagari-unix iso-2022-8bit-ss2-unix) emacs-mule-unix
cp932 undecided 78 2 emacs-mule-unix
cp932 79 (japanese-cp932 japanese-shift-jis chinese-big5 chinese-iso-8bit in-is13194-devanagari iso-2022-8bit-ss2) japanese-cp932
cp932 undecided 79 2 japanese-cp932
cp932 80 (emacs-mule chinese-iso-8bit in-is13194-devanagari iso-2022-8bit-ss2) emacs-mule
cp932 undecided 80 1 emacs-mule
cp932 81 (utf-8 utf-8-auto utf-8-with-signature japanese-cp932) utf-8
cp932 undecided 81 2 utf-8
cp932 82 (raw-text-unix) raw-text-unix
cp932 undecided 82 255 raw-text-unix
cp932 83 (raw-text) raw-text
cp932 undecided 83 128 raw-text
cp932 84 (chinese-big5-unix chinese-iso-8bit-unix in-is13194-devanagari-unix iso-2022-8bit-ss2-unix) chinese-big5-unix
cp932 undecided 84 21 chinese-big5-unix
cp932 85 (japanese-cp932-unix japanese-shift-jis-unix raw-text-unix) japanese-cp932-unix
cp932 undecided 85 21 japanese-cp932-unix
cp932 86 (iso-2022-7bit-dos iso-2022-7bit-lock-dos iso-2022-8bit-ss2-dos iso-2022-jp-dos) iso-2022-7bit-dos
cp932 undecided 86 21 iso-2022-7bit-dos
cp932 87 (no-conversion) no-conversion
cp932 undecided 87 21 utf-16be-with-signature-unix
cp932 88 (no-conversion) no-conversion
cp932 undecided 88 42 no-conversion
cp932 89 (japanese-cp932-unix emacs-mule-unix chinese-big5-unix chinese-iso-8bit-unix in-is13194-devanagari-unix iso-2022-8bit-ss2-unix) japanese-cp932-unix
cp932 undecided 89 9 japanese-cp932-unix
cp932 90 (japanese-cp932-unix japanese-shift-jis-unix emacs-mule-unix chinese-big5-unix in-is13194-devanagari-unix iso-2022-8bit-ss2-unix) japanese-cp932-unix
cp932 undecided 90 9 japanese-cp932-unix
cp932 91 (emacs-mule-unix chinese-big5-unix chinese-iso-8bit-unix in-is13194-devanagari-unix iso-2022-8bit-ss2-unix) emacs-mule-unix
cp932 undecided 91 14 emacs-mule-unix
cp932 92 (japanese-cp932 japanese-shift-jis utf-8 utf-8-auto raw-text) japanese-cp932
cp932 undecided 92 150 japanese-cp932
cp932 93 (japanese-cp932 japanese-shift-jis raw-text) japanese-cp932
cp932 undecided 93 151 japanese-cp932
(japanese-cp932 japanese-shift-jis chinese-big5 chinese-iso-8bit in-is13194-devanagari iso-2022-8bit-ss2) japanese-cp932
sj2004 0 (undecided) undecided
sj2004 undecided 0 0 undecided
sj2004 1 (undecided) undecided
sj2004 undecided 1 3 undecided
sj2004 2 (undecided-unix) undecided-unix
sj2004 undecided 2 3 undecided
sj2004 3 (undecided-dos) undecided-dos
sj2004 undecided 3 4 undecided-dos
sj2004 4 (undecided-mac) undecided-mac
sj2004 undecided 4 3 undecided-mac
sj2004 5 (undecided-unix) undecided-unix
sj2004 undecided 5 8 undecided-unix
sj2004 6 (no-conversion) no-conversion
sj2004 undecided 6 3 undecided
sj2004 7 (no-conversion) no-conversion
sj2004 undecided 7 3 no-conversion
sj2004 8 (no-conversion) no-conversion
sj2004 undecided 8 3 no-conversion
sj2004 9 (iso-2022-7bit iso-2022-7bit-lock iso-2022-8bit-ss2 iso-2022-jp) iso-2022-7bit
sj2004 undecided 9 8 undecided
sj2004 10 (iso-2022-7bit iso-2022-7bit-lock iso-2022-8bit-ss2 iso-2022-jp) iso-2022-7bit
sj2004 undecided 10 9 undecided
sj2004 11 (iso-2022-8bit-ss2) iso-2022-8bit-ss2
sj2004 undecided 11 2 iso-2022-8bit-ss2
sj2004 12 (iso-2022-7bit iso-2022-7bit-lock iso-2022-8bit-ss2 iso-2022-jp) iso-2022-7bit
sj2004 undecided 12 4 undecided
sj2004 13 (iso-2022-7bit) iso-2022-7bit
sj2004 undecided 13 2 undecided
sj2004 14 (iso-2022-7bit) iso-2022-7bit
sj2004 undecided 14 1 undecided
sj2004 15 (iso-2022-7bit) iso-2022-7bit
sj2004 undecided 15 2 undecided
sj2004 16 (iso-2022-7bit) iso-2022-7bit
sj2004 undecided 16 3 undecided
sj2004 17 (iso-2022-7bit iso-2022-7bit-lock iso-2022-8bit-ss2) iso-2022-7bit
sj2004 undecided 17 4 undecided
sj2004 18 (iso-2022-8bit-ss2) iso-2022-8bit-ss2
sj2004 undecided 18 3 iso-2022-8bit-ss2
sj2004 19 (iso-2022-7bit-lock) iso-2022-7bit-lock
sj2004 undecided 19 2 undecided
sj2004 20 (iso-2022-7bit-lock) iso-2022-7bit-lock
sj2004 undecided 20 1 undecided
sj2004 21 (iso-2022-7bit-lock) iso-2022-7bit-lock
sj2004 undecided 21 2 undecided
sj2004 22 (iso-2022-7bit iso-2022-7bit-lock iso-2022-8bit-ss2 chinese-iso-8bit iso-2022-jp in-is13194-devanagari) iso-2022-7bit
sj2004 undecided 22 6 undecided
sj2004 23 (iso-2022-7bit) iso-2022-7bit
sj2004 undecided 23 2 undecided
sj2004 24 (iso-2022-8bit-ss2) iso-2022-8bit-ss2
sj2004 undecided 24 1 iso-2022-8bit-ss2
sj2004 25 (iso-2022-7bit-lock iso-2022-8bit-ss2) iso-2022-7bit-lock
sj2004 undecided 25 6 undecided
sj2004 26 (iso-2022-7bit iso-2022-7bit-lock iso-2022-8bit-ss2) iso-2022-7bit
sj2004 undecided 26 4 undecided
sj2004 27 (iso-2022-7bit-lock iso-2022-8bit-ss2) iso-2022-7bit-lock
sj2004 undecided 27 8 undecided
sj2004 28 (utf-8 utf-8-auto raw-text) utf-8
sj2004 undecided 28 1 utf-8
sj2004 29 (utf-8-dos utf-8-auto-dos raw-text-dos) utf-8-dos
sj2004 undecided 29 2 utf-8-dos
sj2004 30 (japanese-shift-jis-2004 japanese-cp932 raw-text) japanese-shift-jis-2004
sj2004 undecided 30 1 japanese-shift-jis-2004
sj2004 31 (japanese-shift-jis-2004 japanese-cp932 utf-8 emacs-mule chinese-iso-8bit in-is13194-devanagari utf-8-auto iso-2022-8bit-ss2) japanese-shift-jis-2004
sj2004 undecided 31 2 japanese-shift-jis-2004
sj2004 32 (japanese-shift-jis-2004 japanese-cp932 utf-8 emacs-mule chinese-big5 in-is13194-devanagari utf-8-auto utf-8-with-signature iso-2022-8bit-ss2) japanese-shift-jis-2004
sj2004 undecided 32 3 japanese-shift-jis-2004
sj2004 33 (japanese-shift-jis-2004 japanese-cp932 utf-8 emacs-mule chinese-big5 in-is13194-devanagari utf-8-auto utf-8-with-signature iso-2022-8bit-ss2) japanese-shift-jis-2004
sj2004 undecided 33 4 japanese-shift-jis-2004
sj2004 34 (utf-8 utf-8-auto utf-8-with-signature raw-text) utf-8
sj2004 undecided 34 2 utf-8
sj2004 35 (japanese-shift-jis-2004 japanese-cp932 chinese-big5 chinese-iso-8bit in-is13194-devanagari iso-2022-8bit-ss2) japanese-shift-jis-2004
sj2004 undecided 35 2 japanese-shift-jis-2004
sj2004 36 (japanese-shift-jis-2004 japanese-cp932 emacs-mule chinese-iso-8bit in-is13194-devanagari iso-2022-8bit-ss2) japanese-shift-jis-2004
sj2004 undecided 36 3 japanese-shift-jis-2004
sj2004 37 (japanese-shift-jis-2004 japanese-cp932 emacs-mule chinese-big5 in-is13194-devanagari iso-2022-8bit-ss2) japanese-shift-jis-2004
sj2004 undecided 37 4 japanese-shift-jis-2004
sj2004 38 (japanese-shift-jis-2004-unix japanese-cp932-unix emacs-mule-unix raw-text-unix) japanese-shift-jis-2004-unix
sj2004 undecided 38 2 japanese-shift-jis-2004-unix
sj2004 39 (japanese-shift-jis-2004 japanese-cp932 raw-text) japanese-shift-jis-2004
sj2004 undecided 39 2 japanese-shift-jis-2004
sj2004 40 (japanese-shift-jis-2004 japanese-cp932 emacs-mule raw-text) japanese-shift-jis-2004
sj2004 undecided 40 1 japanese-shift-jis-2004
sj2004 41 (japanese-shift-jis-2004-unix japanese-cp932-unix emacs-mule-unix raw-text-unix) japanese-shift-jis-2004-unix
sj2004 undecided 41 4 japanese-shift-jis-2004-unix
sj2004 42 (japanese-shift-jis-2004 japanese-cp932 emacs-mule chinese-big5 chinese-iso-8bit in-is13194-devanagari iso-2022-8bit-ss2) japanese-shift-jis-2004
sj2004 undecided 42 2 japanese-shift-jis-2004
sj2004 43 (japanese-shift-jis-2004 japanese-cp932 emacs-mule chinese-iso-8bit in-is13194-devanagari iso-2022-8bit-ss2) japanese-shift-jis-2004
sj2004 undecided 43 3 japanese-shift-jis-2004
sj2004 44 (japanese-shift-jis-2004-unix japanese-cp932-unix emacs-mule-unix in-is13194-devanagari-unix iso-2022-8bit-ss2-unix) japanese-shift-jis-2004-unix
sj2004 undecided 44 4 japanese-shift-jis-2004-unix
sj2004 45 (raw-text) raw-text
sj2004 undecided 45 1 raw-text
sj2004 46 (raw-text) raw-text
sj2004 undecided 46 1 raw-text
sj2004 47 (emacs-mule raw-text) emacs-mule
sj2004 undecided 47 1 emacs-mule
sj2004 48 (japanese-cp932 chinese-big5 in-is13194-devanagari iso-2022-8bit-ss2) japanese-cp932
sj2004 undecided 48 1 japanese-shift-jis-2004
sj2004 49 (no-conversion) no-conversion
sj2004 undecided 49 2 utf-16le-with-signature-unix
sj2004 50 (no-conversion) no-conversion
sj2004 undecided 50 2 utf-16be-with-signature-unix
sj2004 51 (chinese-big5 chinese-iso-8bit in-is13194-devanagari iso-2022-8bit-ss2) chinese-big5
sj2004 undecided 51 2 chinese-big5
sj2004 52 (chinese-big5 chinese-iso-8bit in-is13194-devanagari utf-16 utf-16be-with-signature iso-2022-8bit-ss2) chinese-big5
sj2004 undecided 52 2 chinese-big5
sj2004 53 (emacs-mule chinese-iso-8bit in-is13194-devanagari iso-2022-8bit-ss2) emacs-mule
sj2004 undecided 53 1 emacs-mule
sj2004 54 (emacs-mule in-is13194-devanagari iso-2022-8bit-ss2) emacs-mule
sj2004 undecided 54 3 emacs-mule
sj2004 55 (in-is13194-devanagari iso-2022-8bit-ss2) in-is13194-devanagari
sj2004 undecided 55 6 in-is13194-devanagari
sj2004 56 (japanese-shift-jis-2004 japanese-cp932 iso-2022-8bit-ss2) japanese-shift-jis-2004
sj2004 undecided 56 1 japanese-shift-jis-2004
sj2004 57 (iso-2022-8bit-ss2) iso-2022-8bit-ss2
sj2004 undecided 57 1 iso-2022-8bit-ss2
sj2004 58 (japanese-shift-jis-2004 japanese-cp932 chinese-big5 in-is13194-devanagari iso-2022-8bit-ss2) japanese-shift-jis-2004
sj2004 undecided 58 2 japanese-shift-jis-2004
sj2004 59 (japanese-shift-jis-2004 japanese-cp932 in-is13194-devanagari iso-2022-8bit-ss2) japanese-shift-jis-2004
sj2004 undecided 59 3 japanese-shift-jis-2004
sj2004 60 (japanese-shift-jis-2004 japanese-cp932 in-is13194-devanagari iso-2022-8bit-ss2) japanese-shift-jis-2004
sj2004 undecided 60 2 japanese-shift-jis-2004
sj2004 61 (raw-text) raw-text
sj2004 undecided 61 5 raw-text
sj2004 62 (utf-8 utf-8-auto raw-text) utf-8
sj2004 undecided 62 2 utf-8
sj2004 63 (utf-8 utf-8-auto raw-text) utf-8
sj2004 undecided 63 3 utf-8
sj2004 64 (utf-8 utf-8-auto raw-text) utf-8
sj2004 undecided 64 1 utf-8
sj2004 65 (japanese-shift-jis-2004 japanese-cp932 raw-text) japanese-shift-jis-2004
sj2004 undecided 65 1 japanese-shift-jis-2004
sj2004 66 (raw-text) raw-text
sj2004 undecided 66 1 raw-text
sj2004 67 (japanese-shift-jis-2004 japanese-cp932 emacs-mule raw-text) japanese-shift-jis-2004
sj2004 undecided 67 2 japanese-shift-jis-2004
sj2004 68 (japanese-shift-jis-2004 japanese-cp932 emacs-mule iso-2022-8bit-ss2) japanese-shift-jis-2004
sj2004 undecided 68 2 japanese-shift-jis-2004
sj2004 69 (raw-text) raw-text
sj2004 undecided 69 3 raw-text
sj2004 70 (japanese-shift-jis-2004 chinese-iso-8bit in-is13194-devanagari iso-2022-8bit-ss2) japanese-shift-jis-2004
sj2004 undecided 70 1 japanese-shift-jis-2004
sj2004 71 (emacs-mule chinese-iso-8bit in-is13194-devanagari iso-2022-8bit-ss2) emacs-mule
sj2004 undecided 71 1 emacs-mule
sj2004 72 (utf-8 utf-8-auto japanese-shift-jis-2004) utf-8
sj2004 undecided 72 1 utf-8
sj2004 73 (utf-8-unix utf-8-auto-unix japanese-shift-jis-2004-unix) utf-8-unix
sj2004 undecided 73 2 utf-8-unix
sj2004 74 (iso-2022-7bit iso-2022-7bit-lock iso-2022-8bit-ss2 iso-2022-jp) iso-2022-7bit
sj2004 undecided 74 1 iso-2022-7bit
sj2004 75 (undecided) undecided
sj2004 undecided 75 2 undecided
sj2004 76 (utf-8 utf-8-auto japanese-shift-jis-2004) utf-8
sj2004 undecided 76 1 utf-8
sj2004 77 (utf-8-dos utf-8-auto-dos japanese-shift-jis-2004-dos) utf-8-dos
sj2004 undecided 77 4 utf-8-dos
sj2004 78 (emacs-mule-unix in-is13194-devanagari-unix iso-2022-8bit-ss2-unix) emacs-mule-unix
sj2004 undecided 78 2 emacs-mule-unix
sj2004 79 (japanese-shift-jis-2004 japanese-cp932 chinese-big5 chinese-iso-8bit in-is13194-devanagari iso-2022-8bit-ss2) japanese-shift-jis-2004
sj2004 undecided 79 2 japanese-shift-jis-2004
sj2004 80 (emacs-mule chinese-iso-8bit in-is13194-devanagari iso-2022-8bit-ss2) emacs-mule
sj2004 undecided 80 1 emacs-mule
sj2004 81 (utf-8 utf-8-auto utf-8-with-signature japanese-shift-jis-2004) utf-8
sj2004 undecided 81 2 utf-8
sj2004 82 (raw-text-unix) raw-text-unix
sj2004 undecided 82 255 raw-text-unix
sj2004 83 (raw-text) raw-text
sj2004 undecided 83 128 raw-text
sj2004 84 (chinese-big5-unix chinese-iso-8bit-unix in-is13194-devanagari-unix iso-2022-8bit-ss2-unix) chinese-big5-unix
sj2004 undecided 84 21 chinese-big5-unix
sj2004 85 (japanese-shift-jis-2004-unix japanese-cp932-unix raw-text-unix) japanese-shift-jis-2004-unix
sj2004 undecided 85 21 japanese-shift-jis-2004-unix
sj2004 86 (iso-2022-7bit-dos iso-2022-7bit-lock-dos iso-2022-8bit-ss2-dos iso-2022-jp-dos) iso-2022-7bit-dos
sj2004 undecided 86 21 iso-2022-7bit-dos
sj2004 87 (no-conversion) no-conversion
sj2004 undecided 87 21 utf-16be-with-signature-unix
sj2004 88 (no-conversion) no-conversion
sj2004 undecided 88 42 no-conversion
sj2004 89 (japanese-cp932-unix emacs-mule-unix chinese-big5-unix chinese-iso-8bit-unix in-is13194-devanagari-unix iso-2022-8bit-ss2-unix) japanese-cp932-unix
sj2004 undecided 89 9 japanese-shift-jis-2004-unix
sj2004 90 (japanese-shift-jis-2004-unix japanese-cp932-unix emacs-mule-unix chinese-big5-unix in-is13194-devanagari-unix iso-2022-8bit-ss2-unix) japanese-shift-jis-2004-unix
sj2004 undecided 90 9 japanese-shift-jis-2004-unix
sj2004 91 (emacs-mule-unix chinese-big5-unix chinese-iso-8bit-unix in-is13194-devanagari-unix iso-2022-8bit-ss2-unix) emacs-mule-unix
sj2004 undecided 91 14 emacs-mule-unix
sj2004 92 (japanese-shift-jis-2004 japanese-cp932 utf-8 utf-8-auto raw-text) japanese-shift-jis-2004
sj2004 undecided 92 150 japanese-shift-jis-2004
sj2004 93 (japanese-shift-jis-2004 japanese-cp932 raw-text) japanese-shift-jis-2004
sj2004 undecided 93 151 japanese-shift-jis-2004
(japanese-shift-jis-2004 japanese-cp932 chinese-big5 chinese-iso-8bit in-is13194-devanagari iso-2022-8bit-ss2) japanese-shift-jis-2004
(iso-2022-jp japanese-iso-8bit japanese-shift-jis-2004 japanese-cp932 utf-8 iso-2022-7bit iso-2022-7bit-lock iso-2022-8bit-ss2 emacs-mule raw-text chinese-big5 in-is13194-devanagari utf-8-auto utf-8-with-signature utf-16 utf-16be-with-signature utf-16le-with-signature utf-16be utf-16le undecided)
prio 0 (undecided) undecided
prio undecided 0 0 undecided
prio 1 (undecided) undecided
prio undecided 1 3 undecided
prio 2 (undecided-unix) undecided-unix
prio undecided 2 3 undecided
prio 3 (undecided-dos) undecided-dos
prio undecided 3 4 undecided-dos
prio 4 (undecided-mac) undecided-mac
prio undecided 4 3 undecided-mac
prio 5 (undecided-unix) undecided-unix
prio undecided 5 8 undecided-unix
prio 6 (no-conversion) no-conversion
prio undecided 6 3 undecided
prio 7 (no-conversion) no-conversion
prio undecided 7 3 no-conversion
prio 8 (no-conversion) no-conversion
prio undecided 8 3 no-conversion
prio 9 (iso-2022-jp iso-2022-7bit iso-2022-7bit-lock iso-2022-8bit-ss2) iso-2022-jp
prio undecided 9 8 undecided
prio 10 (iso-2022-jp iso-2022-7bit iso-2022-7bit-lock iso-2022-8bit-ss2) iso-2022-jp
prio undecided 10 9 undecided
prio 11 (iso-2022-8bit-ss2) iso-2022-8bit-ss2
prio undecided 11 2 iso-2022-8bit-ss2
prio 12 (iso-2022-jp iso-2022-7bit iso-2022-7bit-lock iso-2022-8bit-ss2) iso-2022-jp
prio undecided 12 4 undecided
prio 13 (iso-2022-jp) iso-2022-jp
prio undecided 13 2 undecided
prio 14 (iso-2022-jp) iso-2022-jp
prio undecided 14 1 undecided
prio 15 (iso-2022-jp) iso-2022-jp
prio undecided 15 2 undecided
prio 16 (iso-2022-jp) iso-2022-jp
prio undecided 16 3 undecided
prio 17 (iso-2022-7bit iso-2022-7bit-lock iso-2022-8bit-ss2) iso-2022-7bit
prio undecided 17 4 undecided
prio 18 (iso-2022-8bit-ss2) iso-2022-8bit-ss2
prio undecided 18 3 iso-2022-8bit-ss2
prio 19 (iso-2022-7bit-lock) iso-2022-7bit-lock
prio undecided 19 2 undecided
prio 20 (iso-2022-7bit-lock) iso-2022-7bit-lock
prio undecided 20 1 undecided
prio 21 (iso-2022-7bit-lock) iso-2022-7bit-lock
prio undecided 21 2 undecided
prio 22 (iso-2022-jp euc-jp iso-2022-7bit iso-2022-7bit-lock iso-2022-8bit-ss2 in-is13194-devanagari) iso-2022-jp
prio undecided 22 6 undecided
prio 23 (iso-2022-jp) iso-2022-jp
prio undecided 23 2 undecided
prio 24 (iso-2022-8bit-ss2) iso-2022-8bit-ss2
prio undecided 24 1 iso-2022-8bit-ss2
prio 25 (iso-2022-7bit-lock iso-2022-8bit-ss2) iso-2022-7bit-lock
prio undecided 25 6 undecided
prio 26 (iso-2022-7bit iso-2022-7bit-lock iso-2022-8bit-ss2) iso-2022-7bit
prio undecided 26 4 undecided
prio 27 (iso-2022-7bit-lock iso-2022-8bit-ss2) iso-2022-7bit-lock
prio undecided 27 8 undecided
prio 28 (utf-8 utf-8-auto raw-text) utf-8
prio undecided 28 1 utf-8
prio 29 (utf-8-dos utf-8-auto-dos raw-text-dos) utf-8-dos
prio undecided 29 2 utf-8-dos
prio 30 (japanese-shift-jis-2004 japanese-cp932 raw-text) japanese-shift-jis-2004
prio undecided 30 1 japanese-shift-jis-2004
prio 31 (euc-jp japanese-shift-jis-2004 japanese-cp932 utf-8 emacs-mule in-is13194-devanagari utf-8-auto iso-2022-8bit-ss2) euc-jp
prio undecided 31 2 euc-jp
prio 32 (japanese-shift-jis-2004 japanese-cp932 utf-8 emacs-mule chinese-big5 in-is13194-devanagari utf-8-auto utf-8-with-signature iso-2022-8bit-ss2) japanese-shift-jis-2004
prio undecided 32 3 japanese-shift-jis-2004
prio 33 (japanese-shift-jis-2004 japanese-cp932 utf-8 emacs-mule chinese-big5 in-is13194-devanagari utf-8-auto utf-8-with-signature iso-2022-8bit-ss2) japanese-shift-jis-2004
prio undecided 33 4 japanese-shift-jis-2004
prio 34 (utf-8 utf-8-auto utf-8-with-signature raw-text) utf-8
prio undecided 34 2 utf-8
prio 35 (euc-jp japanese-shift-jis-2004 japanese-cp932 chinese-big5 in-is13194-devanagari iso-2022-8bit-ss2) euc-jp
prio undecided 35 1 euc-jp
prio 36 (euc-jp japanese-shift-jis-2004 japanese-cp932 emacs-mule in-is13194-devanagari iso-2022-8bit-ss2) euc-jp
prio undecided 36 2 euc-jp
prio 37 (japanese-shift-jis-2004 japanese-cp932 emacs-mule chinese-big5 in-is13194-devanagari iso-2022-8bit-ss2) japanese-shift-jis-2004
prio undecided 37 4 japanese-shift-jis-2004
prio 38 (japanese-iso-8bit-unix japanese-shift-jis-2004-unix japanese-cp932-unix emacs-mule-unix in-is13194-devanagari-unix iso-2022-8bit-ss2-unix) japanese-iso-8bit-unix
prio undecided 38 2 japanese-iso-8bit-unix
prio 39 (euc-jp japanese-shift-jis-2004 japanese-cp932 in-is13194-devanagari iso-2022-8bit-ss2) euc-jp
prio undecided 39 1 euc-jp
prio 40 (japanese-shift-jis-2004 japanese-cp932 emacs-mule raw-text) japanese-shift-jis-2004
prio undecided 40 1 japanese-shift-jis-2004
prio 41 (japanese-shift-jis-2004-unix japanese-cp932-unix emacs-mule-unix raw-text-unix) japanese-shift-jis-2004-unix
prio undecided 41 4 japanese-shift-jis-2004-unix
prio 42 (euc-jp japanese-shift-jis-2004 japanese-cp932 emacs-mule chinese-big5 in-is13194-devanagari iso-2022-8bit-ss2) euc-jp
prio undecided 42 1 euc-jp
prio 43 (euc-jp japanese-shift-jis-2004 japanese-cp932 emacs-mule in-is13194-devanagari iso-2022-8bit-ss2) euc-jp
prio undecided 43 2 euc-jp
prio 44 (japanese-shift-jis-2004-unix japanese-cp932-unix emacs-mule-unix in-is13194-devanagari-unix iso-2022-8bit-ss2-unix) japanese-shift-jis-2004-unix
prio undecided 44 4 japanese-shift-jis-2004-unix
prio 45 (raw-text) raw-text
prio undecided 45 1 raw-text
prio 46 (raw-text) raw-text
prio undecided 46 1 raw-text
prio 47 (emacs-mule raw-text) emacs-mule
prio undecided 47 1 emacs-mule
prio 48 (japanese-cp932 chinese-big5 in-is13194-devanagari iso-2022-8bit-ss2) japanese-cp932
prio undecided 48 1 japanese-shift-jis-2004
prio 49 (no-conversion) no-conversion
prio undecided 49 2 utf-16le-with-signature-unix
prio 50 (no-conversion) no-conversion
prio undecided 50 2 utf-16be-with-signature-unix
prio 51 (euc-jp chinese-big5 in-is13194-devanagari iso-2022-8bit-ss2) euc-jp
prio undecided 51 3 euc-jp
prio 52 (euc-jp chinese-big5 in-is13194-devanagari utf-16 utf-16be-with-signature iso-2022-8bit-ss2) euc-jp
prio undecided 52 2 euc-jp
prio 53 (euc-jp emacs-mule in-is13194-devanagari iso-2022-8bit-ss2) euc-jp
prio undecided 53 1 euc-jp
prio 54 (emacs-mule in-is13194-devanagari iso-2022-8bit-ss2) emacs-mule
prio undecided 54 3 emacs-mule
prio 55 (in-is13194-devanagari iso-2022-8bit-ss2) in-is13194-devanagari
prio undecided 55 6 in-is13194-devanagari
prio 56 (japanese-shift-jis-2004 japanese-cp932 iso-2022-8bit-ss2) japanese-shift-jis-2004
prio undecided 56 1 japanese-shift-jis-2004
prio 57 (iso-2022-8bit-ss2) iso-2022-8bit-ss2
prio undecided 57 1 iso-2022-8bit-ss2
prio 58 (japanese-shift-jis-2004 japanese-cp932 chinese-big5 in-is13194-devanagari iso-2022-8bit-ss2) japanese-shift-jis-2004
prio undecided 58 2 japanese-shift-jis-2004
prio 59 (japanese-shift-jis-2004 japanese-cp932 in-is13194-devanagari iso-2022-8bit-ss2) japanese-shift-jis-2004
prio undecided 59 3 japanese-shift-jis-2004
prio 60 (japanese-shift-jis-2004 japanese-cp932 in-is13194-devanagari iso-2022-8bit-ss2) japanese-shift-jis-2004
prio undecided 60 2 japanese-shift-jis-2004
prio 61 (raw-text) raw-text
prio undecided 61 5 raw-text
prio 62 (utf-8 utf-8-auto raw-text) utf-8
prio undecided 62 2 utf-8
prio 63 (utf-8 utf-8-auto raw-text) utf-8
prio undecided 63 3 utf-8
prio 64 (utf-8 utf-8-auto raw-text) utf-8
prio undecided 64 1 utf-8
prio 65 (japanese-shift-jis-2004 japanese-cp932 raw-text) japanese-shift-jis-2004
prio undecided 65 1 japanese-shift-jis-2004
prio 66 (raw-text) raw-text
prio undecided 66 1 raw-text
prio 67 (japanese-shift-jis-2004 japanese-cp932 emacs-mule raw-text) japanese-shift-jis-2004
prio undecided 67 2 japanese-shift-jis-2004
prio 68 (japanese-shift-jis-2004 japanese-cp932 emacs-mule iso-2022-8bit-ss2) japanese-shift-jis-2004
prio undecided 68 2 japanese-shift-jis-2004
prio 69 (raw-text) raw-text
prio undecided 69 3 raw-text
prio 70 (euc-jp japanese-shift-jis-2004 in-is13194-devanagari iso-2022-8bit-ss2) euc-jp
prio undecided 70 1 euc-jp
prio 71 (euc-jp emacs-mule in-is13194-devanagari iso-2022-8bit-ss2) euc-jp
prio undecided 71 1 euc-jp
prio 72 (utf-8 utf-8-auto iso-2022-jp) utf-8
prio undecided 72 1 utf-8
prio 73 (utf-8-unix utf-8-auto-unix iso-2022-jp-unix) utf-8-unix
prio undecided 73 2 utf-8-unix
prio 74 (iso-2022-jp iso-2022-7bit iso-2022-7bit-lock iso-2022-8bit-ss2) iso-2022-jp
prio undecided 74 1 iso-2022-jp
prio 75 (undecided) undecided
prio undecided 75 2 undecided
prio 76 (utf-8 utf-8-auto iso-2022-jp) utf-8
prio undecided 76 1 utf-8
prio 77 (utf-8-dos utf-8-auto-dos iso-2022-jp-dos) utf-8-dos
prio undecided 77 4 utf-8-dos
prio 78 (emacs-mule-unix in-is13194-devanagari-unix iso-2022-8bit-ss2-unix) emacs-mule-unix
prio undecided 78 2 emacs-mule-unix
prio 79 (euc-jp japanese-shift-jis-2004 japanese-cp932 chinese-big5 in-is13194-devanagari iso-2022-8bit-ss2) euc-jp
prio undecided 79 1 euc-jp
prio 80 (euc-jp emacs-mule in-is13194-devanagari iso-2022-8bit-ss2) euc-jp
prio undecided 80 1 euc-jp
prio 81 (utf-8 utf-8-auto utf-8-with-signature iso-2022-jp) utf-8
prio undecided 81 2 utf-8
prio 82 (raw-text-unix) raw-text-unix
prio undecided 82 255 raw-text-unix
prio 83 (raw-text) raw-text
prio undecided 83 128 raw-text
prio 84 (japanese-iso-8bit-unix chinese-big5-unix in-is13194-devanagari-unix iso-2022-8bit-ss2-unix) japanese-iso-8bit-unix
prio undecided 84 21 japanese-iso-8bit-unix
prio 85 (japanese-shift-jis-2004-unix japanese-cp932-unix raw-text-unix) japanese-shift-jis-2004-unix
prio undecided 85 21 japanese-shift-jis-2004-unix
prio 86 (iso-2022-jp-dos iso-2022-7bit-dos iso-2022-7bit-lock-dos iso-2022-8bit-ss2-dos) iso-2022-jp-dos
prio undecided 86 21 iso-2022-jp-dos
prio 87 (no-conversion) no-conversion
prio undecided 87 21 utf-16be-with-signature-unix
prio 88 (no-conversion) no-conversion
prio undecided 88 42 no-conversion
prio 89 (japanese-iso-8bit-unix japanese-cp932-unix emacs-mule-unix chinese-big5-unix in-is13194-devanagari-unix iso-2022-8bit-ss2-unix) japanese-iso-8bit-unix
prio undecided 89 6 japanese-iso-8bit-unix
prio 90 (japanese-shift-jis-2004-unix japanese-cp932-unix emacs-mule-unix chinese-big5-unix in-is13194-devanagari-unix iso-2022-8bit-ss2-unix) japanese-shift-jis-2004-unix
prio undecided 90 9 japanese-shift-jis-2004-unix
prio 91 (japanese-iso-8bit-unix emacs-mule-unix chinese-big5-unix in-is13194-devanagari-unix iso-2022-8bit-ss2-unix) japanese-iso-8bit-unix
prio undecided 91 8 japanese-iso-8bit-unix
prio 92 (japanese-shift-jis-2004 japanese-cp932 utf-8 utf-8-auto raw-text) japanese-shift-jis-2004
prio undecided 92 150 japanese-shift-jis-2004
prio 93 (japanese-shift-jis-2004 japanese-cp932 raw-text) japanese-shift-jis-2004
prio undecided 93 151 japanese-shift-jis-2004
(euc-jp japanese-shift-jis-2004 japanese-cp932 chinese-big5 in-is13194-devanagari iso-2022-8bit-ss2) euc-jp
inhibit 0 (undecided) undecided
inhibit undecided 0 0 undecided
inhibit 1 (undecided) undecided
inhibit undecided 1 3 undecided
inhibit 2 (undecided-unix) undecided-unix
inhibit undecided 2 3 undecided
inhibit 3 (undecided-dos) undecided-dos
inhibit undecided 3 4 undecided-dos
inhibit 4 (undecided-mac) undecided-mac
inhibit undecided 4 3 undecided-mac
inhibit 5 (undecided-unix) undecided-unix
inhibit undecided 5 8 undecided-unix
inhibit 6 (undecided) undecided
inhibit undecided 6 3 undecided
inhibit 7 (euc-jp emacs-mule in-is13194-devanagari iso-2022-8bit-ss2) euc-jp
inhibit undecided 7 3 euc-jp
inhibit 8 (japanese-shift-jis-2004 japanese-cp932 emacs-mule chinese-big5 in-is13194-devanagari iso-2022-8bit-ss2) japanese-shift-jis-2004
inhibit undecided 8 2 japanese-shift-jis-2004
inhibit 9 (undecided) undecided
inhibit undecided 9 8 undecided
inhibit 10 (undecided) undecided
inhibit undecided 10 9 undecided
inhibit 11 (euc-jp emacs-mule in-is13194-devanagari iso-2022-8bit-ss2) euc-jp
inhibit undecided 11 9 euc-jp
inhibit 12 (undecided) undecided
inhibit undecided 12 4 undecided
inhibit 13 (undecided) undecided
inhibit undecided 13 2 undecided
inhibit 14 (undecided) undecided
inhibit undecided 14 1 undecided
inhibit 15 (undecided) undecided
inhibit undecided 15 2 undecided
inhibit 16 (undecided) undecided
inhibit undecided 16 3 undecided
inhibit 17 (undecided) undecided
inhibit undecided 17 4 undecided
inhibit 18 (euc-jp emacs-mule in-is13194-devanagari iso-2022-8bit-ss2) euc-jp
inhibit undecided 18 3 euc-jp
inhibit 19 (undecided) undecided
inhibit undecided 19 2 undecided
inhibit 20 (undecided) undecided
inhibit undecided 20 1 undecided
inhibit 21 (undecided) undecided
inhibit undecided 21 2 undecided
inhibit 22 (undecided) undecided
inhibit undecided 22 6 undecided
inhibit 23 (undecided) undecided
inhibit undecided 23 2 undecided
inhibit 24 (euc-jp emacs-mule in-is13194-devanagari iso-2022-8bit-ss2) euc-jp
inhibit undecided 24 4 euc-jp
inhibit 25 (undecided) undecided
inhibit undecided 25 6 undecided
inhibit 26 (undecided) undecided
inhibit undecided 26 4 undecided
inhibit 27 (undecided) undecided
inhibit undecided 27 8 undecided
inhibit 28 (utf-8 utf-8-auto raw-text) utf-8
inhibit undecided 28 1 utf-8
inhibit 29 (utf-8-dos utf-8-auto-dos raw-text-dos) utf-8-dos
inhibit undecided 29 2 utf-8-dos
inhibit 30 (japanese-shift-jis-2004 japanese-cp932 raw-text) japanese-shift-jis-2004
inhibit undecided 30 1 japanese-shift-jis-2004
inhibit 31 (euc-jp japanese-shift-jis-2004 japanese-cp932 utf-8 emacs-mule in-is13194-devanagari utf-8-auto iso-2022-8bit-ss2) euc-jp
inhibit undecided 31 2 euc-jp
inhibit 32 (japanese-shift-jis-2004 japanese-cp932 utf-8 emacs-mule chinese-big5 in-is13194-devanagari utf-8-auto utf-8-with-signature iso-2022-8bit-ss2) japanese-shift-jis-2004
inhibit undecided 32 3 japanese-shift-jis-2004
inhibit 33 (japanese-shift-jis-2004 japanese-cp932 utf-8 emacs-mule chinese-big5 in-is13194-devanagari utf-8-auto utf-8-with-signature iso-2022-8bit-ss2) japanese-shift-jis-2004
inhibit undecided 33 4 japanese-shift-jis-2004
inhibit 34 (utf-8 utf-8-auto utf-8-with-signature raw-text) utf-8
inhibit undecided 34 2 utf-8
inhibit 35 (euc-jp japanese-shift-jis-2004 japanese-cp932 chinese-big5 in-is13194-devanagari iso-2022-8bit-ss2) euc-jp
inhibit undecided 35 1 euc-jp
inhibit 36 (euc-jp japanese-shift-jis-2004 japanese-cp932 emacs-mule in-is13194-devanagari iso-2022-8bit-ss2) euc-jp
inhibit undecided 36 2 euc-jp
inhibit 37 (japanese-shift-jis-2004 japanese-cp932 emacs-mule chinese-big5 in-is13194-devanagari iso-2022-8bit-ss2) japanese-shift-jis-2004
inhibit undecided 37 4 japanese-shift-jis-2004
inhibit 38 (japanese-shift-jis-2004-unix japanese-cp932-unix emacs-mule-unix in-is13194-devanagari-unix iso-2022-8bit-ss2-unix) japanese-shift-jis-2004-unix
inhibit undecided 38 2 japanese-shift-jis-2004-unix
inhibit 39 (euc-jp japanese-shift-jis-2004 japanese-cp932 in-is13194-devanagari iso-2022-8bit-ss2) euc-jp
inhibit undecided 39 1 euc-jp
inhibit 40 (japanese-shift-jis-2004 japanese-cp932 emacs-mule raw-text) japanese-shift-jis-2004
inhibit undecided 40 1 japanese-shift-jis-2004
inhibit 41 (japanese-shift-jis-2004-unix japanese-cp932-unix emacs-mule-unix raw-text-unix) japanese-shift-jis-2004-unix
inhibit undecided 41 4 japanese-shift-jis-2004-unix
inhibit 42 (euc-jp japanese-shift-jis-2004 japanese-cp932 emacs-mule chinese-big5 in-is13194-devanagari iso-2022-8bit-ss2) euc-jp
inhibit undecided 42 1 euc-jp
inhibit 43 (euc-jp japanese-shift-jis-2004 japanese-cp932 emacs-mule in-is13194-devanagari iso-2022-8bit-ss2) euc-jp
inhibit undecided 43 2 euc-jp
inhibit 44 (japanese-shift-jis-2004-unix japanese-cp932-unix emacs-mule-unix in-is13194-devanagari-unix iso-2022-8bit-ss2-unix) japanese-shift-jis-2004-unix
inhibit undecided 44 4 japanese-shift-jis-2004-unix
inhibit 45 (raw-text) raw-text
inhibit undecided 45 1 raw-text
inhibit 46 (raw-text) raw-text
inhibit undecided 46 1 raw-text
inhibit 47 (emacs-mule raw-text) emacs-mule
inhibit undecided 47 1 emacs-mule
inhibit 48 (japanese-cp932 chinese-big5 in-is13194-devanagari iso-2022-8bit-ss2) japanese-cp932
inhibit undecided 48 1 japanese-shift-jis-2004
inhibit 49 (japanese-iso-8bit-unix chinese-big5-unix in-is13194-devanagari-unix utf-16-unix utf-16le-with-signature iso-2022-8bit-ss2-unix) japanese-iso-8bit-unix
inhibit undecided 49 6 japanese-iso-8bit-unix
inhibit 50 (japanese-iso-8bit-unix chinese-big5-unix in-is13194-devanagari-unix utf-16-unix utf-16be-with-signature-unix iso-2022-8bit-ss2-unix) japanese-iso-8bit-unix
inhibit undecided 50 6 japanese-iso-8bit-unix
inhibit 51 (euc-jp chinese-big5 in-is13194-devanagari iso-2022-8bit-ss2) euc-jp
inhibit undecided 51 3 euc-jp
inhibit 52 (euc-jp chinese-big5 in-is13194-devanagari utf-16 utf-16be-with-signature iso-2022-8bit-ss2) euc-jp
inhibit undecided 52 2 euc-jp
inhibit 53 (euc-jp emacs-mule in-is13194-devanagari iso-2022-8bit-ss2) euc-jp
inhibit undecided 53 1 euc-jp
inhibit 54 (emacs-mule in-is13194-devanagari iso-2022-8bit-ss2) emacs-mule
inhibit undecided 54 3 emacs-mule
inhibit 55 (in-is13194-devanagari iso-2022-8bit-ss2) in-is13194-devanagari
inhibit undecided 55 6 in-is13194-devanagari
inhibit 56 (japanese-shift-jis-2004 japanese-cp932 iso-2022-8bit-ss2) japanese-shift-jis-2004
inhibit undecided 56 1 japanese-shift-jis-2004
inhibit 57 (iso-2022-8bit-ss2) iso-2022-8bit-ss2
inhibit undecided 57 1 iso-2022-8bit-ss2
inhibit 58 (japanese-shift-jis-2004 japanese-cp932 chinese-big5 in-is13194-devanagari iso-2022-8bit-ss2) japanese-shift-jis-2004
inhibit undecided 58 2 japanese-shift-jis-2004
inhibit 59 (japanese-shift-jis-2004 japanese-cp932 in-is13194-devanagari iso-2022-8bit-ss2) japanese-shift-jis-2004
inhibit undecided 59 3 japanese-shift-jis-2004
inhibit 60 (japanese-shift-jis-2004 japanese-cp932 in-is13194-devanagari iso-2022-8bit-ss2) japanese-shift-jis-2004
inhibit undecided 60 2 japanese-shift-jis-2004
inhibit 61 (raw-text) raw-text
inhibit undecided 61 5 raw-text
inhibit 62 (utf-8 utf-8-auto raw-text) utf-8
inhibit undecided 62 2 utf-8
inhibit 63 (utf-8 utf-8-auto raw-text) utf-8
inhibit undecided 63 3 utf-8
inhibit 64 (utf-8 utf-8-auto raw-text) utf-8
inhibit undecided 64 1 utf-8
inhibit 65 (japanese-shift-jis-2004 japanese-cp932 raw-text) japanese-shift-jis-2004
inhibit undecided 65 1 japanese-shift-jis-2004
inhibit 66 (raw-text) raw-text
inhibit undecided 66 1 raw-text
inhibit 67 (japanese-shift-jis-2004 japanese-cp932 emacs-mule raw-text) japanese-shift-jis-2004
inhibit undecided 67 2 japanese-shift-jis-2004
inhibit 68 (japanese-shift-jis-2004 japanese-cp932 emacs-mule iso-2022-8bit-ss2) japanese-shift-jis-2004
inhibit undecided 68 2 japanese-shift-jis-2004
inhibit 69 (raw-text) raw-text
inhibit undecided 69 3 raw-text
inhibit 70 (euc-jp japanese-shift-jis-2004 in-is13194-devanagari iso-2022-8bit-ss2) euc-jp
inhibit undecided 70 1 euc-jp
inhibit 71 (euc-jp emacs-mule in-is13194-devanagari iso-2022-8bit-ss2) euc-jp
inhibit undecided 71 1 euc-jp
inhibit 72 (utf-8 utf-8-auto iso-2022-jp) utf-8
inhibit undecided 72 1 utf-8
inhibit 73 (utf-8-unix utf-8-auto-unix iso-2022-jp-unix) utf-8-unix
inhibit undecided 73 2 utf-8-unix
inhibit 74 (utf-8 utf-8-auto iso-2022-jp) utf-8
inhibit undecided 74 4 utf-8
inhibit 75 (undecided) undecided
inhibit undecided 75 2 undecided
inhibit 76 (utf-8 utf-8-auto iso-2022-jp) utf-8
inhibit undecided 76 1 utf-8
inhibit 77 (utf-8-dos utf-8-auto-dos iso-2022-jp-dos) utf-8-dos
inhibit undecided 77 4 utf-8-dos
inhibit 78 (emacs-mule-unix in-is13194-devanagari-unix iso-2022-8bit-ss2-unix) emacs-mule-unix
inhibit undecided 78 2 emacs-mule-unix
inhibit 79 (euc-jp japanese-shift-jis-2004 japanese-cp932 chinese-big5 in-is13194-devanagari iso-2022-8bit-ss2) euc-jp
inhibit undecided 79 1 euc-jp
inhibit 80 (euc-jp emacs-mule in-is13194-devanagari iso-2022-8bit-ss2) euc-jp
inhibit undecided 80 1 euc-jp
inhibit 81 (utf-8 utf-8-auto utf-8-with-signature iso-2022-jp) utf-8
inhibit undecided 81 2 utf-8
inhibit 82 (raw-text-unix) raw-text-unix
inhibit undecided 82 255 raw-text-unix
inhibit 83 (raw-text) raw-text
inhibit undecided 83 128 raw-text
inhibit 84 (japanese-iso-8bit-unix chinese-big5-unix in-is13194-devanagari-unix iso-2022-8bit-ss2-unix) japanese-iso-8bit-unix
inhibit undecided 84 21 japanese-iso-8bit-unix
inhibit 85 (japanese-shift-jis-2004-unix japanese-cp932-unix raw-text-unix) japanese-shift-jis-2004-unix
inhibit undecided 85 21 japanese-shift-jis-2004-unix
inhibit 86 (undecided-dos) undecided-dos
inhibit undecided 86 52 undecided-dos
inhibit 87 (utf-16-unix utf-16be-with-signature-unix raw-text-unix) utf-16
inhibit undecided 87 21 utf-16be-with-signature-unix
inhibit 88 (raw-text-unix) raw-text-unix
inhibit undecided 88 42 raw-text-unix
inhibit 89 (japanese-iso-8bit-unix japanese-cp932-unix emacs-mule-unix chinese-big5-unix in-is13194-devanagari-unix iso-2022-8bit-ss2-unix) japanese-iso-8bit-unix
inhibit undecided 89 6 japanese-iso-8bit-unix
inhibit 90 (japanese-shift-jis-2004-unix japanese-cp932-unix emacs-mule-unix chinese-big5-unix in-is13194-devanagari-unix iso-2022-8bit-ss2-unix) japanese-shift-jis-2004-unix
inhibit undecided 90 9 japanese-shift-jis-2004-unix
inhibit 91 (japanese-iso-8bit-unix emacs-mule-unix chinese-big5-unix in-is13194-devanagari-unix iso-2022-8bit-ss2-unix) japanese-iso-8bit-unix
inhibit undecided 91 8 japanese-iso-8bit-unix
inhibit 92 (japanese-shift-jis-2004 japanese-cp932 utf-8 utf-8-auto raw-text) japanese-shift-jis-2004
inhibit undecided 92 150 japanese-shift-jis-2004
inhibit 93 (japanese-shift-jis-2004 japanese-cp932 raw-text) japanese-shift-jis-2004
inhibit undecided 93 151 japanese-shift-jis-2004
(euc-jp japanese-shift-jis-2004 japanese-cp932 chinese-big5 in-is13194-devanagari iso-2022-8bit-ss2) euc-jp
big5 0 (undecided) undecided
big5 undecided 0 0 undecided
big5 1 (undecided) undecided
big5 undecided 1 3 undecided
big5 2 (undecided-unix) undecided-unix
big5 undecided 2 3 undecided
big5 3 (undecided-dos) undecided-dos
big5 undecided 3 4 undecided-dos
big5 4 (undecided-mac) undecided-mac
big5 undecided 4 3 undecided-mac
big5 5 (undecided-unix) undecided-unix
big5 undecided 5 8 undecided-unix
big5 6 (no-conversion) no-conversion
big5 undecided 6 3 undecided
big5 7 (no-conversion) no-conversion
big5 undecided 7 3 no-conversion
big5 8 (no-conversion) no-conversion
big5 undecided 8 3 no-conversion
big5 9 (iso-2022-jp iso-2022-7bit iso-2022-7bit-lock iso-2022-8bit-ss2) iso-2022-jp
big5 undecided 9 8 undecided
big5 10 (iso-2022-jp iso-2022-7bit iso-2022-7bit-lock iso-2022-8bit-ss2) iso-2022-jp
big5 undecided 10 9 undecided
big5 11 (iso-2022-8bit-ss2) iso-2022-8bit-ss2
big5 undecided 11 2 iso-2022-8bit-ss2
big5 12 (iso-2022-jp iso-2022-7bit iso-2022-7bit-lock iso-2022-8bit-ss2) iso-2022-jp
big5 undecided 12 4 undecided
big5 13 (iso-2022-jp) iso-2022-jp
big5 undecided 13 2 undecided
big5 14 (iso-2022-jp) iso-2022-jp
big5 undecided 14 1 undecided
big5 15 (iso-2022-jp) iso-2022-jp
big5 undecided 15 2 undecided
big5 16 (iso-2022-jp) iso-2022-jp
big5 undecided 16 3 undecided
big5 17 (iso-2022-7bit iso-2022-7bit-lock iso-2022-8bit-ss2) iso-2022-7bit
big5 undecided 17 4 undecided
big5 18 (iso-2022-8bit-ss2) iso-2022-8bit-ss2
big5 undecided 18 3 iso-2022-8bit-ss2
big5 19 (iso-2022-7bit-lock) iso-2022-7bit-lock
big5 undecided 19 2 undecided
big5 20 (iso-2022-7bit-lock) iso-2022-7bit-lock
big5 undecided 20 1 undecided
big5 21 (iso-2022-7bit-lock) iso-2022-7bit-lock
big5 undecided 21 2 undecided
big5 22 (iso-2022-jp euc-jp iso-2022-7bit iso-2022-7bit-lock iso-2022-8bit-ss2 in-is13194-devanagari) iso-2022-jp
big5 undecided 22 6 undecided
big5 23 (iso-2022-jp) iso-2022-jp
big5 undecided 23 2 undecided
big5 24 (iso-2022-8bit-ss2) iso-2022-8bit-ss2
big5 undecided 24 1 iso-2022-8bit-ss2
big5 25 (iso-2022-7bit-lock iso-2022-8bit-ss2) iso-2022-7bit-lock
big5 undecided 25 6 undecided
big5 26 (iso-2022-7bit iso-2022-7bit-lock iso-2022-8bit-ss2) iso-2022-7bit
big5 undecided 26 4 undecided
big5 27 (iso-2022-7bit-lock iso-2022-8bit-ss2) iso-2022-7bit-lock
big5 undecided 27 8 undecided
big5 28 (utf-8 utf-8-auto big5) utf-8
big5 undecided 28 1 utf-8
big5 29 (utf-8-dos utf-8-auto-dos chinese-big5-dos) utf-8-dos
big5 undecided 29 2 utf-8-dos
big5 30 (japanese-shift-jis-2004 japanese-cp932 big5) japanese-shift-jis-2004
big5 undecided 30 1 japanese-shift-jis-2004
big5 31 (euc-jp japanese-shift-jis-2004 japanese-cp932 utf-8 emacs-mule in-is13194-devanagari utf-8-auto iso-2022-8bit-ss2) euc-jp
big5 undecided 31 2 euc-jp
big5 32 (big5 japanese-shift-jis-2004 japanese-cp932 utf-8 emacs-mule in-is13194-devanagari utf-8-auto utf-8-with-signature iso-2022-8bit-ss2) big5
big5 undecided 32 2 big5
big5 33 (big5 japanese-shift-jis-2004 japanese-cp932 utf-8 emacs-mule in-is13194-devanagari utf-8-auto utf-8-with-signature iso-2022-8bit-ss2) big5
big5 undecided 33 3 big5
big5 34 (utf-8 utf-8-auto utf-8-with-signature raw-text) utf-8
big5 undecided 34 2 utf-8
big5 35 (big5 euc-jp japanese-shift-jis-2004 japanese-cp932 in-is13194-devanagari iso-2022-8bit-ss2) big5
big5 undecided 35 1 big5
big5 36 (euc-jp japanese-shift-jis-2004 japanese-cp932 emacs-mule in-is13194-devanagari iso-2022-8bit-ss2) euc-jp
big5 undecided 36 2 euc-jp
big5 37 (big5 japanese-shift-jis-2004 japanese-cp932 emacs-mule in-is13194-devanagari iso-2022-8bit-ss2) big5
big5 undecided 37 2 big5
big5 38 (japanese-iso-8bit-unix japanese-shift-jis-2004-unix japanese-cp932-unix emacs-mule-unix in-is13194-devanagari-unix iso-2022-8bit-ss2-unix) japanese-iso-8bit-unix
big5 undecided 38 2 japanese-iso-8bit-unix
big5 39 (euc-jp japanese-shift-jis-2004 japanese-cp932 in-is13194-devanagari iso-2022-8bit-ss2) euc-jp
big5 undecided 39 1 euc-jp
big5 40 (japanese-shift-jis-2004 japanese-cp932 emacs-mule raw-text) japanese-shift-jis-2004
big5 undecided 40 1 japanese-shift-jis-2004
big5 41 (japanese-shift-jis-2004-unix japanese-cp932-unix emacs-mule-unix raw-text-unix) japanese-shift-jis-2004-unix
big5 undecided 41 4 japanese-shift-jis-2004-unix
big5 42 (big5 euc-jp japanese-shift-jis-2004 japanese-cp932 emacs-mule in-is13194-devanagari iso-2022-8bit-ss2) big5
big5 undecided 42 1 big5
big5 43 (euc-jp japanese-shift-jis-2004 japanese-cp932 emacs-mule in-is13194-devanagari iso-2022-8bit-ss2) euc-jp
big5 undecided 43 2 euc-jp
big5 44 (japanese-shift-jis-2004-unix japanese-cp932-unix emacs-mule-unix in-is13194-devanagari-unix chinese-big5-unix) japanese-shift-jis-2004-unix
big5 undecided 44 4 japanese-shift-jis-2004-unix
big5 45 (raw-text) raw-text
big5 undecided 45 1 raw-text
big5 46 (raw-text) raw-text
big5 undecided 46 1 raw-text
big5 47 (emacs-mule raw-text) emacs-mule
big5 undecided 47 1 emacs-mule
big5 48 (big5 japanese-cp932 in-is13194-devanagari iso-2022-8bit-ss2) big5
big5 undecided 48 1 big5
big5 49 (no-conversion) no-conversion
big5 undecided 49 2 utf-16le-with-signature-unix
big5 50 (no-conversion) no-conversion
big5 undecided 50 2 utf-16be-with-signature-unix
big5 51 (big5 euc-jp in-is13194-devanagari iso-2022-8bit-ss2) big5
big5 undecided 51 2 big5
big5 52 (big5 utf-16 euc-jp in-is13194-devanagari utf-16be-with-signature iso-2022-8bit-ss2) big5
big5 undecided 52 2 big5
big5 53 (euc-jp emacs-mule in-is13194-devanagari iso-2022-8bit-ss2) euc-jp
big5 undecided 53 1 euc-jp
big5 54 (emacs-mule in-is13194-devanagari iso-2022-8bit-ss2) emacs-mule
big5 undecided 54 3 emacs-mule
big5 55 (in-is13194-devanagari big5) in-is13194-devanagari
big5 undecided 55 6 in-is13194-devanagari
big5 56 (japanese-shift-jis-2004 japanese-cp932 iso-2022-8bit-ss2) japanese-shift-jis-2004
big5 undecided 56 1 japanese-shift-jis-2004
big5 57 (iso-2022-8bit-ss2) iso-2022-8bit-ss2
big5 undecided 57 1 iso-2022-8bit-ss2
big5 58 (big5 japanese-shift-jis-2004 japanese-cp932 in-is13194-devanagari iso-2022-8bit-ss2) big5
big5 undecided 58 1 big5
big5 59 (japanese-shift-jis-2004 japanese-cp932 in-is13194-devanagari iso-2022-8bit-ss2) japanese-shift-jis-2004
big5 undecided 59 3 japanese-shift-jis-2004
big5 60 (japanese-shift-jis-2004 japanese-cp932 in-is13194-devanagari big5) japanese-shift-jis-2004
big5 undecided 60 2 japanese-shift-jis-2004
big5 61 (big5) big5
big5 undecided 61 5 big5
big5 62 (utf-8 utf-8-auto big5) utf-8
big5 undecided 62 2 utf-8
big5 63 (utf-8 utf-8-auto big5) utf-8
big5 undecided 63 3 utf-8
big5 64 (utf-8 utf-8-auto big5) utf-8
big5 undecided 64 1 utf-8
big5 65 (japanese-shift-jis-2004 japanese-cp932 raw-text) japanese-shift-jis-2004
big5 undecided 65 1 japanese-shift-jis-2004
big5 66 (raw-text) raw-text
big5 undecided 66 1 raw-text
big5 67 (japanese-shift-jis-2004 japanese-cp932 emacs-mule raw-text) japanese-shift-jis-2004
big5 undecided 67 2 japanese-shift-jis-2004
big5 68 (japanese-shift-jis-2004 japanese-cp932 emacs-mule iso-2022-8bit-ss2) japanese-shift-jis-2004
big5 undecided 68 2 japanese-shift-jis-2004
big5 69 (raw-text) raw-text
big5 undecided 69 3 raw-text
big5 70 (euc-jp japanese-shift-jis-2004 in-is13194-devanagari iso-2022-8bit-ss2) euc-jp
big5 undecided 70 1 euc-jp
big5 71 (euc-jp emacs-mule in-is13194-devanagari iso-2022-8bit-ss2) euc-jp
big5 undecided 71 1 euc-jp
big5 72 (utf-8 utf-8-auto big5) utf-8
big5 undecided 72 1 utf-8
big5 73 (utf-8-unix utf-8-auto-unix chinese-big5-unix) utf-8-unix
big5 undecided 73 2 utf-8-unix
big5 74 (iso-2022-jp iso-2022-7bit iso-2022-7bit-lock iso-2022-8bit-ss2) iso-2022-jp
big5 undecided 74 1 iso-2022-jp
big5 75 (undecided) undecided
big5 undecided 75 2 undecided
big5 76 (utf-8 utf-8-auto big5) utf-8
big5 undecided 76 1 utf-8
big5 77 (utf-8-dos utf-8-auto-dos chinese-big5-dos) utf-8-dos
big5 undecided 77 4 utf-8-dos
big5 78 (emacs-mule-unix in-is13194-devanagari-unix chinese-big5-unix) emacs-mule-unix
big5 undecided 78 2 emacs-mule-unix
big5 79 (big5 euc-jp japanese-shift-jis-2004 japanese-cp932 in-is13194-devanagari iso-2022-8bit-ss2) big5
big5 undecided 79 1 big5
big5 80 (euc-jp emacs-mule in-is13194-devanagari iso-2022-8bit-ss2) euc-jp
big5 undecided 80 1 euc-jp
big5 81 (utf-8 utf-8-auto utf-8-with-signature big5) utf-8
big5 undecided 81 2 utf-8
big5 82 (raw-text-unix) raw-text-unix
big5 undecided 82 255 raw-text-unix
big5 83 (raw-text) raw-text
big5 undecided 83 128 raw-text
big5 84 (chinese-big5-unix japanese-iso-8bit-unix in-is13194-devanagari-unix iso-2022-8bit-ss2-unix) chinese-big5-unix
big5 undecided 84 21 chinese-big5-unix
big5 85 (japanese-shift-jis-2004-unix japanese-cp932-unix raw-text-unix) japanese-shift-jis-2004-unix
big5 undecided 85 21 japanese-shift-jis-2004-unix
big5 86 (iso-2022-jp-dos iso-2022-7bit-dos iso-2022-7bit-lock-dos iso-2022-8bit-ss2-dos) iso-2022-jp-dos
big5 undecided 86 21 iso-2022-jp-dos
big5 87 (no-conversion) no-conversion
big5 undecided 87 21 utf-16be-with-signature-unix
big5 88 (no-conversion) no-conversion
big5 undecided 88 42 no-conversion
big5 89 (chinese-big5-unix japanese-iso-8bit-unix japanese-cp932-unix emacs-mule-unix in-is13194-devanagari-unix iso-2022-8bit-ss2-unix) chinese-big5-unix
big5 undecided 89 6 chinese-big5-unix
big5 90 (chinese-big5-unix japanese-shift-jis-2004-unix japanese-cp932-unix emacs-mule-unix in-is13194-devanagari-unix iso-2022-8bit-ss2-unix) chinese-big5-unix
big5 undecided 90 6 chinese-big5-unix
big5 91 (chinese-big5-unix japanese-iso-8bit-unix emacs-mule-unix in-is13194-devanagari-unix iso-2022-8bit-ss2-unix) chinese-big5-unix
big5 undecided 91 8 chinese-big5-unix
big5 92 (japanese-shift-jis-2004 japanese-cp932 utf-8 utf-8-auto big5) japanese-shift-jis-2004
big5 undecided 92 150 japanese-shift-jis-2004
big5 93 (japanese-shift-jis-2004 japanese-cp932 big5) japanese-shift-jis-2004
big5 undecided 93 151 japanese-shift-jis-2004
(big5 euc-jp japanese-shift-jis-2004 japanese-cp932 in-is13194-devanagari iso-2022-8bit-ss2) big5
