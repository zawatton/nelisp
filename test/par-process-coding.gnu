def "" "" utf-8-unix
def "abc\\n" "abc\n" utf-8-unix
def "\\244\\242\\r\\n" "\244\242\15\n" utf-8-unix
def "\\202\\240\\n" "\202\240\n" utf-8-unix
def "\\343\\201\\202\\n" "あ\n" utf-8-unix
def "\\033$B$\\042\\033(B\\n" "\33$B$\"\33(B\n" utf-8-unix
def "a\\000\\351" "a\0\351" utf-8-unix
def "\\351\\n" "\351\n" utf-8-unix
def "\\377\\376a\\000" "\377\376a\0" utf-8-unix
def "a\\r\\nb\\n" "a\15\nb\n" utf-8-unix
def "\\244\\242\\244" "\244\242\244" utf-8-unix
euc-jp "" "" euc-jp
euc-jp "abc\\n" "abc\n" japanese-iso-8bit-unix
euc-jp "\\244\\242\\r\\n" "あ\n" japanese-iso-8bit-dos
euc-jp "\\202\\240\\n" "\202\240\n" japanese-iso-8bit-unix
euc-jp "\\343\\201\\202\\n" "\343\201\202\n" japanese-iso-8bit-unix
euc-jp "\\033$B$\\042\\033(B\\n" "\33$B$\"\33(B\n" japanese-iso-8bit-unix
euc-jp "a\\000\\351" "a\0\351" euc-jp
euc-jp "\\351\\n" "\351\n" japanese-iso-8bit-unix
euc-jp "\\377\\376a\\000" "\377\376a\0" euc-jp
euc-jp "a\\r\\nb\\n" "a\15\nb\n" japanese-iso-8bit-unix
euc-jp "\\244\\242\\244" "あ\244" euc-jp
sjis "" "" sjis
sjis "abc\\n" "abc\n" japanese-shift-jis-unix
sjis "\\244\\242\\r\\n" "､｢\n" japanese-shift-jis-dos
sjis "\\202\\240\\n" "あ\n" japanese-shift-jis-unix
sjis "\\343\\201\\202\\n" "縺\202\n" japanese-shift-jis-unix
sjis "\\033$B$\\042\\033(B\\n" "\33$B$\"\33(B\n" japanese-shift-jis-unix
sjis "a\\000\\351" "a\0\351" sjis
sjis "\\351\\n" "\351\n" japanese-shift-jis-unix
sjis "\\377\\376a\\000" "\377\376a\0" sjis
sjis "a\\r\\nb\\n" "a\15\nb\n" japanese-shift-jis-unix
sjis "\\244\\242\\244" "､｢､" sjis
iso-2022-jp "" "" iso-2022-jp
iso-2022-jp "abc\\n" "abc\n" iso-2022-jp-unix
iso-2022-jp "\\244\\242\\r\\n" "\244\242\n" iso-2022-jp-dos
iso-2022-jp "\\202\\240\\n" "\202\240\n" iso-2022-jp-unix
iso-2022-jp "\\343\\201\\202\\n" "\343\201\202\n" iso-2022-jp-unix
iso-2022-jp "\\033$B$\\042\\033(B\\n" "あ\n" iso-2022-jp-unix
iso-2022-jp "a\\000\\351" "a\0\351" iso-2022-jp
iso-2022-jp "\\351\\n" "\351\n" iso-2022-jp-unix
iso-2022-jp "\\377\\376a\\000" "\377\376a\0" iso-2022-jp
iso-2022-jp "a\\r\\nb\\n" "a\15\nb\n" iso-2022-jp-unix
iso-2022-jp "\\244\\242\\244" "\244\242\244" iso-2022-jp
utf-8 "" "" utf-8
utf-8 "abc\\n" "abc\n" utf-8-unix
utf-8 "\\244\\242\\r\\n" "\244\242\n" utf-8-dos
utf-8 "\\202\\240\\n" "\202\240\n" utf-8-unix
utf-8 "\\343\\201\\202\\n" "あ\n" utf-8-unix
utf-8 "\\033$B$\\042\\033(B\\n" "\33$B$\"\33(B\n" utf-8-unix
utf-8 "a\\000\\351" "a\0\351" utf-8
utf-8 "\\351\\n" "\351\n" utf-8-unix
utf-8 "\\377\\376a\\000" "\377\376a\0" utf-8
utf-8 "a\\r\\nb\\n" "a\15\nb\n" utf-8-unix
utf-8 "\\244\\242\\244" "\244\242\244" utf-8
undecided "" "" undecided
undecided "abc\\n" "abc\n" undecided-unix
undecided "\\244\\242\\r\\n" "¤¢\n" iso-latin-1-dos
undecided "\\202\\240\\n" " \n" emacs-mule-unix
undecided "\\343\\201\\202\\n" "あ\n" utf-8-unix
undecided "\\033$B$\\042\\033(B\\n" "あ\n" iso-2022-7bit-unix
undecided "a\\000\\351" "a\0\351" no-conversion
undecided "\\351\\n" "é\n" iso-latin-1-unix
undecided "\\377\\376a\\000" "a" utf-16le-with-signature
undecided "a\\r\\nb\\n" "a\15\nb\n" undecided-unix
undecided "\\244\\242\\244" "¤¢¤" iso-latin-1
undecided-dos "" "" undecided-dos
undecided-dos "abc\\n" "abc\n" undecided-dos
undecided-dos "\\244\\242\\r\\n" "¤¢\n" iso-latin-1-dos
undecided-dos "\\202\\240\\n" " \n" emacs-mule-dos
undecided-dos "\\343\\201\\202\\n" "あ\n" utf-8-dos
undecided-dos "\\033$B$\\042\\033(B\\n" "あ\n" iso-2022-7bit-dos
undecided-dos "a\\000\\351" "a\0\351" no-conversion
undecided-dos "\\351\\n" "é\n" iso-latin-1-dos
undecided-dos "\\377\\376a\\000" "a" utf-16le-with-signature-dos
undecided-dos "a\\r\\nb\\n" "a\nb\n" undecided-dos
undecided-dos "\\244\\242\\244" "¤¢¤" iso-latin-1-dos
utf-16 "" "" utf-16
utf-16 "abc\\n" "慢挊" utf-16
utf-16 "\\244\\242\\r\\n" "꒢ഊ" utf-16
utf-16 "\\202\\240\\n" "芠\n" utf-16-unix
utf-16 "\\343\\201\\202\\n" "舊" utf-16
utf-16 "\\033$B$\\042\\033(B\\n" "ᬤ䈤∛⡂\n" utf-16-unix
utf-16 "a\\000\\351" "愀\351" utf-16
utf-16 "\\351\\n" "" utf-16
utf-16 "\\377\\376a\\000" "a" utf-16le-with-signature
utf-16 "a\\r\\nb\\n" "愍੢\n" utf-16-unix
utf-16 "\\244\\242\\244" "꒢\244" utf-16
raw-text "" "" raw-text
raw-text "abc\\n" "abc\n" raw-text-unix
raw-text "\\244\\242\\r\\n" "\244\242\n" raw-text-dos
raw-text "\\202\\240\\n" "\202\240\n" raw-text-unix
raw-text "\\343\\201\\202\\n" "\343\201\202\n" raw-text-unix
raw-text "\\033$B$\\042\\033(B\\n" "\33$B$\"\33(B\n" raw-text-unix
raw-text "a\\000\\351" "a\0\351" raw-text
raw-text "\\351\\n" "\351\n" raw-text-unix
raw-text "\\377\\376a\\000" "\377\376a\0" raw-text
raw-text "a\\r\\nb\\n" "a\15\nb\n" raw-text-unix
raw-text "\\244\\242\\244" "\244\242\244" raw-text
no-conversion "" "" no-conversion
no-conversion "abc\\n" "abc\n" no-conversion
no-conversion "\\244\\242\\r\\n" "\244\242\15\n" no-conversion
no-conversion "\\202\\240\\n" "\202\240\n" no-conversion
no-conversion "\\343\\201\\202\\n" "\343\201\202\n" no-conversion
no-conversion "\\033$B$\\042\\033(B\\n" "\33$B$\"\33(B\n" no-conversion
no-conversion "a\\000\\351" "a\0\351" no-conversion
no-conversion "\\351\\n" "\351\n" no-conversion
no-conversion "\\377\\376a\\000" "\377\376a\0" no-conversion
no-conversion "a\\r\\nb\\n" "a\15\nb\n" no-conversion
no-conversion "\\244\\242\\244" "\244\242\244" no-conversion
euc-jp-dos "" "" euc-jp-dos
euc-jp-dos "abc\\n" "abc\n" euc-jp-dos
euc-jp-dos "\\244\\242\\r\\n" "あ\n" euc-jp-dos
euc-jp-dos "\\202\\240\\n" "\202\240\n" euc-jp-dos
euc-jp-dos "\\343\\201\\202\\n" "\343\201\202\n" euc-jp-dos
euc-jp-dos "\\033$B$\\042\\033(B\\n" "\33$B$\"\33(B\n" euc-jp-dos
euc-jp-dos "a\\000\\351" "a\0\351" euc-jp-dos
euc-jp-dos "\\351\\n" "\351\n" euc-jp-dos
euc-jp-dos "\\377\\376a\\000" "\377\376a\0" euc-jp-dos
euc-jp-dos "a\\r\\nb\\n" "a\nb\n" euc-jp-dos
euc-jp-dos "\\244\\242\\244" "あ\244" euc-jp-dos
alist "" "" euc-jp
alist "abc\\n" "abc\n" japanese-iso-8bit-unix
alist "\\244\\242\\r\\n" "あ\n" japanese-iso-8bit-dos
alist "\\202\\240\\n" "\202\240\n" japanese-iso-8bit-unix
alist "\\343\\201\\202\\n" "\343\201\202\n" japanese-iso-8bit-unix
alist "\\033$B$\\042\\033(B\\n" "\33$B$\"\33(B\n" japanese-iso-8bit-unix
alist "a\\000\\351" "a\0\351" euc-jp
alist "\\351\\n" "\351\n" japanese-iso-8bit-unix
alist "\\377\\376a\\000" "\377\376a\0" euc-jp
alist "a\\r\\nb\\n" "a\15\nb\n" japanese-iso-8bit-unix
alist "\\244\\242\\244" "あ\244" euc-jp
dflt "" "" euc-jp
dflt "abc\\n" "abc\n" japanese-iso-8bit-unix
dflt "\\244\\242\\r\\n" "あ\n" japanese-iso-8bit-dos
dflt "\\202\\240\\n" "\202\240\n" japanese-iso-8bit-unix
dflt "\\343\\201\\202\\n" "\343\201\202\n" japanese-iso-8bit-unix
dflt "\\033$B$\\042\\033(B\\n" "\33$B$\"\33(B\n" japanese-iso-8bit-unix
dflt "a\\000\\351" "a\0\351" euc-jp
dflt "\\351\\n" "\351\n" japanese-iso-8bit-unix
dflt "\\377\\376a\\000" "\377\376a\0" euc-jp
dflt "a\\r\\nb\\n" "a\15\nb\n" japanese-iso-8bit-unix
dflt "\\244\\242\\244" "あ\244" euc-jp
jp "" "" utf-8-unix
jp "abc\\n" "abc\n" utf-8-unix
jp "\\244\\242\\r\\n" "\244\242\15\n" utf-8-unix
jp "\\202\\240\\n" "\202\240\n" utf-8-unix
jp "\\343\\201\\202\\n" "あ\n" utf-8-unix
jp "\\033$B$\\042\\033(B\\n" "\33$B$\"\33(B\n" utf-8-unix
jp "a\\000\\351" "a\0\351" utf-8-unix
jp "\\351\\n" "\351\n" utf-8-unix
jp "\\377\\376a\\000" "\377\376a\0" utf-8-unix
jp "a\\r\\nb\\n" "a\15\nb\n" utf-8-unix
jp "\\244\\242\\244" "\244\242\244" utf-8-unix
(utf-8-unix . utf-8-unix)
cpr euc-jp "あ\n" "\244\242\n" no-conversion
arg euc-jp "あ\n" "\244\242\n"
cpr euc-jp "é\n" "\217\253\261\n" no-conversion
arg euc-jp "é\n" "\217\253\261\n"
cpr euc-jp "abc" "abc" no-conversion
arg euc-jp "abc" "abc"
cpr sjis "あ\n" "\202\240\n" no-conversion
arg sjis "あ\n" "\202\240\n"
cpr sjis "é\n" " \n" no-conversion
arg sjis "é\n" " \n"
cpr sjis "abc" "abc" no-conversion
arg sjis "abc" "abc"
cpr iso-2022-jp "あ\n" "\33$B$\"\33(B\n" no-conversion
arg iso-2022-jp "あ\n" "\343\201\202\n"
cpr iso-2022-jp "é\n" " \n" no-conversion
arg iso-2022-jp "é\n" "\303\251\n"
cpr iso-2022-jp "abc" "abc" no-conversion
arg iso-2022-jp "abc" "abc"
cpr utf-16 "あ\n" "\376\3770B\0\n" no-conversion
arg utf-16 "あ\n" "\343\201\202\n"
cpr utf-16 "é\n" "\376\377\0\351\0\n" no-conversion
arg utf-16 "é\n" "\303\251\n"
cpr utf-16 "abc" "\376\377\0a\0b\0c" no-conversion
arg utf-16 "abc" "abc"
cpr utf-8 "あ\n" "\343\201\202\n" no-conversion
arg utf-8 "あ\n" "\343\201\202\n"
cpr utf-8 "é\n" "\303\251\n" no-conversion
arg utf-8 "é\n" "\303\251\n"
cpr utf-8 "abc" "abc" no-conversion
arg utf-8 "abc" "abc"
cpr raw-text "あ\n" "\343\201\202\n" no-conversion
arg raw-text "あ\n" "\343\201\202\n"
cpr raw-text "é\n" "\303\251\n" no-conversion
arg raw-text "é\n" "\303\251\n"
cpr raw-text "abc" "abc" no-conversion
arg raw-text "abc" "abc"
cpr undecided "あ\n" "\343\201\202\n" no-conversion
arg undecided "あ\n" "\343\201\202\n"
cpr undecided "é\n" "\303\251\n" no-conversion
arg undecided "é\n" "\303\251\n"
cpr undecided "abc" "abc" no-conversion
arg undecided "abc" "abc"
cpr nil "あ\n" "\343\201\202\n" no-conversion
arg nil "あ\n" "\343\201\202\n"
cpr nil "é\n" "\303\251\n" no-conversion
arg nil "é\n" "\303\251\n"
cpr nil "abc" "abc" no-conversion
arg nil "abc" "abc"
proc euc-jp "abc\\n" "abc\nabc\n" (japanese-iso-8bit-unix . utf-8-unix)
proc euc-jp "\\244\\242\\r\\n" "あ\nあ\n" (japanese-iso-8bit-dos . utf-8-unix)
proc euc-jp "\\202\\240\\n" "\202\240\n\202\240\n" (japanese-iso-8bit-unix . utf-8-unix)
proc euc-jp "\\343\\201\\202\\n" "\343\201\202\n\343\201\202\n" (japanese-iso-8bit-unix . utf-8-unix)
proc euc-jp "\\033$B$\\042\\033(B\\n" "\33$B$\"\33(B\n\33$B$\"\33(B\n" (japanese-iso-8bit-unix . utf-8-unix)
proc euc-jp "a\\000\\351" "a\0\351a\0\351" (euc-jp . utf-8-unix)
proc euc-jp "\\351\\n" "\351\n\351\n" (japanese-iso-8bit-unix . utf-8-unix)
proc euc-jp "\\377\\376a\\000" "\377\376a\0\377\376a\0" (euc-jp . utf-8-unix)
proc euc-jp "a\\r\\nb\\n" "a\15\nb\na\15\nb\n" (japanese-iso-8bit-unix . utf-8-unix)
proc euc-jp "\\244\\242\\244" "あい△" (euc-jp . utf-8-unix)
proc sjis "abc\\n" "abc\nabc\n" (japanese-shift-jis-unix . utf-8-unix)
proc sjis "\\244\\242\\r\\n" "､｢\n､｢\n" (japanese-shift-jis-dos . utf-8-unix)
proc sjis "\\202\\240\\n" "あ\nあ\n" (japanese-shift-jis-unix . utf-8-unix)
proc sjis "\\343\\201\\202\\n" "縺\202\n縺\202\n" (japanese-shift-jis-unix . utf-8-unix)
proc sjis "\\033$B$\\042\\033(B\\n" "\33$B$\"\33(B\n\33$B$\"\33(B\n" (japanese-shift-jis-unix . utf-8-unix)
proc sjis "a\\000\\351" "a\0饌\0\351" (sjis . utf-8-unix)
proc sjis "\\351\\n" "\351\n\351\n" (japanese-shift-jis-unix . utf-8-unix)
proc sjis "\\377\\376a\\000" "\377\376a\0\377\376a\0" (sjis . utf-8-unix)
proc sjis "a\\r\\nb\\n" "a\15\nb\na\15\nb\n" (japanese-shift-jis-unix . utf-8-unix)
proc sjis "\\244\\242\\244" "､｢､､｢､" (sjis . utf-8-unix)
proc iso-2022-jp "abc\\n" "abc\nabc\n" (iso-2022-jp-unix . utf-8-unix)
proc iso-2022-jp "\\244\\242\\r\\n" "\244\242\n\244\242\n" (iso-2022-jp-dos . utf-8-unix)
proc iso-2022-jp "\\202\\240\\n" "\202\240\n\202\240\n" (iso-2022-jp-unix . utf-8-unix)
proc iso-2022-jp "\\343\\201\\202\\n" "\343\201\202\n\343\201\202\n" (iso-2022-jp-unix . utf-8-unix)
proc iso-2022-jp "\\033$B$\\042\\033(B\\n" "あ\nあ\n" (iso-2022-jp-unix . utf-8-unix)
proc iso-2022-jp "a\\000\\351" "a\0\351a\0\351" (iso-2022-jp . utf-8-unix)
proc iso-2022-jp "\\351\\n" "\351\n\351\n" (iso-2022-jp-unix . utf-8-unix)
proc iso-2022-jp "\\377\\376a\\000" "\377\376a\0\377\376a\0" (iso-2022-jp . utf-8-unix)
proc iso-2022-jp "a\\r\\nb\\n" "a\15\nb\na\15\nb\n" (iso-2022-jp-unix . utf-8-unix)
proc iso-2022-jp "\\244\\242\\244" "\244\242\244\244\242\244" (iso-2022-jp . utf-8-unix)
proc utf-8 "abc\\n" "abc\nabc\n" (utf-8-unix . utf-8-unix)
proc utf-8 "\\244\\242\\r\\n" "\244\242\n\244\242\n" (utf-8-dos . utf-8-unix)
proc utf-8 "\\202\\240\\n" "\202\240\n\202\240\n" (utf-8-unix . utf-8-unix)
proc utf-8 "\\343\\201\\202\\n" "あ\nあ\n" (utf-8-unix . utf-8-unix)
proc utf-8 "\\033$B$\\042\\033(B\\n" "\33$B$\"\33(B\n\33$B$\"\33(B\n" (utf-8-unix . utf-8-unix)
proc utf-8 "a\\000\\351" "a\0\351a\0\351" (utf-8 . utf-8-unix)
proc utf-8 "\\351\\n" "\351\n\351\n" (utf-8-unix . utf-8-unix)
proc utf-8 "\\377\\376a\\000" "\377\376a\0\377\376a\0" (utf-8 . utf-8-unix)
proc utf-8 "a\\r\\nb\\n" "a\15\nb\na\15\nb\n" (utf-8-unix . utf-8-unix)
proc utf-8 "\\244\\242\\244" "\244\242\244\244\242\244" (utf-8 . utf-8-unix)
proc undecided "abc\\n" "abc\nabc\n" (undecided-unix . utf-8-unix)
proc undecided "\\244\\242\\r\\n" "あ\nあ\n" (japanese-iso-8bit-dos . utf-8-unix)
proc undecided "\\202\\240\\n" "あ\nあ\n" (japanese-shift-jis-unix . utf-8-unix)
proc undecided "\\343\\201\\202\\n" "あ\nあ\n" (utf-8-unix . utf-8-unix)
proc undecided "\\033$B$\\042\\033(B\\n" "あ\nあ\n" (iso-2022-jp-unix . utf-8-unix)
proc undecided "a\\000\\351" "a\0\351a\0\351" (no-conversion . utf-8-unix)
proc undecided "\\351\\n" "é\né\n" (iso-latin-1-unix . utf-8-unix)
proc undecided "\\377\\376a\\000" "a﻿a" (utf-16le-with-signature . utf-8-unix)
proc undecided "a\\r\\nb\\n" "a\15\nb\na\15\nb\n" (undecided-unix . utf-8-unix)
proc undecided "\\244\\242\\244" "\244\242\244\244\242\244" (utf-8 . utf-8-unix)
proc utf-16 "abc\\n" "慢挊慢挊" (utf-16 . utf-8-unix)
proc utf-16 "\\244\\242\\r\\n" "꒢ഊ꒢ഊ" (utf-16 . utf-8-unix)
proc utf-16 "\\202\\240\\n" "芠ંꀊ" (utf-16 . utf-8-unix)
proc utf-16 "\\343\\201\\202\\n" "舊舊" (utf-16 . utf-8-unix)
proc utf-16 "\\033$B$\\042\\033(B\\n" "ᬤ䈤∛⡂ਛ⑂␢ᬨ䈊" (utf-16 . utf-8-unix)
proc utf-16 "a\\000\\351" "愀é" (utf-16 . utf-8-unix)
proc utf-16 "\\351\\n" "" (utf-16 . utf-8-unix)
proc utf-16 "\\377\\376a\\000" "a﻿a" (utf-16le-with-signature . utf-8-unix)
proc utf-16 "a\\r\\nb\\n" "愍੢੡ഊ戊" (utf-16 . utf-8-unix)
proc utf-16 "\\244\\242\\244" "꒢꒤ꊤ" (utf-16 . utf-8-unix)
proc raw-text "abc\\n" "abc\nabc\n" (raw-text-unix . utf-8-unix)
proc raw-text "\\244\\242\\r\\n" "\244\242\n\244\242\n" (raw-text-dos . utf-8-unix)
proc raw-text "\\202\\240\\n" "\202\240\n\202\240\n" (raw-text-unix . utf-8-unix)
proc raw-text "\\343\\201\\202\\n" "\343\201\202\n\343\201\202\n" (raw-text-unix . utf-8-unix)
proc raw-text "\\033$B$\\042\\033(B\\n" "\33$B$\"\33(B\n\33$B$\"\33(B\n" (raw-text-unix . utf-8-unix)
proc raw-text "a\\000\\351" "a\0\351a\0\351" (raw-text . utf-8-unix)
proc raw-text "\\351\\n" "\351\n\351\n" (raw-text-unix . utf-8-unix)
proc raw-text "\\377\\376a\\000" "\377\376a\0\377\376a\0" (raw-text . utf-8-unix)
proc raw-text "a\\r\\nb\\n" "a\15\nb\na\15\nb\n" (raw-text-unix . utf-8-unix)
proc raw-text "\\244\\242\\244" "\244\242\244\244\242\244" (raw-text . utf-8-unix)
proc euc-jp-dos "abc\\n" "abc\nabc\n" (euc-jp-dos . utf-8-unix)
proc euc-jp-dos "\\244\\242\\r\\n" "あ\nあ\n" (euc-jp-dos . utf-8-unix)
proc euc-jp-dos "\\202\\240\\n" "\202\240\n\202\240\n" (euc-jp-dos . utf-8-unix)
proc euc-jp-dos "\\343\\201\\202\\n" "\343\201\202\n\343\201\202\n" (euc-jp-dos . utf-8-unix)
proc euc-jp-dos "\\033$B$\\042\\033(B\\n" "\33$B$\"\33(B\n\33$B$\"\33(B\n" (euc-jp-dos . utf-8-unix)
proc euc-jp-dos "a\\000\\351" "a\0\351a\0\351" (euc-jp-dos . utf-8-unix)
proc euc-jp-dos "\\351\\n" "\351\n\351\n" (euc-jp-dos . utf-8-unix)
proc euc-jp-dos "\\377\\376a\\000" "\377\376a\0\377\376a\0" (euc-jp-dos . utf-8-unix)
proc euc-jp-dos "a\\r\\nb\\n" "a\nb\na\nb\n" (euc-jp-dos . utf-8-unix)
proc euc-jp-dos "\\244\\242\\244" "あい△" (euc-jp-dos . utf-8-unix)
proc nil "abc\\n" "abc\nabc\n" (utf-8-unix . utf-8-unix)
proc nil "\\244\\242\\r\\n" "\244\242\15\n\244\242\15\n" (utf-8-unix . utf-8-unix)
proc nil "\\202\\240\\n" "\202\240\n\202\240\n" (utf-8-unix . utf-8-unix)
proc nil "\\343\\201\\202\\n" "あ\nあ\n" (utf-8-unix . utf-8-unix)
proc nil "\\033$B$\\042\\033(B\\n" "\33$B$\"\33(B\n\33$B$\"\33(B\n" (utf-8-unix . utf-8-unix)
proc nil "a\\000\\351" "a\0\351a\0\351" (utf-8-unix . utf-8-unix)
proc nil "\\351\\n" "\351\n\351\n" (utf-8-unix . utf-8-unix)
proc nil "\\377\\376a\\000" "\377\376a\0\377\376a\0" (utf-8-unix . utf-8-unix)
proc nil "a\\r\\nb\\n" "a\15\nb\na\15\nb\n" (utf-8-unix . utf-8-unix)
proc nil "\\244\\242\\244" "\244\242\244\244\242\244" (utf-8-unix . utf-8-unix)
(japanese-iso-8bit-unix . japanese-iso-8bit-unix) "日本語\n"
(utf-8-unix . iso-2022-jp-unix) "0000000 223 372 226   { 214 352  \\n 033   $   B   F   |   K   \\   8   l\n0000020 033   (   B  \\n\n0000024\n"
"\244\242""あ"arg shift_jis (130 160 10 97)
arg shift_jis (130 160 10 97)
arg shift_jis (130 160 10 97)
arg euc-jp-dos (164 162 13 10 97)
arg euc-jp-dos (164 162 13 10 97)
arg euc-jp-dos (164 162 13 10 97)
arg utf-16 (227 129 130 10 97)
arg utf-16 (254 255 48 66)
arg utf-16 (254 255 48 66)
arg utf-8 (227 129 130 10 97)
arg utf-8 (227 129 130 10 97)
arg utf-8 (227 129 130 10 97)
arg raw-text (227 129 130 10 97)
arg raw-text (227 129 130 10 97)
arg raw-text (227 129 130 10 97)
