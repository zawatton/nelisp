== python.py python-mode
lines 361 361
changed 0
== js.js js-mode
lines 172 172
15 "    return /[/]/.test ('/')     // (bug#19397)"
29 "	1, 2,"
30 "	3, 4"
35 "    return 7;"
40 "    return 2;"
45 "    2;"
47 "    3;"
51 "    case: 'zzzz',"
52 "    default: 'donkey',"
53 "    tee: 'ornery'"
60 "    function() {"
61 "	for (;;) {"
62 "	}"
63 "    },"
64 "    function(){},"
68 "    !=b"
69 "    !==b"
73 "    c"
79 "    .qux();"
87 "    * x() {"
88 "	return 1"
89 "	    * a(2);"
90 "    }"
92 "    *[Symbol.iterator]() {"
93 "	yield \"Foo\";"
94 "	yield \"Bar\";"
95 "    }"
99 "    1"
101 "    2"
104 "    .find()"
105 "    .catch((err) => {"
106 "	return 2;"
107 "    })"
108 "    .then((num) => {"
109 "	console.log(num);"
110 "    });"
113 "    ...iterableObj,"
114 "    4,"
115 "    5"
119 "    -1, 2,"
120 "    -3, 4 +"
121 "	-5"
127 "    do_something();"
136 "    isSet"
137 "	? (isEmpty ? 2 : 3)"
138 "	: 4"
143 "    \"string arg1\","
144 "    /abc/"
149 "    a : `"
156 "    very"
158 "    baz"
160 "    snorf"
165 "    val"
changed 53
== js-chain.js js-mode
lines 30 30
3 "    .zzz;"
7 "    .zzz;"
11 "    .zzz;"
15 "                      .zzz);"
changed 4
== sh.sh sh-mode
lines 199 199
changed 0
== perl.pl perl-mode
lines 114 114
92 " s:abc:def:g;  # FIXME: the initial s is fontified like a label, and indented"
100 "/lmn/rst/g; # and this is the actual regular expression"
changed 2

