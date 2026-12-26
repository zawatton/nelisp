% ok 0
% few (wrong-number-of-arguments #<subr %> 1)
% many (wrong-number-of-arguments #<subr %> 3)
% type (wrong-type-argument integer-or-marker-p "zz")
* ok 1
+ ok 0
- ok 0
/ ok 1
/ few (wrong-number-of-arguments #<subr /> 0)
/ type (wrong-type-argument number-or-marker-p "zz")
/= ok nil
/= few (wrong-number-of-arguments #<subr /=> 1)
/= many (wrong-number-of-arguments #<subr /=> 3)
/= type (wrong-type-argument number-or-marker-p "zz")
1+ ok 2
1+ few (wrong-number-of-arguments #<subr 1+> 0)
1+ many (wrong-number-of-arguments #<subr 1+> 2)
1+ type (wrong-type-argument number-or-marker-p "zz")
1- ok 0
1- few (wrong-number-of-arguments #<subr 1-> 0)
1- many (wrong-number-of-arguments #<subr 1-> 2)
1- type (wrong-type-argument number-or-marker-p "zz")
< ok t
< few (wrong-number-of-arguments #<subr <> 0)
< type t
<= ok t
<= few (wrong-number-of-arguments #<subr <=> 0)
<= type t
= ok t
= few (wrong-number-of-arguments #<subr => 0)
= type t
> ok t
> few (wrong-number-of-arguments #<subr >> 0)
> type t
>= ok t
>= few (wrong-number-of-arguments #<subr >=> 0)
>= type t
acos ok 0.0
acos few (wrong-number-of-arguments #<subr acos> 0)
acos many (wrong-number-of-arguments #<subr acos> 2)
acos type (wrong-type-argument numberp "zz")
alist-get ok nil
alist-get few (wrong-number-of-arguments #<subr alist-get> 1)
alist-get many (wrong-number-of-arguments #<subr alist-get> 6)
alist-get type nil
all-completions ok nil
all-completions few (wrong-number-of-arguments #<subr all-completions> 1)
all-completions many (wrong-number-of-arguments #<subr all-completions> 4)
all-completions type (wrong-type-argument stringp 7)
append ok nil
aref ok 1
aref few (wrong-number-of-arguments #<subr aref> 1)
aref many (wrong-number-of-arguments #<subr aref> 3)
aref type (wrong-type-argument arrayp 7)
arrayp ok nil
arrayp few (wrong-number-of-arguments #<subr arrayp> 0)
arrayp many (wrong-number-of-arguments #<subr arrayp> 2)
arrayp type t
aset ok 1
aset few (wrong-number-of-arguments #<subr aset> 2)
aset many (wrong-number-of-arguments #<subr aset> 4)
aset type (wrong-type-argument arrayp 7)
ash ok 2
ash few (wrong-number-of-arguments #<subr ash> 1)
ash many (wrong-number-of-arguments #<subr ash> 3)
ash type (wrong-type-argument integerp "zz")
asin ok 1.5707963267948966
asin few (wrong-number-of-arguments #<subr asin> 0)
asin many (wrong-number-of-arguments #<subr asin> 2)
asin type (wrong-type-argument numberp "zz")
assoc-string ok nil
assoc-string few (wrong-number-of-arguments #<subr assoc-string> 1)
assoc-string many (wrong-number-of-arguments #<subr assoc-string> 4)
assoc-string type nil
assq ok nil
assq few (wrong-number-of-arguments #<subr assq> 1)
assq many (wrong-number-of-arguments #<subr assq> 3)
assq type nil
atan ok 0.7853981633974483
atan few (wrong-number-of-arguments #<subr atan> 0)
atan many (wrong-number-of-arguments #<subr atan> 3)
atan type (wrong-type-argument numberp "zz")
atom ok t
atom few (wrong-number-of-arguments #<subr atom> 0)
atom many (wrong-number-of-arguments #<subr atom> 2)
atom type t
bare-symbol ok car
bare-symbol few (wrong-number-of-arguments #<subr bare-symbol> 0)
bare-symbol many (wrong-number-of-arguments #<subr bare-symbol> 2)
bare-symbol type (wrong-type-argument (symbolp symbol-with-pos-p) "zz")
bool-vector ok #&0""
bool-vector-p ok nil
bool-vector-p few (wrong-number-of-arguments #<subr bool-vector-p> 0)
bool-vector-p many (wrong-number-of-arguments #<subr bool-vector-p> 2)
bool-vector-p type nil
boundp ok nil
boundp few (wrong-number-of-arguments #<subr boundp> 0)
boundp many (wrong-number-of-arguments #<subr boundp> 2)
boundp type (wrong-type-argument symbolp "zz")
buffer-substring ok ""
buffer-substring few (wrong-number-of-arguments #<subr buffer-substring> 1)
buffer-substring many (wrong-number-of-arguments #<subr buffer-substring> 3)
buffer-substring type (wrong-type-argument integer-or-marker-p "zz")
buffer-substring-no-properties ok ""
buffer-substring-no-properties few (wrong-number-of-arguments #<subr buffer-substring-no-properties> 1)
buffer-substring-no-properties many (wrong-number-of-arguments #<subr buffer-substring-no-properties> 3)
buffer-substring-no-properties type (wrong-type-argument integer-or-marker-p "zz")
bufferp ok nil
bufferp few (wrong-number-of-arguments #<subr bufferp> 0)
bufferp many (wrong-number-of-arguments #<subr bufferp> 2)
bufferp type nil
butlast ok (1)
butlast few (wrong-number-of-arguments #<subr butlast> 0)
butlast many (wrong-number-of-arguments #<subr butlast> 3)
butlast type (wrong-type-argument listp "zz")
byte-code-function-p ok nil
byte-code-function-p few (wrong-number-of-arguments #<subr byte-code-function-p> 0)
byte-code-function-p many (wrong-number-of-arguments #<subr byte-code-function-p> 2)
byte-code-function-p type nil
car ok 1
car few (wrong-number-of-arguments #<subr car> 0)
car many (wrong-number-of-arguments #<subr car> 2)
car type (wrong-type-argument listp "zz")
cdr ok (2)
cdr few (wrong-number-of-arguments #<subr cdr> 0)
cdr many (wrong-number-of-arguments #<subr cdr> 2)
cdr type (wrong-type-argument listp "zz")
ceiling ok 1
ceiling few (wrong-number-of-arguments #<subr ceiling> 0)
ceiling many (wrong-number-of-arguments #<subr ceiling> 3)
ceiling type (wrong-type-argument numberp "zz")
char-table-p ok nil
char-table-p few (wrong-number-of-arguments #<subr char-table-p> 0)
char-table-p many (wrong-number-of-arguments #<subr char-table-p> 2)
char-table-p type nil
char-to-string ok ""
char-to-string few (wrong-number-of-arguments #<subr char-to-string> 0)
char-to-string many (wrong-number-of-arguments #<subr char-to-string> 2)
char-to-string type (wrong-type-argument characterp "zz")
concat ok ""
cons ok (1 . 1)
cons few (1)
cons many (wrong-number-of-arguments #<subr cons> 3)
cons type ("zz" . 1)
consp ok nil
consp few (wrong-number-of-arguments #<subr consp> 0)
consp many (wrong-number-of-arguments #<subr consp> 2)
consp type nil
copy-sequence ok "a"
copy-sequence few (wrong-number-of-arguments #<subr copy-sequence> 0)
copy-sequence many (wrong-number-of-arguments #<subr copy-sequence> 2)
copy-sequence type (wrong-type-argument sequencep 7)
cos ok 0.5403023058681398
cos few (wrong-number-of-arguments #<subr cos> 0)
cos many (wrong-number-of-arguments #<subr cos> 2)
cos type (wrong-type-argument numberp "zz")
elt ok 1
elt few (wrong-number-of-arguments #<subr elt> 1)
elt many (wrong-number-of-arguments #<subr elt> 3)
elt type (wrong-type-argument sequencep 7)
eq ok t
eq few (wrong-number-of-arguments #<subr eq> 1)
eq many (wrong-number-of-arguments #<subr eq> 3)
eq type nil
equal ok t
equal few (wrong-number-of-arguments #<subr equal> 1)
equal many (wrong-number-of-arguments #<subr equal> 3)
equal type nil
exp ok 2.718281828459045
exp few (wrong-number-of-arguments #<subr exp> 0)
exp many (wrong-number-of-arguments #<subr exp> 2)
exp type (wrong-type-argument numberp "zz")
fboundp ok t
fboundp few (wrong-number-of-arguments #<subr fboundp> 0)
fboundp many (wrong-number-of-arguments #<subr fboundp> 2)
fboundp type (wrong-type-argument symbolp "zz")
fceiling ok 2.0
fceiling few (wrong-number-of-arguments #<subr fceiling> 0)
fceiling many (wrong-number-of-arguments #<subr fceiling> 2)
fceiling type (wrong-type-argument floatp "zz")
ffloor ok 1.0
ffloor few (wrong-number-of-arguments #<subr ffloor> 0)
ffloor many (wrong-number-of-arguments #<subr ffloor> 2)
ffloor type (wrong-type-argument floatp "zz")
file-name-directory ok nil
file-name-directory few (wrong-number-of-arguments #<subr file-name-directory> 0)
file-name-directory many (wrong-number-of-arguments #<subr file-name-directory> 2)
file-name-directory type (wrong-type-argument stringp 7)
file-name-nondirectory ok "a"
file-name-nondirectory few (wrong-number-of-arguments #<subr file-name-nondirectory> 0)
file-name-nondirectory many (wrong-number-of-arguments #<subr file-name-nondirectory> 2)
file-name-nondirectory type (wrong-type-argument stringp 7)
float ok 1.0
float few (wrong-number-of-arguments #<subr float> 0)
float many (wrong-number-of-arguments #<subr float> 2)
float type (wrong-type-argument numberp "zz")
floatp ok nil
floatp few (wrong-number-of-arguments #<subr floatp> 0)
floatp many (wrong-number-of-arguments #<subr floatp> 2)
floatp type nil
floor ok 1
floor few (wrong-number-of-arguments #<subr floor> 0)
floor many (wrong-number-of-arguments #<subr floor> 3)
floor type (wrong-type-argument numberp "zz")
format ok "a"
format few (wrong-number-of-arguments #<subr format> 0)
format type (wrong-type-argument stringp 7)
forward-word ok t
forward-word many (wrong-number-of-arguments #<subr forward-word> 2)
fround ok 2.0
fround few (wrong-number-of-arguments #<subr fround> 0)
fround many (wrong-number-of-arguments #<subr fround> 2)
fround type (wrong-type-argument floatp "zz")
ftruncate ok 1.0
ftruncate few (wrong-number-of-arguments #<subr ftruncate> 0)
ftruncate many (wrong-number-of-arguments #<subr ftruncate> 2)
ftruncate type (wrong-type-argument floatp "zz")
functionp ok nil
functionp few (wrong-number-of-arguments #<subr functionp> 0)
functionp many (wrong-number-of-arguments #<subr functionp> 2)
functionp type nil
gethash ok nil
gethash few (wrong-number-of-arguments #<subr gethash> 1)
gethash many (wrong-number-of-arguments #<subr gethash> 4)
gethash type nil
hash-table-count ok 0
hash-table-count few (wrong-number-of-arguments #<subr hash-table-count> 0)
hash-table-count many (wrong-number-of-arguments #<subr hash-table-count> 2)
hash-table-count type (wrong-type-argument hash-table-p "zz")
hash-table-p ok nil
hash-table-p few (wrong-number-of-arguments #<subr hash-table-p> 0)
hash-table-p many (wrong-number-of-arguments #<subr hash-table-p> 2)
hash-table-p type nil
integerp ok t
integerp few (wrong-number-of-arguments #<subr integerp> 0)
integerp many (wrong-number-of-arguments #<subr integerp> 2)
integerp type nil
last ok 1
last few (wrong-number-of-arguments #<subr last> 0)
last many (wrong-number-of-arguments #<subr last> 3)
last type "zz"
length ok 2
length few (wrong-number-of-arguments #<subr length> 0)
length many (wrong-number-of-arguments #<subr length> 2)
length type (wrong-type-argument sequencep 7)
listp ok nil
listp few (wrong-number-of-arguments #<subr listp> 0)
listp many (wrong-number-of-arguments #<subr listp> 2)
listp type nil
log ok 0.0
log few (wrong-number-of-arguments #<subr log> 0)
log many (wrong-number-of-arguments #<subr log> 3)
log type (wrong-type-argument numberp "zz")
logand ok -1
logb ok 0
logb few (wrong-number-of-arguments #<subr logb> 0)
logb many (wrong-number-of-arguments #<subr logb> 2)
logb type (wrong-type-argument numberp "zz")
logior ok 0
lognot ok -2
lognot few (wrong-number-of-arguments #<subr lognot> 0)
lognot many (wrong-number-of-arguments #<subr lognot> 2)
lognot type (wrong-type-argument integerp "zz")
logxor ok 0
make-bool-vector ok #&1""
make-bool-vector few (wrong-number-of-arguments #<subr make-bool-vector> 1)
make-bool-vector many (wrong-number-of-arguments #<subr make-bool-vector> 3)
make-bool-vector type (wrong-type-argument wholenump "zz")
make-byte-code ok #[1 "a" [1 2] 1]
make-byte-code few (wrong-number-of-arguments #<subr make-byte-code> 3)
make-byte-code type (error "Invalid byte-code object")
make-char-table ok #^[nil nil car nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil]
make-char-table few (wrong-number-of-arguments #<subr make-char-table> 0)
make-char-table many (wrong-number-of-arguments #<subr make-char-table> 3)
make-char-table type (wrong-type-argument symbolp "zz")
make-hash-table ok #s(hash-table)
make-record ok #s(1 1)
make-record few (wrong-number-of-arguments #<subr make-record> 2)
make-record many (wrong-number-of-arguments #<subr make-record> 4)
make-record type #s("zz" 1)
make-string ok ""
make-string few (wrong-number-of-arguments #<subr make-string> 1)
make-string many (wrong-number-of-arguments #<subr make-string> 4)
make-string type (wrong-type-argument wholenump "zz")
make-symbol ok a\
make-symbol few (wrong-number-of-arguments #<subr make-symbol> 0)
make-symbol many (wrong-number-of-arguments #<subr make-symbol> 2)
make-symbol type (wrong-type-argument stringp 7)
make-vector ok [1]
make-vector few (wrong-number-of-arguments #<subr make-vector> 1)
make-vector many (wrong-number-of-arguments #<subr make-vector> 3)
make-vector type (wrong-type-argument wholenump "zz")
markerp ok nil
markerp few (wrong-number-of-arguments #<subr markerp> 0)
markerp many (wrong-number-of-arguments #<subr markerp> 2)
markerp type nil
match-beginning ok nil
match-beginning few (wrong-number-of-arguments #<subr match-beginning> 0)
match-beginning many (wrong-number-of-arguments #<subr match-beginning> 2)
match-beginning type (wrong-type-argument fixnump "zz")
match-end ok nil
match-end few (wrong-number-of-arguments #<subr match-end> 0)
match-end many (wrong-number-of-arguments #<subr match-end> 2)
match-end type (wrong-type-argument fixnump "zz")
max ok 1
max few (wrong-number-of-arguments #<subr max> 0)
max type (wrong-type-argument number-or-marker-p "zz")
member ok (1 2)
member few (wrong-number-of-arguments #<subr member> 1)
member many (wrong-number-of-arguments #<subr member> 3)
member type nil
memq ok (1 2)
memq few (wrong-number-of-arguments #<subr memq> 1)
memq many (wrong-number-of-arguments #<subr memq> 3)
memq type nil
min ok 1
min few (wrong-number-of-arguments #<subr min> 0)
min type (wrong-type-argument number-or-marker-p "zz")
mod ok 0
mod few (wrong-number-of-arguments #<subr mod> 1)
mod many (wrong-number-of-arguments #<subr mod> 3)
mod type (wrong-type-argument number-or-marker-p "zz")
multibyte-string-p ok nil
multibyte-string-p few (wrong-number-of-arguments #<subr multibyte-string-p> 0)
multibyte-string-p many (wrong-number-of-arguments #<subr multibyte-string-p> 2)
multibyte-string-p type nil
natnump ok t
natnump few (wrong-number-of-arguments #<subr natnump> 0)
natnump many (wrong-number-of-arguments #<subr natnump> 2)
natnump type nil
nlistp ok t
nlistp few (wrong-number-of-arguments #<subr nlistp> 0)
nlistp many (wrong-number-of-arguments #<subr nlistp> 2)
nlistp type t
nth ok 2
nth few (wrong-number-of-arguments #<subr nth> 1)
nth many (wrong-number-of-arguments #<subr nth> 3)
nth type (wrong-type-argument integerp "zz")
nthcdr ok (2)
nthcdr few (wrong-number-of-arguments #<subr nthcdr> 1)
nthcdr many (wrong-number-of-arguments #<subr nthcdr> 3)
nthcdr type (wrong-type-argument integerp "zz")
null ok nil
null few (wrong-number-of-arguments #<subr null> 0)
null many (wrong-number-of-arguments #<subr null> 2)
null type nil
number-to-string ok "1"
number-to-string few (wrong-number-of-arguments #<subr number-to-string> 0)
number-to-string many (wrong-number-of-arguments #<subr number-to-string> 2)
number-to-string type (wrong-type-argument numberp "zz")
numberp ok t
numberp few (wrong-number-of-arguments #<subr numberp> 0)
numberp many (wrong-number-of-arguments #<subr numberp> 2)
numberp type nil
obarrayp ok nil
obarrayp few (wrong-number-of-arguments #<subr obarrayp> 0)
obarrayp many (wrong-number-of-arguments #<subr obarrayp> 2)
obarrayp type nil
plist-get ok nil
plist-get few (wrong-number-of-arguments #<subr plist-get> 1)
plist-get many (wrong-number-of-arguments #<subr plist-get> 4)
plist-get type nil
puthash ok 1
puthash few (wrong-number-of-arguments #<subr puthash> 2)
puthash many (wrong-number-of-arguments #<subr puthash> 4)
puthash type 1
rassoc ok nil
rassoc few (wrong-number-of-arguments #<subr rassoc> 1)
rassoc many (wrong-number-of-arguments #<subr rassoc> 3)
rassoc type nil
rassq ok nil
rassq few (wrong-number-of-arguments #<subr rassq> 1)
rassq many (wrong-number-of-arguments #<subr rassq> 3)
rassq type nil
record ok #s(1)
record few (wrong-number-of-arguments #<subr record> 0)
record type #s("zz")
recordp ok nil
recordp few (wrong-number-of-arguments #<subr recordp> 0)
recordp many (wrong-number-of-arguments #<subr recordp> 2)
recordp type nil
remhash ok nil
remhash few (wrong-number-of-arguments #<subr remhash> 1)
remhash many (wrong-number-of-arguments #<subr remhash> 3)
remhash type nil
run-hook-with-args ok nil
run-hook-with-args few (wrong-number-of-arguments #<subr run-hook-with-args> 0)
run-hook-with-args type (wrong-type-argument symbolp "zz")
run-hook-with-args-until-failure ok t
run-hook-with-args-until-failure few (wrong-number-of-arguments #<subr run-hook-with-args-until-failure> 0)
run-hook-with-args-until-failure type (wrong-type-argument symbolp "zz")
run-hook-with-args-until-success ok nil
run-hook-with-args-until-success few (wrong-number-of-arguments #<subr run-hook-with-args-until-success> 0)
run-hook-with-args-until-success type (wrong-type-argument symbolp "zz")
run-hooks ok nil
sequencep ok nil
sequencep few (wrong-number-of-arguments #<subr sequencep> 0)
sequencep many (wrong-number-of-arguments #<subr sequencep> 2)
sequencep type t
sin ok 0.8414709848078965
sin few (wrong-number-of-arguments #<subr sin> 0)
sin many (wrong-number-of-arguments #<subr sin> 2)
sin type (wrong-type-argument numberp "zz")
special-form-p ok nil
special-form-p few (wrong-number-of-arguments #<subr special-form-p> 0)
special-form-p many (wrong-number-of-arguments #<subr special-form-p> 2)
special-form-p type nil
sqrt ok 1.0
sqrt few (wrong-number-of-arguments #<subr sqrt> 0)
sqrt many (wrong-number-of-arguments #<subr sqrt> 2)
sqrt type (wrong-type-argument numberp "zz")
string-as-multibyte ok "a"
string-as-multibyte few (wrong-number-of-arguments #<subr string-as-multibyte> 0)
string-as-multibyte many (wrong-number-of-arguments #<subr string-as-multibyte> 2)
string-as-multibyte type (wrong-type-argument stringp 7)
string-as-unibyte ok "a"
string-as-unibyte few (wrong-number-of-arguments #<subr string-as-unibyte> 0)
string-as-unibyte many (wrong-number-of-arguments #<subr string-as-unibyte> 2)
string-as-unibyte type (wrong-type-argument stringp 7)
string-bytes ok 2
string-bytes few (wrong-number-of-arguments #<subr string-bytes> 0)
string-bytes many (wrong-number-of-arguments #<subr string-bytes> 2)
string-bytes type (wrong-type-argument stringp 7)
string-make-multibyte ok "a"
string-make-multibyte few (wrong-number-of-arguments #<subr string-make-multibyte> 0)
string-make-multibyte many (wrong-number-of-arguments #<subr string-make-multibyte> 2)
string-make-multibyte type (wrong-type-argument stringp 7)
string-make-unibyte ok "a"
string-make-unibyte few (wrong-number-of-arguments #<subr string-make-unibyte> 0)
string-make-unibyte many (wrong-number-of-arguments #<subr string-make-unibyte> 2)
string-make-unibyte type (wrong-type-argument stringp 7)
string-to-char ok 97
string-to-char few (wrong-number-of-arguments #<subr string-to-char> 0)
string-to-char many (wrong-number-of-arguments #<subr string-to-char> 2)
string-to-char type (wrong-type-argument stringp 7)
string-to-multibyte ok "a"
string-to-multibyte few (wrong-number-of-arguments #<subr string-to-multibyte> 0)
string-to-multibyte many (wrong-number-of-arguments #<subr string-to-multibyte> 2)
string-to-multibyte type (wrong-type-argument stringp 7)
string-to-number ok 0
string-to-number few (wrong-number-of-arguments #<subr string-to-number> 0)
string-to-number many (wrong-number-of-arguments #<subr string-to-number> 3)
string-to-number type (wrong-type-argument stringp 7)
string-to-unibyte ok "a"
string-to-unibyte few (wrong-number-of-arguments #<subr string-to-unibyte> 0)
string-to-unibyte many (wrong-number-of-arguments #<subr string-to-unibyte> 2)
string-to-unibyte type (wrong-type-argument stringp 7)
stringp ok nil
stringp few (wrong-number-of-arguments #<subr stringp> 0)
stringp many (wrong-number-of-arguments #<subr stringp> 2)
stringp type t
subrp ok nil
subrp few (wrong-number-of-arguments #<subr subrp> 0)
subrp many (wrong-number-of-arguments #<subr subrp> 2)
subrp type nil
substring ok "a"
substring few (wrong-number-of-arguments #<subr substring> 0)
substring many (wrong-number-of-arguments #<subr substring> 4)
substring type (wrong-type-argument arrayp 7)
symbol-name ok "car"
symbol-name few (wrong-number-of-arguments #<subr symbol-name> 0)
symbol-name many (wrong-number-of-arguments #<subr symbol-name> 2)
symbol-name type (wrong-type-argument symbolp "zz")
symbol-value ok nil
symbol-value few (wrong-number-of-arguments #<subr symbol-value> 0)
symbol-value many (wrong-number-of-arguments #<subr symbol-value> 2)
symbol-value type (wrong-type-argument symbolp "zz")
symbol-with-pos-p ok nil
symbol-with-pos-p few (wrong-number-of-arguments #<subr symbol-with-pos-p> 0)
symbol-with-pos-p many (wrong-number-of-arguments #<subr symbol-with-pos-p> 2)
symbol-with-pos-p type nil
symbolp ok nil
symbolp few (wrong-number-of-arguments #<subr symbolp> 0)
symbolp many (wrong-number-of-arguments #<subr symbolp> 2)
symbolp type nil
tan ok 1.5574077246549023
tan few (wrong-number-of-arguments #<subr tan> 0)
tan many (wrong-number-of-arguments #<subr tan> 2)
tan type (wrong-type-argument numberp "zz")
test-completion ok nil
test-completion few (wrong-number-of-arguments #<subr test-completion> 1)
test-completion many (wrong-number-of-arguments #<subr test-completion> 4)
test-completion type (wrong-type-argument stringp 7)
truncate ok 1
truncate few (wrong-number-of-arguments #<subr truncate> 0)
truncate many (wrong-number-of-arguments #<subr truncate> 3)
truncate type (wrong-type-argument numberp "zz")
try-completion ok nil
try-completion few (wrong-number-of-arguments #<subr try-completion> 1)
try-completion many (wrong-number-of-arguments #<subr try-completion> 4)
try-completion type (wrong-type-argument stringp 7)
type-of ok integer
type-of few (wrong-number-of-arguments #<subr type-of> 0)
type-of many (wrong-number-of-arguments #<subr type-of> 2)
type-of type string
unibyte-string ok ""
vector ok []
vectorp ok nil
vectorp few (wrong-number-of-arguments #<subr vectorp> 0)
vectorp many (wrong-number-of-arguments #<subr vectorp> 2)
vectorp type nil
zerop ok nil
zerop few (wrong-number-of-arguments #<subr zerop> 0)
zerop many (wrong-number-of-arguments #<subr zerop> 2)
zerop type (wrong-type-argument number-or-marker-p "zz")
char-table-subtype ok ws-type
char-table-parent ok nil
char-table-range ok 100
set-char-table-range ok 5
char-table-extra-slot ok 100
set-char-table-extra-slot ok 3
set-char-table-parent ok t
compare-strings ok t
make-closure ok t
