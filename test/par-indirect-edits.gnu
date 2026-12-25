delete-char-back nil nil base ok: "ab dd ef
gh ij
ba z" 3 | "ab dd ef
gh ij
ba z" 5
delete-char-kill nil nil base ok: "ab cdd ef
gh ij
ba z" 5 | "ab cdd ef
gh ij
ba z" 6
delete-region nil nil base ok: "ab dd ef
gh ij
ba z" 3 | "ab dd ef
gh ij
ba z" 5
insert nil nil base ok: "ab cxyz dd ef
gh ij
ba z" 8 | "ab cxyz dd ef
gh ij
ba z" 10
before-markers nil nil base ok: "ab cxy dd ef
gh ij
ba z" 7 | "ab cxy dd ef
gh ij
ba z" 9
bytecode nil nil base ok: "ab  dd ef
gh ij
ba z" 4 | "ab  dd ef
gh ij
ba z" 6
insert-char-inherit nil nil base ok: "ab cyyy dd ef
gh ij
ba z" 8 | "ab cyyy dd ef
gh ij
ba z" 10
insert-byte nil nil base ok: "ab cAA dd ef
gh ij
ba z" 7 | "ab cAA dd ef
gh ij
ba z" 9
downcase nil nil base ok: "azzb c dd ef
gh ij
ba z" 4 | "azzb c dd ef
gh ij
ba z" 9
downcase-word nil nil base ok: "ab cqq dd ef
gh ij
ba z" 7 | "ab cqq dd ef
gh ij
ba z" 9
capitalize nil nil base ok: "Ab C Dd Ef
Gh Ij
Ba Z" 5 | "Ab C Dd Ef
Gh Ij
Ba Z" 7
capitalize-word nil nil base ok: "ab c Dd ef
gh ij
ba z" 8 | "ab c Dd ef
gh ij
ba z" 7
initials nil nil base ok: "Ab C Dd Ef
Gh Ij
Ba Z" 5 | "Ab C Dd Ef
Gh Ij
Ba Z" 7
base64 nil nil base ok: "XYZab c dd ef
gh ij
ba z" 4 | "XYZab c dd ef
gh ij
ba z" 10
file nil nil base ok: "ab cfrom-file
 dd ef
gh ij
ba z" 5 | "ab cfrom-file
 dd ef
gh ij
ba z" 17
insert-char nil nil base ok: "ab czz dd ef
gh ij
ba z" 7 | "ab czz dd ef
gh ij
ba z" 9
self-insert nil nil base ok: "ab cz dd ef
gh ij
ba z" 6 | "ab cz dd ef
gh ij
ba z" 8
kill-line nil nil base ok: "ab c
gh ij
ba z" 5 | "ab c
gh ij
ba z" 5
kill-word nil nil base ok: "ab c ef
gh ij
ba z" 5 | "ab c ef
gh ij
ba z" 5
backspace nil nil base ok: "ab  dd ef
gh ij
ba z" 4 | "ab  dd ef
gh ij
ba z" 6
upcase nil nil base ok: "AB C DD EF
GH IJ
BA Z" 5 | "AB C DD EF
GH IJ
BA Z" 7
upcase-word nil nil base ok: "ab c DD ef
gh ij
ba z" 8 | "ab c DD ef
gh ij
ba z" 7
subst nil nil base ok: "ab C dd ef
gh ij
ba z" 5 | "ab C dd ef
gh ij
ba z" 7
translate nil nil base ok: "ab c DD ef
gh ij
ba z" 5 | "ab c DD ef
gh ij
ba z" -
transpose nil nil base ok: "ab  cdd ef
gh ij
ba z" 6 | "ab  cdd ef
gh ij
ba z" 7
transpose-regions nil nil base ok: "a d cbd ef
gh ij
ba z" 2 | "a d cbd ef
gh ij
ba z" -
replace-match nil nil base ok: "ab XYZ ef
gh ij
ba z" 7 | "ab XYZ ef
gh ij
ba z" 4
extract nil nil base ok: "abdd ef
gh ij
ba z" 3 | "abdd ef
gh ij
ba z" 4
ins-buf nil nil base ok: "ab cSRC dd ef
gh ij
ba z" 8 | "ab cSRC dd ef
gh ij
ba z" 10
inherit nil nil base ok: "ab cq dd ef
gh ij
ba z" 6 | "ab cq dd ef
gh ij
ba z" 8
markers nil nil base ok: "ab cm dd ef
gh ij
ba z" 6 | "ab cm dd ef
gh ij
ba z" 8
dhs nil nil base ok: "ab cdd ef
gh ij
ba z" 5 | "ab cdd ef
gh ij
ba z" 6
just-one nil nil base ok: "ab c dd ef
gh ij
ba z" 6 | "ab c dd ef
gh ij
ba z" 7
newline nil nil base ok: "ab c
 dd ef
gh ij
ba z" 6 | "ab c
 dd ef
gh ij
ba z" 8
indent nil nil base ok: "ab c	     dd ef
gh ij
ba z" 10 | "ab c	     dd ef
gh ij
ba z" 12
zap nil nil base ok: "ab ch ij
ba z" 5 | "ab ch ij
ba z" 5
undo nil nil base ok: "ab cU dd ef
gh ij
ba z" 6 | "ab cU dd ef
gh ij
ba z" 8
sort nil nil base ok: "ab c dd ef
ba z
gh ij" 1 | "ab c dd ef
ba z
gh ij" 1
fill nil nil base ok: "ab c
dd ef
gh ij
ba z" 5 | "ab c
dd ef
gh ij
ba z" -
replace-buf nil nil base ok: "new dd ef
gh ij
ba z" 4 | "new dd ef
gh ij
ba z" -
del-dup nil nil base ok: "ab cd ef
gh ij
ba z" 5 | "ab cd ef
gh ij
ba z" 5
erase nil nil base ok: "" 1 | "" 1
delete-char-back nil nil ind ok: "ab cd ef
gh ij
ba z" 5 | "ab cd ef
gh ij
ba z" 5
delete-char-kill nil nil ind ok: "ab c d ef
gh ij
ba z" 5 | "ab c d ef
gh ij
ba z" 7
delete-region nil nil ind ok: "ab dd ef
gh ij
ba z" 3 | "ab dd ef
gh ij
ba z" 5
insert nil nil ind ok: "ab c dxyzd ef
gh ij
ba z" 5 | "ab c dxyzd ef
gh ij
ba z" 10
before-markers nil nil ind ok: "ab c dxyd ef
gh ij
ba z" 5 | "ab c dxyd ef
gh ij
ba z" 9
bytecode nil nil ind ok: "ab c d ef
gh ij
ba z" 5 | "ab c d ef
gh ij
ba z" 6
insert-char-inherit nil nil ind ok: "ab c dyyyd ef
gh ij
ba z" 5 | "ab c dyyyd ef
gh ij
ba z" 10
insert-byte nil nil ind ok: "ab c dAAd ef
gh ij
ba z" 5 | "ab c dAAd ef
gh ij
ba z" 9
downcase nil nil ind ok: "azzb c dd ef
gh ij
ba z" 7 | "azzb c dd ef
gh ij
ba z" 4
downcase-word nil nil ind ok: "ab c dqqd ef
gh ij
ba z" 5 | "ab c dqqd ef
gh ij
ba z" 10
capitalize nil nil ind ok: "Ab C Dd Ef
Gh Ij
Ba Z" 5 | "Ab C Dd Ef
Gh Ij
Ba Z" 7
capitalize-word nil nil ind ok: "ab c dD ef
gh ij
ba z" 5 | "ab c dD ef
gh ij
ba z" 8
initials nil nil ind ok: "Ab C Dd Ef
Gh Ij
Ba Z" 5 | "Ab C Dd Ef
Gh Ij
Ba Z" 7
base64 nil nil ind ok: "XYZab c dd ef
gh ij
ba z" 8 | "XYZab c dd ef
gh ij
ba z" 4
file nil nil ind ok: "ab c dfrom-file
d ef
gh ij
ba z" 5 | "ab c dfrom-file
d ef
gh ij
ba z" 7
insert-char nil nil ind ok: "ab c dzzd ef
gh ij
ba z" 5 | "ab c dzzd ef
gh ij
ba z" 9
self-insert nil nil ind ok: "ab c dzd ef
gh ij
ba z" 5 | "ab c dzd ef
gh ij
ba z" 8
kill-line nil nil ind ok: "ab c d
gh ij
ba z" 5 | "ab c d
gh ij
ba z" 7
kill-word nil nil ind ok: "ab c d ef
gh ij
ba z" 5 | "ab c d ef
gh ij
ba z" 7
backspace nil nil ind ok: "ab c d ef
gh ij
ba z" 5 | "ab c d ef
gh ij
ba z" 6
upcase nil nil ind ok: "AB C DD EF
GH IJ
BA Z" 5 | "AB C DD EF
GH IJ
BA Z" 7
upcase-word nil nil ind ok: "ab c dD ef
gh ij
ba z" 5 | "ab c dD ef
gh ij
ba z" 8
subst nil nil ind ok: "ab C dd ef
gh ij
ba z" 5 | "ab C dd ef
gh ij
ba z" 7
translate nil nil ind ok: "ab c DD ef
gh ij
ba z" - | "ab c DD ef
gh ij
ba z" 7
transpose nil nil ind ok: "ab c dd ef
gh ij
ba z" 5 | "ab c dd ef
gh ij
ba z" 8
transpose-regions nil nil ind ok: "a d cbd ef
gh ij
ba z" - | "a d cbd ef
gh ij
ba z" 7
replace-match nil nil ind ok: "ab XYZ ef
gh ij
ba z" 4 | "ab XYZ ef
gh ij
ba z" 7
extract nil nil ind ok: "abdd ef
gh ij
ba z" 3 | "abdd ef
gh ij
ba z" 4
ins-buf nil nil ind ok: "ab c dSRCd ef
gh ij
ba z" 5 | "ab c dSRCd ef
gh ij
ba z" 10
inherit nil nil ind ok: "ab c dqd ef
gh ij
ba z" 5 | "ab c dqd ef
gh ij
ba z" 8
markers nil nil ind ok: "ab c dmd ef
gh ij
ba z" 5 | "ab c dmd ef
gh ij
ba z" 8
dhs nil nil ind ok: "ab c dd ef
gh ij
ba z" 5 | "ab c dd ef
gh ij
ba z" 7
just-one nil nil ind ok: "ab c d d ef
gh ij
ba z" 5 | "ab c d d ef
gh ij
ba z" 8
newline nil nil ind ok: "ab c d
d ef
gh ij
ba z" 5 | "ab c d
d ef
gh ij
ba z" 8
indent nil nil ind ok: "ab c d	    d ef
gh ij
ba z" 5 | "ab c d	    d ef
gh ij
ba z" 12
zap nil nil ind ok: "ab c dh ij
ba z" 5 | "ab c dh ij
ba z" 7
undo nil nil ind ok: "ab c dUd ef
gh ij
ba z" 5 | "ab c dUd ef
gh ij
ba z" 8
sort nil nil ind ok: "ab c dd ef
ba z
gh ij" 1 | "ab c dd ef
ba z
gh ij" 1
fill nil nil ind ok: "ab c
dd ef
gh ij
ba z" - | "ab c
dd ef
gh ij
ba z" 7
replace-buf nil nil ind ok: "new dd ef
gh ij
ba z" - | "new dd ef
gh ij
ba z" 6
del-dup nil nil ind ok: "ab c def
gh ij
ba z" 5 | "ab c def
gh ij
ba z" 7
erase nil nil ind ok: "" 1 | "" 1
delete-char-back nil t base ok: "ab dd ef
gh ij
ba z" 3 | "ab dd ef
gh ij
ba z" 5
delete-char-kill nil t base ok: "ab cdd ef
gh ij
ba z" 5 | "ab cdd ef
gh ij
ba z" 6
delete-region nil t base ok: "ab dd ef
gh ij
ba z" 3 | "ab dd ef
gh ij
ba z" 5
insert nil t base ok: "ab cxyz dd ef
gh ij
ba z" 8 | "ab cxyz dd ef
gh ij
ba z" 10
before-markers nil t base ok: "ab cxy dd ef
gh ij
ba z" 7 | "ab cxy dd ef
gh ij
ba z" 9
bytecode nil t base ok: "ab  dd ef
gh ij
ba z" 4 | "ab  dd ef
gh ij
ba z" 6
insert-char-inherit nil t base ok: "ab cyyy dd ef
gh ij
ba z" 8 | "ab cyyy dd ef
gh ij
ba z" 10
insert-byte nil t base ok: "ab cAA dd ef
gh ij
ba z" 7 | "ab cAA dd ef
gh ij
ba z" 9
downcase nil t base ok: "azzb c dd ef
gh ij
ba z" 4 | "azzb c dd ef
gh ij
ba z" 9
downcase-word nil t base ok: "ab cqq dd ef
gh ij
ba z" 7 | "ab cqq dd ef
gh ij
ba z" 9
capitalize nil t base ok: "Ab C Dd Ef
Gh Ij
Ba Z" 5 | "Ab C Dd Ef
Gh Ij
Ba Z" 7
capitalize-word nil t base ok: "ab c Dd ef
gh ij
ba z" 8 | "ab c Dd ef
gh ij
ba z" 7
initials nil t base ok: "Ab C Dd Ef
Gh Ij
Ba Z" 5 | "Ab C Dd Ef
Gh Ij
Ba Z" 7
base64 nil t base ok: "XYZab c dd ef
gh ij
ba z" 4 | "XYZab c dd ef
gh ij
ba z" 10
file nil t base ok: "ab cfrom-file
 dd ef
gh ij
ba z" 5 | "ab cfrom-file
 dd ef
gh ij
ba z" 17
insert-char nil t base ok: "ab czz dd ef
gh ij
ba z" 7 | "ab czz dd ef
gh ij
ba z" 9
self-insert nil t base ok: "ab cz dd ef
gh ij
ba z" 6 | "ab cz dd ef
gh ij
ba z" 8
kill-line nil t base ok: "ab c
gh ij
ba z" 5 | "ab c
gh ij
ba z" 5
kill-word nil t base ok: "ab c ef
gh ij
ba z" 5 | "ab c ef
gh ij
ba z" 5
backspace nil t base ok: "ab  dd ef
gh ij
ba z" 4 | "ab  dd ef
gh ij
ba z" 6
upcase nil t base ok: "AB C DD EF
GH IJ
BA Z" 5 | "AB C DD EF
GH IJ
BA Z" 7
upcase-word nil t base ok: "ab c DD ef
gh ij
ba z" 8 | "ab c DD ef
gh ij
ba z" 7
subst nil t base ok: "ab C dd ef
gh ij
ba z" 5 | "ab C dd ef
gh ij
ba z" 7
translate nil t base ok: "ab c DD ef
gh ij
ba z" 5 | "ab c DD ef
gh ij
ba z" -
transpose nil t base ok: "ab  cdd ef
gh ij
ba z" 6 | "ab  cdd ef
gh ij
ba z" 7
transpose-regions nil t base ok: "a d cbd ef
gh ij
ba z" 2 | "a d cbd ef
gh ij
ba z" -
replace-match nil t base ok: "ab XYZ ef
gh ij
ba z" 7 | "ab XYZ ef
gh ij
ba z" 4
extract nil t base ok: "abdd ef
gh ij
ba z" 3 | "abdd ef
gh ij
ba z" 4
ins-buf nil t base ok: "ab cSRC dd ef
gh ij
ba z" 8 | "ab cSRC dd ef
gh ij
ba z" 10
inherit nil t base ok: "ab cq dd ef
gh ij
ba z" 6 | "ab cq dd ef
gh ij
ba z" 8
markers nil t base ok: "ab cm dd ef
gh ij
ba z" 6 | "ab cm dd ef
gh ij
ba z" 8
dhs nil t base ok: "ab cdd ef
gh ij
ba z" 5 | "ab cdd ef
gh ij
ba z" 6
just-one nil t base ok: "ab c dd ef
gh ij
ba z" 6 | "ab c dd ef
gh ij
ba z" 7
newline nil t base ok: "ab c
 dd ef
gh ij
ba z" 6 | "ab c
 dd ef
gh ij
ba z" 8
indent nil t base ok: "ab c	     dd ef
gh ij
ba z" 10 | "ab c	     dd ef
gh ij
ba z" 12
zap nil t base ok: "ab ch ij
ba z" 5 | "ab ch ij
ba z" 5
undo nil t base ok: "ab cU dd ef
gh ij
ba z" 6 | "ab cU dd ef
gh ij
ba z" 8
sort nil t base ok: "ab c dd ef
ba z
gh ij" 1 | "ab c dd ef
ba z
gh ij" 1
fill nil t base ok: "ab c
dd ef
gh ij
ba z" 5 | "ab c
dd ef
gh ij
ba z" -
replace-buf nil t base ok: "new dd ef
gh ij
ba z" 4 | "new dd ef
gh ij
ba z" -
del-dup nil t base ok: "ab cd ef
gh ij
ba z" 5 | "ab cd ef
gh ij
ba z" 5
erase nil t base ok: "" 1 | "" 1
delete-char-back nil t ind ok: "ab cd ef
gh ij
ba z" 5 | "ab cd ef
gh ij
ba z" 5
delete-char-kill nil t ind ok: "ab c d ef
gh ij
ba z" 5 | "ab c d ef
gh ij
ba z" 7
delete-region nil t ind ok: "ab dd ef
gh ij
ba z" 3 | "ab dd ef
gh ij
ba z" 5
insert nil t ind ok: "ab c dxyzd ef
gh ij
ba z" 5 | "ab c dxyzd ef
gh ij
ba z" 10
before-markers nil t ind ok: "ab c dxyd ef
gh ij
ba z" 5 | "ab c dxyd ef
gh ij
ba z" 9
bytecode nil t ind ok: "ab c d ef
gh ij
ba z" 5 | "ab c d ef
gh ij
ba z" 6
insert-char-inherit nil t ind ok: "ab c dyyyd ef
gh ij
ba z" 5 | "ab c dyyyd ef
gh ij
ba z" 10
insert-byte nil t ind ok: "ab c dAAd ef
gh ij
ba z" 5 | "ab c dAAd ef
gh ij
ba z" 9
downcase nil t ind ok: "azzb c dd ef
gh ij
ba z" 7 | "azzb c dd ef
gh ij
ba z" 4
downcase-word nil t ind ok: "ab c dqqd ef
gh ij
ba z" 5 | "ab c dqqd ef
gh ij
ba z" 10
capitalize nil t ind ok: "Ab C Dd Ef
Gh Ij
Ba Z" 5 | "Ab C Dd Ef
Gh Ij
Ba Z" 7
capitalize-word nil t ind ok: "ab c dD ef
gh ij
ba z" 5 | "ab c dD ef
gh ij
ba z" 8
initials nil t ind ok: "Ab C Dd Ef
Gh Ij
Ba Z" 5 | "Ab C Dd Ef
Gh Ij
Ba Z" 7
base64 nil t ind ok: "XYZab c dd ef
gh ij
ba z" 8 | "XYZab c dd ef
gh ij
ba z" 4
file nil t ind ok: "ab c dfrom-file
d ef
gh ij
ba z" 5 | "ab c dfrom-file
d ef
gh ij
ba z" 7
insert-char nil t ind ok: "ab c dzzd ef
gh ij
ba z" 5 | "ab c dzzd ef
gh ij
ba z" 9
self-insert nil t ind ok: "ab c dzd ef
gh ij
ba z" 5 | "ab c dzd ef
gh ij
ba z" 8
kill-line nil t ind ok: "ab c d
gh ij
ba z" 5 | "ab c d
gh ij
ba z" 7
kill-word nil t ind ok: "ab c d ef
gh ij
ba z" 5 | "ab c d ef
gh ij
ba z" 7
backspace nil t ind ok: "ab c d ef
gh ij
ba z" 5 | "ab c d ef
gh ij
ba z" 6
upcase nil t ind ok: "AB C DD EF
GH IJ
BA Z" 5 | "AB C DD EF
GH IJ
BA Z" 7
upcase-word nil t ind ok: "ab c dD ef
gh ij
ba z" 5 | "ab c dD ef
gh ij
ba z" 8
subst nil t ind ok: "ab C dd ef
gh ij
ba z" 5 | "ab C dd ef
gh ij
ba z" 7
translate nil t ind ok: "ab c DD ef
gh ij
ba z" - | "ab c DD ef
gh ij
ba z" 7
transpose nil t ind ok: "ab c dd ef
gh ij
ba z" 5 | "ab c dd ef
gh ij
ba z" 8
transpose-regions nil t ind ok: "a d cbd ef
gh ij
ba z" - | "a d cbd ef
gh ij
ba z" 7
replace-match nil t ind ok: "ab XYZ ef
gh ij
ba z" 4 | "ab XYZ ef
gh ij
ba z" 7
extract nil t ind ok: "abdd ef
gh ij
ba z" 3 | "abdd ef
gh ij
ba z" 4
ins-buf nil t ind ok: "ab c dSRCd ef
gh ij
ba z" 5 | "ab c dSRCd ef
gh ij
ba z" 10
inherit nil t ind ok: "ab c dqd ef
gh ij
ba z" 5 | "ab c dqd ef
gh ij
ba z" 8
markers nil t ind ok: "ab c dmd ef
gh ij
ba z" 5 | "ab c dmd ef
gh ij
ba z" 8
dhs nil t ind ok: "ab c dd ef
gh ij
ba z" 5 | "ab c dd ef
gh ij
ba z" 7
just-one nil t ind ok: "ab c d d ef
gh ij
ba z" 5 | "ab c d d ef
gh ij
ba z" 8
newline nil t ind ok: "ab c d
d ef
gh ij
ba z" 5 | "ab c d
d ef
gh ij
ba z" 8
indent nil t ind ok: "ab c d	    d ef
gh ij
ba z" 5 | "ab c d	    d ef
gh ij
ba z" 12
zap nil t ind ok: "ab c dh ij
ba z" 5 | "ab c dh ij
ba z" 7
undo nil t ind ok: "ab c dUd ef
gh ij
ba z" 5 | "ab c dUd ef
gh ij
ba z" 8
sort nil t ind ok: "ab c dd ef
ba z
gh ij" 1 | "ab c dd ef
ba z
gh ij" 1
fill nil t ind ok: "ab c
dd ef
gh ij
ba z" - | "ab c
dd ef
gh ij
ba z" 7
replace-buf nil t ind ok: "new dd ef
gh ij
ba z" - | "new dd ef
gh ij
ba z" 6
del-dup nil t ind ok: "ab c def
gh ij
ba z" 5 | "ab c def
gh ij
ba z" 7
erase nil t ind ok: "" 1 | "" 1
delete-char-back t nil base ok: "ab dd ef
gh ij
ba z" 3 | "ab dd ef
gh ij
ba z" 5
delete-char-kill t nil base ok: "ab cdd ef
gh ij
ba z" 5 | "ab cdd ef
gh ij
ba z" 6
delete-region t nil base ok: "ab dd ef
gh ij
ba z" 3 | "ab dd ef
gh ij
ba z" 5
insert t nil base ok: "ab cxyz dd ef
gh ij
ba z" 8 | "ab cxyz dd ef
gh ij
ba z" 10
before-markers t nil base ok: "ab cxy dd ef
gh ij
ba z" 7 | "ab cxy dd ef
gh ij
ba z" 9
bytecode t nil base ok: "ab  dd ef
gh ij
ba z" 4 | "ab  dd ef
gh ij
ba z" 6
insert-char-inherit t nil base ok: "ab cyyy dd ef
gh ij
ba z" 8 | "ab cyyy dd ef
gh ij
ba z" 10
insert-byte t nil base ok: "ab cAA dd ef
gh ij
ba z" 7 | "ab cAA dd ef
gh ij
ba z" 9
downcase t nil base ok: "azzb c dd ef
gh ij
ba z" 4 | "azzb c dd ef
gh ij
ba z" 9
downcase-word t nil base ok: "ab cqq dd ef
gh ij
ba z" 7 | "ab cqq dd ef
gh ij
ba z" 9
capitalize t nil base ok: "Ab C Dd Ef
Gh Ij
Ba Z" 5 | "Ab C Dd Ef
Gh Ij
Ba Z" 7
capitalize-word t nil base ok: "ab c Dd ef
gh ij
ba z" 8 | "ab c Dd ef
gh ij
ba z" 7
initials t nil base ok: "Ab C Dd Ef
Gh Ij
Ba Z" 5 | "Ab C Dd Ef
Gh Ij
Ba Z" 7
base64 t nil base ok: "XYZab c dd ef
gh ij
ba z" 4 | "XYZab c dd ef
gh ij
ba z" 10
file t nil base ok: "ab cfrom-file
 dd ef
gh ij
ba z" 5 | "ab cfrom-file
 dd ef
gh ij
ba z" 17
insert-char t nil base ok: "ab czz dd ef
gh ij
ba z" 7 | "ab czz dd ef
gh ij
ba z" 9
self-insert t nil base ok: "ab cz dd ef
gh ij
ba z" 6 | "ab cz dd ef
gh ij
ba z" 8
kill-line t nil base ok: "ab c
gh ij
ba z" 5 | "ab c
gh ij
ba z" 5
kill-word t nil base ok: "ab c ef
gh ij
ba z" 5 | "ab c ef
gh ij
ba z" 5
backspace t nil base ok: "ab  dd ef
gh ij
ba z" 4 | "ab  dd ef
gh ij
ba z" 6
upcase t nil base ok: "AB C DD EF
GH IJ
BA Z" 5 | "AB C DD EF
GH IJ
BA Z" 7
upcase-word t nil base ok: "ab c DD ef
gh ij
ba z" 8 | "ab c DD ef
gh ij
ba z" 7
subst t nil base ok: "ab C dd ef
gh ij
ba z" 5 | "ab C dd ef
gh ij
ba z" 7
translate t nil base ok: "ab c DD ef
gh ij
ba z" 5 | "ab c DD ef
gh ij
ba z" -
transpose t nil base ok: "ab  cdd ef
gh ij
ba z" 6 | "ab  cdd ef
gh ij
ba z" 7
transpose-regions t nil base ok: "a d cbd ef
gh ij
ba z" 2 | "a d cbd ef
gh ij
ba z" -
replace-match t nil base ok: "ab XYZ ef
gh ij
ba z" 7 | "ab XYZ ef
gh ij
ba z" 4
extract t nil base ok: "abdd ef
gh ij
ba z" 3 | "abdd ef
gh ij
ba z" 4
ins-buf t nil base ok: "ab cSRC dd ef
gh ij
ba z" 8 | "ab cSRC dd ef
gh ij
ba z" 10
inherit t nil base ok: "ab cq dd ef
gh ij
ba z" 6 | "ab cq dd ef
gh ij
ba z" 8
markers t nil base ok: "ab cm dd ef
gh ij
ba z" 6 | "ab cm dd ef
gh ij
ba z" 8
dhs t nil base ok: "ab cdd ef
gh ij
ba z" 5 | "ab cdd ef
gh ij
ba z" 6
just-one t nil base ok: "ab c dd ef
gh ij
ba z" 6 | "ab c dd ef
gh ij
ba z" 7
newline t nil base ok: "ab c
 dd ef
gh ij
ba z" 6 | "ab c
 dd ef
gh ij
ba z" 8
indent t nil base ok: "ab c	     dd ef
gh ij
ba z" 10 | "ab c	     dd ef
gh ij
ba z" 12
zap t nil base ok: "ab ch ij
ba z" 5 | "ab ch ij
ba z" 5
undo t nil base ok: "ab cU dd ef
gh ij
ba z" 6 | "ab cU dd ef
gh ij
ba z" 8
sort t nil base ok: "ab c dd ef
ba z
gh ij" 1 | "ab c dd ef
ba z
gh ij" 1
fill t nil base ok: "ab c
dd ef
gh ij
ba z" 5 | "ab c
dd ef
gh ij
ba z" -
replace-buf t nil base ok: "new dd ef
gh ij
ba z" 4 | "new dd ef
gh ij
ba z" -
del-dup t nil base ok: "ab cd ef
gh ij
ba z" 5 | "ab cd ef
gh ij
ba z" 5
erase t nil base ok: "" 1 | "" 1
delete-char-back t nil ind ok: "ab cd ef
gh ij
ba z" 5 | "ab cd ef
gh ij
ba z" 5
delete-char-kill t nil ind ok: "ab c d ef
gh ij
ba z" 5 | "ab c d ef
gh ij
ba z" 7
delete-region t nil ind ok: "ab dd ef
gh ij
ba z" 3 | "ab dd ef
gh ij
ba z" 5
insert t nil ind ok: "ab c dxyzd ef
gh ij
ba z" 5 | "ab c dxyzd ef
gh ij
ba z" 10
before-markers t nil ind ok: "ab c dxyd ef
gh ij
ba z" 5 | "ab c dxyd ef
gh ij
ba z" 9
bytecode t nil ind ok: "ab c d ef
gh ij
ba z" 5 | "ab c d ef
gh ij
ba z" 6
insert-char-inherit t nil ind ok: "ab c dyyyd ef
gh ij
ba z" 5 | "ab c dyyyd ef
gh ij
ba z" 10
insert-byte t nil ind ok: "ab c dAAd ef
gh ij
ba z" 5 | "ab c dAAd ef
gh ij
ba z" 9
downcase t nil ind ok: "azzb c dd ef
gh ij
ba z" 7 | "azzb c dd ef
gh ij
ba z" 4
downcase-word t nil ind ok: "ab c dqqd ef
gh ij
ba z" 5 | "ab c dqqd ef
gh ij
ba z" 10
capitalize t nil ind ok: "Ab C Dd Ef
Gh Ij
Ba Z" 5 | "Ab C Dd Ef
Gh Ij
Ba Z" 7
capitalize-word t nil ind ok: "ab c dD ef
gh ij
ba z" 5 | "ab c dD ef
gh ij
ba z" 8
initials t nil ind ok: "Ab C Dd Ef
Gh Ij
Ba Z" 5 | "Ab C Dd Ef
Gh Ij
Ba Z" 7
base64 t nil ind ok: "XYZab c dd ef
gh ij
ba z" 8 | "XYZab c dd ef
gh ij
ba z" 4
file t nil ind ok: "ab c dfrom-file
d ef
gh ij
ba z" 5 | "ab c dfrom-file
d ef
gh ij
ba z" 7
insert-char t nil ind ok: "ab c dzzd ef
gh ij
ba z" 5 | "ab c dzzd ef
gh ij
ba z" 9
self-insert t nil ind ok: "ab c dzd ef
gh ij
ba z" 5 | "ab c dzd ef
gh ij
ba z" 8
kill-line t nil ind ok: "ab c d
gh ij
ba z" 5 | "ab c d
gh ij
ba z" 7
kill-word t nil ind ok: "ab c d ef
gh ij
ba z" 5 | "ab c d ef
gh ij
ba z" 7
backspace t nil ind ok: "ab c d ef
gh ij
ba z" 5 | "ab c d ef
gh ij
ba z" 6
upcase t nil ind ok: "AB C DD EF
GH IJ
BA Z" 5 | "AB C DD EF
GH IJ
BA Z" 7
upcase-word t nil ind ok: "ab c dD ef
gh ij
ba z" 5 | "ab c dD ef
gh ij
ba z" 8
subst t nil ind ok: "ab C dd ef
gh ij
ba z" 5 | "ab C dd ef
gh ij
ba z" 7
translate t nil ind ok: "ab c DD ef
gh ij
ba z" - | "ab c DD ef
gh ij
ba z" 7
transpose t nil ind ok: "ab c dd ef
gh ij
ba z" 5 | "ab c dd ef
gh ij
ba z" 8
transpose-regions t nil ind ok: "a d cbd ef
gh ij
ba z" - | "a d cbd ef
gh ij
ba z" 7
replace-match t nil ind ok: "ab XYZ ef
gh ij
ba z" 4 | "ab XYZ ef
gh ij
ba z" 7
extract t nil ind ok: "abdd ef
gh ij
ba z" 3 | "abdd ef
gh ij
ba z" 4
ins-buf t nil ind ok: "ab c dSRCd ef
gh ij
ba z" 5 | "ab c dSRCd ef
gh ij
ba z" 10
inherit t nil ind ok: "ab c dqd ef
gh ij
ba z" 5 | "ab c dqd ef
gh ij
ba z" 8
markers t nil ind ok: "ab c dmd ef
gh ij
ba z" 5 | "ab c dmd ef
gh ij
ba z" 8
dhs t nil ind ok: "ab c dd ef
gh ij
ba z" 5 | "ab c dd ef
gh ij
ba z" 7
just-one t nil ind ok: "ab c d d ef
gh ij
ba z" 5 | "ab c d d ef
gh ij
ba z" 8
newline t nil ind ok: "ab c d
d ef
gh ij
ba z" 5 | "ab c d
d ef
gh ij
ba z" 8
indent t nil ind ok: "ab c d	    d ef
gh ij
ba z" 5 | "ab c d	    d ef
gh ij
ba z" 12
zap t nil ind ok: "ab c dh ij
ba z" 5 | "ab c dh ij
ba z" 7
undo t nil ind ok: "ab c dUd ef
gh ij
ba z" 5 | "ab c dUd ef
gh ij
ba z" 8
sort t nil ind ok: "ab c dd ef
ba z
gh ij" 1 | "ab c dd ef
ba z
gh ij" 1
fill t nil ind ok: "ab c
dd ef
gh ij
ba z" - | "ab c
dd ef
gh ij
ba z" 7
replace-buf t nil ind ok: "new dd ef
gh ij
ba z" - | "new dd ef
gh ij
ba z" 6
del-dup t nil ind ok: "ab c def
gh ij
ba z" 5 | "ab c def
gh ij
ba z" 7
erase t nil ind ok: "" 1 | "" 1
delete-char-back t t base ok: "ab dd ef
gh ij
ba z" 3 | "ab dd ef
gh ij
ba z" 5
delete-char-kill t t base ok: "ab cdd ef
gh ij
ba z" 5 | "ab cdd ef
gh ij
ba z" 6
delete-region t t base ok: "ab dd ef
gh ij
ba z" 3 | "ab dd ef
gh ij
ba z" 5
insert t t base ok: "ab cxyz dd ef
gh ij
ba z" 8 | "ab cxyz dd ef
gh ij
ba z" 10
before-markers t t base ok: "ab cxy dd ef
gh ij
ba z" 7 | "ab cxy dd ef
gh ij
ba z" 9
bytecode t t base ok: "ab  dd ef
gh ij
ba z" 4 | "ab  dd ef
gh ij
ba z" 6
insert-char-inherit t t base ok: "ab cyyy dd ef
gh ij
ba z" 8 | "ab cyyy dd ef
gh ij
ba z" 10
insert-byte t t base ok: "ab cAA dd ef
gh ij
ba z" 7 | "ab cAA dd ef
gh ij
ba z" 9
downcase t t base ok: "azzb c dd ef
gh ij
ba z" 4 | "azzb c dd ef
gh ij
ba z" 9
downcase-word t t base ok: "ab cqq dd ef
gh ij
ba z" 7 | "ab cqq dd ef
gh ij
ba z" 9
capitalize t t base ok: "Ab C Dd Ef
Gh Ij
Ba Z" 5 | "Ab C Dd Ef
Gh Ij
Ba Z" 7
capitalize-word t t base ok: "ab c Dd ef
gh ij
ba z" 8 | "ab c Dd ef
gh ij
ba z" 7
initials t t base ok: "Ab C Dd Ef
Gh Ij
Ba Z" 5 | "Ab C Dd Ef
Gh Ij
Ba Z" 7
base64 t t base ok: "XYZab c dd ef
gh ij
ba z" 4 | "XYZab c dd ef
gh ij
ba z" 10
file t t base ok: "ab cfrom-file
 dd ef
gh ij
ba z" 5 | "ab cfrom-file
 dd ef
gh ij
ba z" 17
insert-char t t base ok: "ab czz dd ef
gh ij
ba z" 7 | "ab czz dd ef
gh ij
ba z" 9
self-insert t t base ok: "ab cz dd ef
gh ij
ba z" 6 | "ab cz dd ef
gh ij
ba z" 8
kill-line t t base ok: "ab c
gh ij
ba z" 5 | "ab c
gh ij
ba z" 5
kill-word t t base ok: "ab c ef
gh ij
ba z" 5 | "ab c ef
gh ij
ba z" 5
backspace t t base ok: "ab  dd ef
gh ij
ba z" 4 | "ab  dd ef
gh ij
ba z" 6
upcase t t base ok: "AB C DD EF
GH IJ
BA Z" 5 | "AB C DD EF
GH IJ
BA Z" 7
upcase-word t t base ok: "ab c DD ef
gh ij
ba z" 8 | "ab c DD ef
gh ij
ba z" 7
subst t t base ok: "ab C dd ef
gh ij
ba z" 5 | "ab C dd ef
gh ij
ba z" 7
translate t t base ok: "ab c DD ef
gh ij
ba z" 5 | "ab c DD ef
gh ij
ba z" -
transpose t t base ok: "ab  cdd ef
gh ij
ba z" 6 | "ab  cdd ef
gh ij
ba z" 7
transpose-regions t t base ok: "a d cbd ef
gh ij
ba z" 2 | "a d cbd ef
gh ij
ba z" -
replace-match t t base ok: "ab XYZ ef
gh ij
ba z" 7 | "ab XYZ ef
gh ij
ba z" 4
extract t t base ok: "abdd ef
gh ij
ba z" 3 | "abdd ef
gh ij
ba z" 4
ins-buf t t base ok: "ab cSRC dd ef
gh ij
ba z" 8 | "ab cSRC dd ef
gh ij
ba z" 10
inherit t t base ok: "ab cq dd ef
gh ij
ba z" 6 | "ab cq dd ef
gh ij
ba z" 8
markers t t base ok: "ab cm dd ef
gh ij
ba z" 6 | "ab cm dd ef
gh ij
ba z" 8
dhs t t base ok: "ab cdd ef
gh ij
ba z" 5 | "ab cdd ef
gh ij
ba z" 6
just-one t t base ok: "ab c dd ef
gh ij
ba z" 6 | "ab c dd ef
gh ij
ba z" 7
newline t t base ok: "ab c
 dd ef
gh ij
ba z" 6 | "ab c
 dd ef
gh ij
ba z" 8
indent t t base ok: "ab c	     dd ef
gh ij
ba z" 10 | "ab c	     dd ef
gh ij
ba z" 12
zap t t base ok: "ab ch ij
ba z" 5 | "ab ch ij
ba z" 5
undo t t base ok: "ab cU dd ef
gh ij
ba z" 6 | "ab cU dd ef
gh ij
ba z" 8
sort t t base ok: "ab c dd ef
ba z
gh ij" 1 | "ab c dd ef
ba z
gh ij" 1
fill t t base ok: "ab c
dd ef
gh ij
ba z" 5 | "ab c
dd ef
gh ij
ba z" -
replace-buf t t base ok: "new dd ef
gh ij
ba z" 4 | "new dd ef
gh ij
ba z" -
del-dup t t base ok: "ab cd ef
gh ij
ba z" 5 | "ab cd ef
gh ij
ba z" 5
erase t t base ok: "" 1 | "" 1
delete-char-back t t ind ok: "ab cd ef
gh ij
ba z" 5 | "ab cd ef
gh ij
ba z" 5
delete-char-kill t t ind ok: "ab c d ef
gh ij
ba z" 5 | "ab c d ef
gh ij
ba z" 7
delete-region t t ind ok: "ab dd ef
gh ij
ba z" 3 | "ab dd ef
gh ij
ba z" 5
insert t t ind ok: "ab c dxyzd ef
gh ij
ba z" 5 | "ab c dxyzd ef
gh ij
ba z" 10
before-markers t t ind ok: "ab c dxyd ef
gh ij
ba z" 5 | "ab c dxyd ef
gh ij
ba z" 9
bytecode t t ind ok: "ab c d ef
gh ij
ba z" 5 | "ab c d ef
gh ij
ba z" 6
insert-char-inherit t t ind ok: "ab c dyyyd ef
gh ij
ba z" 5 | "ab c dyyyd ef
gh ij
ba z" 10
insert-byte t t ind ok: "ab c dAAd ef
gh ij
ba z" 5 | "ab c dAAd ef
gh ij
ba z" 9
downcase t t ind ok: "azzb c dd ef
gh ij
ba z" 7 | "azzb c dd ef
gh ij
ba z" 4
downcase-word t t ind ok: "ab c dqqd ef
gh ij
ba z" 5 | "ab c dqqd ef
gh ij
ba z" 10
capitalize t t ind ok: "Ab C Dd Ef
Gh Ij
Ba Z" 5 | "Ab C Dd Ef
Gh Ij
Ba Z" 7
capitalize-word t t ind ok: "ab c dD ef
gh ij
ba z" 5 | "ab c dD ef
gh ij
ba z" 8
initials t t ind ok: "Ab C Dd Ef
Gh Ij
Ba Z" 5 | "Ab C Dd Ef
Gh Ij
Ba Z" 7
base64 t t ind ok: "XYZab c dd ef
gh ij
ba z" 8 | "XYZab c dd ef
gh ij
ba z" 4
file t t ind ok: "ab c dfrom-file
d ef
gh ij
ba z" 5 | "ab c dfrom-file
d ef
gh ij
ba z" 7
insert-char t t ind ok: "ab c dzzd ef
gh ij
ba z" 5 | "ab c dzzd ef
gh ij
ba z" 9
self-insert t t ind ok: "ab c dzd ef
gh ij
ba z" 5 | "ab c dzd ef
gh ij
ba z" 8
kill-line t t ind ok: "ab c d
gh ij
ba z" 5 | "ab c d
gh ij
ba z" 7
kill-word t t ind ok: "ab c d ef
gh ij
ba z" 5 | "ab c d ef
gh ij
ba z" 7
backspace t t ind ok: "ab c d ef
gh ij
ba z" 5 | "ab c d ef
gh ij
ba z" 6
upcase t t ind ok: "AB C DD EF
GH IJ
BA Z" 5 | "AB C DD EF
GH IJ
BA Z" 7
upcase-word t t ind ok: "ab c dD ef
gh ij
ba z" 5 | "ab c dD ef
gh ij
ba z" 8
subst t t ind ok: "ab C dd ef
gh ij
ba z" 5 | "ab C dd ef
gh ij
ba z" 7
translate t t ind ok: "ab c DD ef
gh ij
ba z" - | "ab c DD ef
gh ij
ba z" 7
transpose t t ind ok: "ab c dd ef
gh ij
ba z" 5 | "ab c dd ef
gh ij
ba z" 8
transpose-regions t t ind ok: "a d cbd ef
gh ij
ba z" - | "a d cbd ef
gh ij
ba z" 7
replace-match t t ind ok: "ab XYZ ef
gh ij
ba z" 4 | "ab XYZ ef
gh ij
ba z" 7
extract t t ind ok: "abdd ef
gh ij
ba z" 3 | "abdd ef
gh ij
ba z" 4
ins-buf t t ind ok: "ab c dSRCd ef
gh ij
ba z" 5 | "ab c dSRCd ef
gh ij
ba z" 10
inherit t t ind ok: "ab c dqd ef
gh ij
ba z" 5 | "ab c dqd ef
gh ij
ba z" 8
markers t t ind ok: "ab c dmd ef
gh ij
ba z" 5 | "ab c dmd ef
gh ij
ba z" 8
dhs t t ind ok: "ab c dd ef
gh ij
ba z" 5 | "ab c dd ef
gh ij
ba z" 7
just-one t t ind ok: "ab c d d ef
gh ij
ba z" 5 | "ab c d d ef
gh ij
ba z" 8
newline t t ind ok: "ab c d
d ef
gh ij
ba z" 5 | "ab c d
d ef
gh ij
ba z" 8
indent t t ind ok: "ab c d	    d ef
gh ij
ba z" 5 | "ab c d	    d ef
gh ij
ba z" 12
zap t t ind ok: "ab c dh ij
ba z" 5 | "ab c dh ij
ba z" 7
undo t t ind ok: "ab c dUd ef
gh ij
ba z" 5 | "ab c dUd ef
gh ij
ba z" 8
sort t t ind ok: "ab c dd ef
ba z
gh ij" 1 | "ab c dd ef
ba z
gh ij" 1
fill t t ind ok: "ab c
dd ef
gh ij
ba z" - | "ab c
dd ef
gh ij
ba z" 7
replace-buf t t ind ok: "new dd ef
gh ij
ba z" - | "new dd ef
gh ij
ba z" 6
del-dup t t ind ok: "ab c def
gh ij
ba z" 5 | "ab c def
gh ij
ba z" 7
erase t t ind ok: "" 1 | "" 1
