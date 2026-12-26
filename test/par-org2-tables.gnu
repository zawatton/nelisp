recalc: t
align: t
sort: (error (search-failed "| qty"))
insertcol: (error (search-failed "| n |"))
sumcmd: (error (search-failed "| qty"))
transpose: (error (search-failed "| n |"))
--- tables
* tables
| item   |       qty |   price |      total | 日本語の列 |
|--------+-----------+---------+------------+------------|
| りんご |         3 |   120.5 |     361.50 | ａｂｃ     |
| バナナ |        12 |      33 |     396.00 | x          |
| kiwi   |         7 | 1000000 | 7000000.00 |            |
|--------+-----------+---------+------------+------------|
| sum    | 7.3333333 |       3 |  7000757.5 |            |
#+TBLFM: $4=$2*$3;%.2f::@>$4=vsum(@I..@II)::@>$2=vmean(@I..@II);N::@>$3='(format "%s" (length (list @I..@II)));L

|  n |  sq | lisp | cond  | date   |
|----+-----+------+-------+--------|
|  1 |   1 | n1   | small | #ERROR |
|  2 |   4 | n2   | small | #ERROR |
| 30 | 900 | n30  | big   | #ERROR |
#+TBLFM: $2=$1^2::$3='(concat "n" $1)::$4=if($1>2, string("big"), string("small"))::$5=date($5)-date(<2026-01-01 Thu>);N

| <8>                 | <r> |    <c5>    |
|---------------------+-----+------------|
| long long cell text |   1 |     a      |
| /x/                 |  22 | 全角文字ｗ |
---
(2 64 "ITEM" "* 親" "* 親                      | ")
(2 65 "TODO" "TODO" "TODO | ")
(2 66 "PRIORITY" "A" "A   | ")
(2 67 "TAGS" ":w:" ":w:  | ")
(2 68 "EFFORT" "2:45" "2:45   | ")
(2 69 "CLOCKSUM" "1:10" "1:10     |")
(6 117 "ITEM" "** child 日本" "** child 日本             | ")
(6 118 "TODO" "DONE" "DONE | ")
(6 119 "PRIORITY" "B" "B   | ")
(6 120 "TAGS" "" "     | ")
(6 121 "EFFORT" "0:30" "0:30   | ")
(6 122 "CLOCKSUM" "1:10" "1:10     |")
(11 230 "ITEM" "** WAIT c2" "** WAIT c2                | ")
(11 231 "TODO" "" "     | ")
(11 232 "PRIORITY" "B" "B   | ")
(11 233 "TAGS" "" "     | ")
(11 234 "EFFORT" "2:15" "2:15   | ")
(11 235 "CLOCKSUM" "" "         |")
(16 285 "ITEM" "* other" "* other                   | ")
(16 286 "TODO" "" "     | ")
(16 287 "PRIORITY" "B" "B   | ")
(16 288 "TAGS" "" "     | ")
(16 289 "EFFORT" "" "       | ")
(16 290 "CLOCKSUM" "" "         |")
colview: t
dblock: t
--- cols
#+COLUMNS: %25ITEM %TODO %3PRIORITY %TAGS %Effort{:} %CLOCKSUM
* TODO [#A] 親 :w:
:PROPERTIES:
:EFFORT:   2:45
:END:
** DONE child 日本
:PROPERTIES:
:Effort: 0:30
:END:
CLOCK: [2026-12-25 Fri 09:00]--[2026-12-25 Fri 10:10] =>  1:10
** WAIT c2
:PROPERTIES:
:Effort: 2:15
:OWNER: me
:END:
* other
#+BEGIN: columnview :id global :hlines 1
| <25>       |      | <3>      |      |        |          |
| ITEM       | TODO | PRIORITY | TAGS | Effort | CLOCKSUM |
|------------+------+----------+------+--------+----------|
| 親         | TODO | A        | :w:  |   2:45 |     1:10 |
| child 日本 | DONE | B        |      |   0:30 |     1:10 |
| WAIT c2    |      | B        |      |   2:15 |          |
|------------+------+----------+------+--------+----------|
| other      |      | B        |      |        |          |
#+END:
---
props: ("a" "one two" "cat" (#("inherit" 0 7 (inherited t))) (("CATEGORY" . "cat") ("BAR" . "two")))
setprop: (error (user-error "Not at a property"))
fnnorm: t
fnsort: t
fnnew: t
fndel: t
check: t
list: t
cycle-bullet: (error (search-failed "- [ ] parent"))
--- props
#+PROPERTY: header-args :x 1
#+PROPERTY: Foo_ALL a b c
* top :inherit:
:PROPERTIES:
:CATEGORY: cat
:Foo: a
:Bar+: one
:END:
** sub
:PROPERTIES:
:Bar+: two
:New:      値
:END:
text[fn:4][fn:1] and[fn:2] more.
- [X] parent [2/2] [100%]
  + [X] a
  + [X] 日本
  + two
    - deep
  + one
  + new

* Footnotes
[fn:4] 

[fn:1] first

[fn:2] inline 注
---
todo: ("* TODO alpha :a:" "* DONE gamma :b:" "* TODO [#B] eps")
tags: ("* TODO alpha :a:" "** beta" "* DONE gamma :b:" "* TODO [#B] eps")
occur: ("* TODO alpha :a:" "** beta" "text 日本 here" "* DONE gamma :b:" "* TODO [#B] eps")
dead: ("* TODO alpha :a:" "* DONE gamma :b:" "* TODO [#B] eps")
before: ("* TODO alpha :a:" "* DONE gamma :b:" "* TODO [#B] eps" "SCHEDULED: <2026-12-20 Sun>")
