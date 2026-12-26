sched: t
resched: t
deadline: t
redeadline: t
wait: t
done2: t
done3: t
done4: t
cancel: t
clock: t
effort: ("1:30" 90.0)
sum: 0
refile: ("a.org" "a.org/one" "a.org/two 見出し" "a.org/three" "a.org/four" "a.org/five" "a.org/target" "a.org/target/日本の子" "a.org/arch" "b.org" "b.org/other" "b.org/other/deep")
copy: (error (wrong-number-of-arguments (0 . 0) 3))
archive: t
sibling: t
tag: ("y" "日本")
sort: t
promote: t
move: t
--- a
#+TODO: TODO(t) WAIT(w@/!) | DONE(d!) CANCELED(c@)
#+STARTUP: logdrawer logredeadline logreschedule
* CANCELED five
:PROPERTIES:
:Effort: 1:30
:END:
* TODO four
SCHEDULED: <2027-01-26 Tue .+1m>
:PROPERTIES:
:LAST_REPEAT: [2026-12-26 Sat 10:00]
:END:
* WAIT one
DEADLINE: <2027-02-01 Mon> SCHEDULED: <2027-01-12 Tue>
:LOGBOOK:
CLOCK: [2026-12-26 Sat 10:00]--[2026-12-26 Sat 10:00] =>  0:00
:END:
* TODO three
DEADLINE: <2026-12-28 Mon ++2d -1d>
:PROPERTIES:
:LAST_REPEAT: [2026-12-26 Sat 10:00]
:END:
* target                                                             :y:日本:
** 日本の子
*** move me                                                               :t:
body line
**** Archive                                                        :ARCHIVE:
***** child
:PROPERTIES:
:ARCHIVE_TIME: 2026-12-26 Sat 10:00
:END:
* TODO two 見出し
SCHEDULED: <2026-12-31 Thu +1w>
:PROPERTIES:
:LAST_REPEAT: [2026-12-26 Sat 10:00]
:END:
---
--- b
* other
** deep
---
--- arc

Archived entries from file DIR/a.org


* Archive

** arch
:PROPERTIES:
:ARCHIVE_TIME: 2026-12-26 Sat 10:00
:ARCHIVE_FILE: DIR/a.org
:ARCHIVE_CATEGORY: a
:END:
foo
---
