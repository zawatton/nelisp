remap: (org-self-insert-command org-delete-char delete-char)
cycle: (1 0)
global: (1 0)
down: (3 0)
up: (2 0)
metaret: (3 10)
demote: (3 12)
promote: (3 11)
movedown: (5 11)
moveup: (3 11)
todo: (3 16)
done: (3 16)
shiftright: (3 16)
priority: (3 21)
tags: (3 21)
deadline: (3 21)
schedule: (3 21)
stamp: (3 93)
stamp2: (3 116)
property: (3 116)
drawer: (5 0)
comment: (5 0)
clockin: (8 0)
clockout: (8 0)
narrow: (error (user-error "Edit in invisible region aborted, repeat to confirm with text visible"))
table: (16 7)
list: (20 7)
--- k
#+TODO: TODO(t) NEXT(n) | DONE(d)
* TODO task one
** DONE [#B] COMMENT new head                                               :work:家:<2027-02-03 Wed> [2026-12-28 Mon 14:30]
:LOGBOOK:
CLOCK: [2026-12-26 Sat 10:00]--[2026-12-26 Sat 10:00] =>  0:00
:END:
:Notes:

:END:

SCHEDULED: <2027-01-01 Fri> DEADLINE: <2027-01-02 Sat>
:PROPERTIES:
:Owner:    me
:END:
| a | b |
|---+---|
| 1 | 2 |
| 3 | 4 |


- one
  - two
** sub
body
* TODO task two
* 項目 three
---
+3d: "2026-12-29"
fri: "2027-01-01"
2/3: "2027-02-03"
12-24: "2027-12-24"
nov 1 14:00: "2027-11-01"
++1w: "2027-01-02"
-2d: "2026-12-24"
w5: "2026-01-26"
14:00-15:30: "2026-12-26"
2027-03-04 +2h: "2027-03-04"
sep: "2027-09-26"
+2tue: "2027-01-05"
.: "2026-12-26"
9:00+2: "2026-12-26"
31.12.: "2026-12-31"
agactions: (error (user-error "Command not allowed in this line"))
--- ag
Week-agenda (W52):
Monday     21 December 2026 W52
Tuesday    22 December 2026
Wednesday  23 December 2026
Thursday   24 December 2026
Friday     25 December 2026
Saturday   26 December 2026
Sunday     27 December 2026

---
--- k2
#+TODO: TODO(t) NEXT(n) | DONE(d)
* TODO task one
** DONE [#B] COMMENT new head                                               :work:家:<2027-02-03 Wed> [2026-12-28 Mon 14:30]
:LOGBOOK:
CLOCK: [2026-12-26 Sat 10:00]--[2026-12-26 Sat 10:00] =>  0:00
:END:
:Notes:

:END:

SCHEDULED: <2027-01-01 Fri> DEADLINE: <2027-01-02 Sat>
:PROPERTIES:
:Owner:    me
:END:
| a | b |
|---+---|
| 1 | 2 |
| 3 | 4 |


- one
  - two
** sub
body
* TODO task two
* 項目 three
---
clocktable: t
--- k3
#+TODO: TODO(t) NEXT(n) | DONE(d)
* TODO task one
** DONE [#B] COMMENT new head                                               :work:家:<2027-02-03 Wed> [2026-12-28 Mon 14:30]
:LOGBOOK:
CLOCK: [2026-12-26 Sat 10:00]--[2026-12-26 Sat 10:00] =>  0:00
:END:
:Notes:

:END:

SCHEDULED: <2027-01-01 Fri> DEADLINE: <2027-01-02 Sat>
:PROPERTIES:
:Owner:    me
:END:
| a | b |
|---+---|
| 1 | 2 |
| 3 | 4 |


- one
  - two
#+BEGIN: clocktable :scope file :maxlevel 3 :tags t
#+CAPTION: Clock summary at [2026-12-26 Sat 10:00]
| Tags | Headline     | Time   |
|------+--------------+--------|
|      | *Total time* | *0:00* |
#+END:

** sub
body
* TODO task two
* 項目 three
---
