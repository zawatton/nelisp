(((t whole) (t whole) (nil other) (nil other) (nil other) (nil other) (nil other) (t whole) (nil other)))
(natnump (t nil nil) t)
(wrong-number-of-arguments wrong-number-of-arguments)
("* A
:LOGBOOK:
CLOCK: [2026-01-01 Thu 10:00]--[2026-01-01 Thu 11:00] =>  1:00
:END:
** B
:LOGBOOK:
CLOCK: [2026-01-01 Thu 12:00]--[2026-01-01 Thu 13:30] =>  1:30
:END:
#+BEGIN: clocktable :scope file :maxlevel 2
#+CAPTION: Clock summary 
| Headline     | Time   |      |
|--------------+--------+------|
| *Total time* | *2:30* |      |
|--------------+--------+------|
| A            | 2:30   |      |
| \\_  B        |        | 1:30 |
#+END:
")
