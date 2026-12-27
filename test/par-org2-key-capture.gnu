capture: ("a.org" 1 0)
--- buf
* Inbox
** TODO 買い物 milk
  [2026-12-26 Sat 10:00]
* TODO 古い task
SCHEDULED: <2026-12-26 Sat>
* other
text
** child

---
capturekill: ("a.org" 1 0)
speed: ("a.org" 2 0)
speed2: ("a.org" 4 0)
store: ("a.org" 1 0)
insert: ("a.org" 13 21)
agenda: ("*Org Agenda*" 7 0)
--- agenda
Week-agenda (W52):
Monday     21 December 2026 W52
Tuesday    22 December 2026
Wednesday  23 December 2026
Thursday   24 December 2026
Friday     25 December 2026
Saturday   26 December 2026
  a:          Scheduled:  TODO 古い task
Sunday     27 December 2026

---
agkeys: (error (user-error "Command not allowed in this line"))
agtodo: ("*Org Agenda*" 1 0)
--- todo
Global list of TODO items of type: ALL
Press `N r' (e.g. `0 r') to search again: (0)[ALL] (1)DONE (2)TODO
  a:          TODO 古い task

---
agfilter: ("*Org Agenda*" 1 0)
--- match
Headlines with TAGS match: TODO="TODO"
Press `C-u r' to search again
  a:          TODO 古い task

---
agq: ("a.org" 13 21)
attach: (("att.txt") ("ATTACH"))
--- a
* Inbox                                                              :ATTACH:
:PROPERTIES:
:ID:       UUID
:END:
** 買い物 milk
  [2026-12-26 Sat 10:00]
* TODO 古い task
SCHEDULED: <2026-12-26 Sat>
:LOGBOOK:
CLOCK: [2026-12-26 Sat 10:00]--[2026-12-26 Sat 10:00] =>  0:00
:END:
* other
text
** child

[[*Inbox][Inboxdesc]]
---
