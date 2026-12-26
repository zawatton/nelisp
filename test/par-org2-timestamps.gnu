parse: (("<2026-12-28 月 10:00>" "2026-12-28 10:00 Mon") ("<2027-01-01 金>" "2027-01-01 00:00 Fri") ("<2027-01-05 火 +1w>" "2027-01-05 00:00 Tue") ("<2026-12-30 mer.>" "2026-12-30 00:00 Wed") ("[2026-12-31 Do 23:59]" "2026-12-31 23:59 Thu") ("<2027-01-02>" "2027-01-02 00:00 Sat") ("<2027-01-03 日>" "2027-01-03 00:00 Sun") ("<2027-01-04 月>" "2027-01-04 00:00 Mon"))
shift: "* TODO 会議 <2026-12-29 Tue 10:00>"
sched: "SCHEDULED: <2027-01-10 Sun>"
abbrev: ("Sat Saturday Dec December AM" nil "<2027-01-01 Fri 10:00-11:30>")
custom: ("2027年01月01日 10:00" "2026年12月26日")
--- j
#+LANGUAGE: ja
#+TITLE: 予定
* TODO 会議 <2026-12-29 Tue 10:00>
SCHEDULED: <2027-01-10 Sun>
* 金曜 <2027-01-01 金>
DEADLINE: <2027-01-05 火 +1w>
* French <2026-12-30 mer.>
* German [2026-12-31 Do 23:59]
* plain <2027-01-02>
* range <2027-01-03 日>--<2027-01-04 月>
---
--- agenda
Week-agenda (W52):
Monday     21 December 2026 W52
Tuesday    22 December 2026
Wednesday  23 December 2026
Thursday   24 December 2026
Friday     25 December 2026
Saturday   26 December 2026
  j:          In  10 d.:  金曜 <2027-01-01 金>
Sunday     27 December 2026

---
agenda: t
--- agendaj
Week-agenda (W52):
2026年12月21日 (Mon)
2026年12月22日 (Tue)
2026年12月23日 (Wed)
2026年12月24日 (Thu)
2026年12月25日 (Fri)
2026年12月26日 (Sat)
  j:          In  10 d.:  金曜 <2027-01-01 金>
2026年12月27日 (Sun)

---
agendaj: t
ascii: t
--- j.txt
                                 ______

                                  予定

                                  root
                                 ______


目次
____

1. TODO 会議 <2026-12-29 Tue 10:00>
2. 金曜 <2027-01-01 Fri>
3. French <2026-12-30 Wed>
4. German [2026-12-31 Thu 23:59]
5. plain <2027-01-02 Sat>
6. range <2027-01-03 Sun>--<2027-01-04 Mon>


1 TODO 会議 <2026-12-29 Tue 10:00>
==================================


2 金曜 <2027-01-01 Fri>
=======================


3 French <2026-12-30 Wed>
=========================


4 German [2026-12-31 Thu 23:59]
===============================


5 plain <2027-01-02 Sat>
========================


6 range <2027-01-03 Sun>--<2027-01-04 Mon>
==========================================
---
html: t
--- j.html
<?xml version="1.0" encoding="utf-8"?>
<!DOCTYPE html PUBLIC "-//W3C//DTD XHTML 1.0 Strict//EN"
"http://www.w3.org/TR/xhtml1/DTD/xhtml1-strict.dtd">
<html xmlns="http://www.w3.org/1999/xhtml" lang="ja" xml:lang="ja">
<head>
<meta http-equiv="Content-Type" content="text/html;charset=utf-8" />
<meta name="viewport" content="width=device-width, initial-scale=1" />
<title>予定</title>
<meta name="author" content="root" />
<meta name="generator" content="Org Mode" />
</head>
<body>
<div id="content" class="content">
<h1 class="title">予定</h1>
<div id="table-of-contents" role="doc-toc">
<h2>&#30446;&#27425;</h2>
<div id="text-table-of-contents" role="doc-toc">
<ul>
<li><a href="#orgX">1. <span class="todo TODO">TODO</span> 会議 <span class="timestamp-wrapper"><span class="timestamp">&lt;2026-12-29 Tue 10:00&gt;</span></span></a></li>
<li><a href="#orgX">2. 金曜 <span class="timestamp-wrapper"><span class="timestamp">&lt;2027-01-01 Fri&gt;</span></span></a></li>
<li><a href="#orgX">3. French <span class="timestamp-wrapper"><span class="timestamp">&lt;2026-12-30 Wed&gt;</span></span></a></li>
<li><a href="#orgX">4. German <span class="timestamp-wrapper"><span class="timestamp">[2026-12-31 Thu 23:59]</span></span></a></li>
<li><a href="#orgX">5. plain <span class="timestamp-wrapper"><span class="timestamp">&lt;2027-01-02 Sat&gt;</span></span></a></li>
<li><a href="#orgX">6. range <span class="timestamp-wrapper"><span class="timestamp">&lt;2027-01-03 Sun&gt;&ndash;&lt;2027-01-04 Mon&gt;</span></span></a></li>
</ul>
</div>
</div>
<div id="outline-container-orgX" class="outline-2">
<h2 id="orgX"><span class="section-number-2">1.</span> <span class="todo TODO">TODO</span> 会議 <span class="timestamp-wrapper"><span class="timestamp">&lt;2026-12-29 Tue 10:00&gt;</span></span></h2>
<div class="outline-text-2" id="text-1">
</div>
</div>
<div id="outline-container-orgX" class="outline-2">
<h2 id="orgX"><span class="section-number-2">2.</span> 金曜 <span class="timestamp-wrapper"><span class="timestamp">&lt;2027-01-01 Fri&gt;</span></span></h2>
<div class="outline-text-2" id="text-2">
</div>
</div>
<div id="outline-container-orgX" class="outline-2">
<h2 id="orgX"><span class="section-number-2">3.</span> French <span class="timestamp-wrapper"><span class="timestamp">&lt;2026-12-30 Wed&gt;</span></span></h2>
</div>
<div id="outline-container-orgX" class="outline-2">
<h2 id="orgX"><span class="section-number-2">4.</span> German <span class="timestamp-wrapper"><span class="timestamp">[2026-12-31 Thu 23:59]</span></span></h2>
</div>
<div id="outline-container-orgX" class="outline-2">
<h2 id="orgX"><span class="section-number-2">5.</span> plain <span class="timestamp-wrapper"><span class="timestamp">&lt;2027-01-02 Sat&gt;</span></span></h2>
</div>
<div id="outline-container-orgX" class="outline-2">
<h2 id="orgX"><span class="section-number-2">6.</span> range <span class="timestamp-wrapper"><span class="timestamp">&lt;2027-01-03 Sun&gt;&ndash;&lt;2027-01-04 Mon&gt;</span></span></h2>
</div>
</div>
</body>
</html>
---
