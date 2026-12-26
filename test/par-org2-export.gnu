exec: t
--- after exec
#+TITLE: 出力 Test
#+AUTHOR: me
#+OPTIONS: toc:2 ^:{}
* TODO Heading 日本語 :t1:
SCHEDULED: <2026-12-28 Mon 10:00>
:PROPERTIES:
:ID: UUID
:END:
Some *bold* /italic/ =verb= ~code~ +strike+ _under_ \alpha x^{2} a_{i}.
A link [[https://orgmode.org][Org]] and [[*Sub][to sub]] and [[id:UUID][self]] and <<target>> [[target]].
Footnote[fn:1]. Timestamp [2026-12-26 Sat] and <2026-12-27 Sun 09:00-10:00>.
** Sub
- one
- two :: desc
  1. nested
| a | 値 |
|---+----|
| 1 | 甲 |
#+BEGIN_SRC emacs-lisp :tangle out.el :results value
  (+ 1 2) ; 日本
#+END_SRC

#+RESULTS:
: 3

#+BEGIN_SRC sh :results output :exports both :tangle out.sh :shebang "#!/bin/sh"
  echo hello
  echo 世界
#+END_SRC

#+RESULTS:
: hello
: 世界

#+NAME: tbl
#+BEGIN_SRC emacs-lisp :results table :exports results
  '((a 1) (b 2))
#+END_SRC

#+RESULTS: tbl
| a | 1 |
| b | 2 |

#+BEGIN_EXAMPLE
  verbatim <x> & y
#+END_EXAMPLE
#+BEGIN_QUOTE
quoted 引用
#+END_QUOTE
[fn:1] footnote body 注.
---
tangle: ("DIR/out.sh" "DIR/out.el")
--- out.el
(+ 1 2) ; 日本
---
--- out.sh
#!/bin/sh
echo hello
echo 世界
---
mode: 493
html: t
--- a.html
<?xml version="1.0" encoding="utf-8"?>
<!DOCTYPE html PUBLIC "-//W3C//DTD XHTML 1.0 Strict//EN"
"http://www.w3.org/TR/xhtml1/DTD/xhtml1-strict.dtd">
<html xmlns="http://www.w3.org/1999/xhtml" lang="en" xml:lang="en">
<head>
<meta http-equiv="Content-Type" content="text/html;charset=utf-8" />
<meta name="viewport" content="width=device-width, initial-scale=1" />
<title>出力 Test</title>
<meta name="author" content="me" />
<meta name="generator" content="Org Mode" />
</head>
<body>
<div id="content" class="content">
<h1 class="title">出力 Test</h1>
<div id="table-of-contents" role="doc-toc">
<h2>Table of Contents</h2>
<div id="text-table-of-contents" role="doc-toc">
<ul>
<li><a href="#orgX">1. <span class="todo TODO">TODO</span> Heading 日本語&nbsp;&nbsp;&nbsp<span class="tag"><span class="t1">t1</span></span></a>
<ul>
<li><a href="#orgX">1.1. Sub</a></li>
</ul>
</li>
</ul>
</div>
</div>
<div id="outline-container-orgX" class="outline-2">
<h2 id="orgX"><span class="section-number-2">1.</span> <span class="todo TODO">TODO</span> Heading 日本語&nbsp;&nbsp;&nbsp<span class="tag"><span class="t1">t1</span></span></h2>
<div class="outline-text-2" id="text-1">
<p>
Some <b>bold</b> <i>italic</i> <code>verb</code> <code>code</code> <del>strike</del> <span class="underline">under</span> &alpha; x<sup>2</sup> a<sub>i</sub>.
A link <a href="https://orgmode.org">Org</a> and <a href="#orgX">to sub</a> and <a href="#orgX">self</a> and <a id="orgX"></a> <a href="#orgX">1</a>.
Footnote<sup><a id="fnr.1" class="footref" href="#fn.1" role="doc-backlink">1</a></sup>. Timestamp <span class="timestamp-wrapper"><span class="timestamp">[2026-12-26 Sat]</span></span> and <span class="timestamp-wrapper"><span class="timestamp">&lt;2026-12-27 Sun 09:00-10:00&gt;</span></span>.
</p>
</div>
<div id="outline-container-orgX" class="outline-3">
<h3 id="orgX"><span class="section-number-3">1.1.</span> Sub</h3>
<div class="outline-text-3" id="text-1-1">
<ul class="org-ul">
<li>one</li>
<li id="two">desc
<ol class="org-ol">
<li>nested</li>
</ol></li>
</ul>
<table border="2" cellspacing="0" cellpadding="6" rules="groups" frame="hsides">


<colgroup>
<col  class="org-right" />

<col  class="org-left" />
</colgroup>
<thead>
<tr>
<th scope="col" class="org-right">a</th>
<th scope="col" class="org-left">値</th>
</tr>
</thead>
<tbody>
<tr>
<td class="org-right">1</td>
<td class="org-left">甲</td>
</tr>
</tbody>
</table>
<div class="org-src-container">
<pre class="src src-emacs-lisp"><code>(+ 1 2) ; 日本
</code></pre>
</div>

<div class="org-src-container">
<pre class="src src-sh"><code>echo hello
echo 世界
</code></pre>
</div>

<pre class="example">
hello
世界
</pre>

<table border="2" cellspacing="0" cellpadding="6" rules="groups" frame="hsides">


<colgroup>
<col  class="org-left" />

<col  class="org-right" />
</colgroup>
<tbody>
<tr>
<td class="org-left">a</td>
<td class="org-right">1</td>
</tr>

<tr>
<td class="org-left">b</td>
<td class="org-right">2</td>
</tr>
</tbody>
</table>

<pre class="example" id="orgX">
verbatim &lt;x&gt; &amp; y
</pre>
<blockquote>
<p>
quoted 引用
</p>
</blockquote>
</div>
</div>
</div>
<div id="footnotes">
<h2 class="footnotes">Footnotes: </h2>
<div id="text-footnotes">

<div class="footdef"><sup><a id="fn.1" class="footnum" href="#fnr.1" role="doc-backlink">1</a></sup> <div class="footpara" role="doc-footnote"><p class="footpara">
footnote body 注.
</p></div></div>


</div>
</div></div>
</body>
</html>
---
latex: t
--- a.tex
% Intended LaTeX compiler: pdflatex
\documentclass[11pt]{article}

\usepackage[utf8]{inputenc}
\usepackage[T1]{fontenc}
\usepackage{graphicx}
\usepackage{longtable}
\usepackage{wrapfig}
\usepackage{rotating}
\usepackage[normalem]{ulem}
\usepackage{amsmath}
\usepackage{amssymb}
\usepackage{capt-of}
\usepackage{hyperref}
\author{me}
\date{\today}
\title{出力 Test}
\hypersetup{
 pdfauthor={me},
 pdftitle={出力 Test},
 pdfkeywords={},
 pdfsubject={},
 pdfcreator={},
 pdflang={English}}
\begin{document}

\maketitle
\setcounter{tocdepth}{2}
\tableofcontents

\section{{\bfseries\sffamily TODO} Heading 日本語\hfill{}\textsc{t1}}
\label{sec:orgX}
Some \textbf{bold} \emph{italic} \texttt{verb} \texttt{code} \sout{strike} \uline{under} \(\alpha\) x\textsuperscript{2} a\textsubscript{i}.
A link \href{https://orgmode.org}{Org} and \hyperref[sec:orgX]{to sub} and \hyperref[sec:orgX]{self} and \label{orgX} \ref{orgX}.
Footnote\footnote{footnote body 注.}. Timestamp \textit{{[}2026-12-26 Sat] } and \textit{<2026-12-27 Sun 09:00-10:00>}.
\subsection{Sub}
\label{sec:orgX}
\begin{itemize}
\item one
\item[{two}] desc
\begin{enumerate}
\item nested
\end{enumerate}
\end{itemize}
\begin{center}
\begin{tabular}{rl}
a & 値\\
\hline
1 & 甲\\
\end{tabular}
\end{center}
\begin{verbatim}
(+ 1 2) ; 日本
\end{verbatim}

\begin{verbatim}
echo hello
echo 世界
\end{verbatim}

\phantomsection
\label{orgX}
\begin{verbatim}
hello
世界
\end{verbatim}

\begin{table}[htbp]
\label{tab:orgX}
\centering
\begin{tabular}{lr}
a & 1\\
b & 2\\
\end{tabular}
\end{table}

\begin{verbatim}
verbatim <x> & y
\end{verbatim}
\begin{quote}
quoted 引用
\end{quote}
\end{document}
---
ascii: t
--- a.txt
                              ___________

                               出力 TEST

                                   me
                              ___________


Table of Contents
_________________

1. TODO Heading 日本語                                              :t1:
.. 1. Sub


1 TODO Heading 日本語                                               :t1:
=====================

  Some *bold* /italic/ `verb' `code' +strike+ _under_ alpha x^{2} a_{i}.
  A link [Org] and [to sub] and [self] and 1.  Footnote[1]. Timestamp
  [2026-12-26 Sat] and <2026-12-27 Sun 09:00-10:00>.


[Org] <https://orgmode.org>

[to sub] See section 1.1

[self] See section 1

1.1 Sub
~~~~~~~

  - one
  - desc
    1. nested
   a  値 
  -------
   1  甲 
  ,----
  | (+ 1 2) ; 日本
  `----

  ,----
  | echo hello
  | echo 世界
  `----

  ,----
  | hello
  | 世界
  `----

   a  1 
   b  2 

  ,----
  | verbatim <x> & y
  `----
        quoted 引用



Footnotes
_________

[1] footnote body 注.
---
md: t
--- a.md

# Table of Contents

1.  [Heading 日本語](#orgX):t1:
    1.  [Sub](#orgX)



<a id="orgX"></a>

# TODO Heading 日本語     :t1:

Some **bold** *italic* `verb` `code` <del>strike</del> <span class="underline">under</span> &alpha; x<sup>2</sup> a<sub>i</sub>.
A link [Org](https://orgmode.org) and [to sub](#orgX) and [self](#orgX) and <a id="orgX"></a> [1](#orgX).
Footnote<sup><a id="fnr.1" class="footref" href="#fn.1" role="doc-backlink">1</a></sup>. Timestamp <span class="timestamp-wrapper"><span class="timestamp">[2026-12-26 Sat]</span></span> and <span class="timestamp-wrapper"><span class="timestamp">&lt;2026-12-27 Sun 09:00-10:00&gt;</span></span>.


<a id="orgX"></a>

## Sub

-   one
-   **two:** desc
    1.  nested

<table border="2" cellspacing="0" cellpadding="6" rules="groups" frame="hsides">


<colgroup>
<col  class="org-right" />

<col  class="org-left" />
</colgroup>
<thead>
<tr>
<th scope="col" class="org-right">a</th>
<th scope="col" class="org-left">値</th>
</tr>
</thead>
<tbody>
<tr>
<td class="org-right">1</td>
<td class="org-left">甲</td>
</tr>
</tbody>
</table>

    (+ 1 2) ; 日本

    echo hello
    echo 世界

    hello
    世界

<table border="2" cellspacing="0" cellpadding="6" rules="groups" frame="hsides">


<colgroup>
<col  class="org-left" />

<col  class="org-right" />
</colgroup>
<tbody>
<tr>
<td class="org-left">a</td>
<td class="org-right">1</td>
</tr>

<tr>
<td class="org-left">b</td>
<td class="org-right">2</td>
</tr>
</tbody>
</table>

    verbatim <x> & y

> quoted 引用


# Footnotes

<sup><a id="fn.1" href="#fnr.1">1</a></sup> footnote body 注.
---
org: t
--- a.exp.org
#+options: toc:2 ^:{}
#+title: 出力 Test
#+author: me
* TODO Heading 日本語                                                       :t1:
Some *bold* /italic/ =verb= ~code~ +strike+ _under_ \alpha x^{2} a_{i}.
A link [[https://orgmode.org][Org]] and [[*Sub][to sub]] and [[id:UUID][self]] and <<target>> [[target]].
Footnote[fn:1]. Timestamp [2026-12-26 Sat]  and <2026-12-27 Sun 09:00-10:00>.

[fn:1] footnote body 注.
** Sub
- one
- two :: desc
  1. nested
| a | 値 |
|---+----|
| 1 | 甲 |
#+begin_src emacs-lisp :tangle out.el :results value
  (+ 1 2) ; 日本
#+end_src

#+begin_src sh :results output :exports both :tangle out.sh :shebang "#!/bin/sh"
  echo hello
  echo 世界
#+end_src

#+results: 
: hello
: 世界

#+results: tbl
| a | 1 |
| b | 2 |

#+begin_example
  verbatim <x> & y
#+end_example
#+begin_quote
quoted 引用
#+end_quote
---
icalendar: t
--- a.ics
BEGIN:VCALENDAR
VERSION:2.0
X-WR-CALNAME:a
PRODID:-//me//Emacs with Org mode//EN
X-WR-TIMEZONE:UTC
X-WR-CALDESC:出力 Test
CALSCALE:GREGORIAN
BEGIN:VEVENT
DTSTAMP:20261226T100000Z
UID:TS1-UUID
DTSTART:20261227T090000
DTEND:20261227T100000
SUMMARY:Heading 日本語
DESCRIPTION:Some *bold* /italic/ `verb' `code' +strike+ _under_ alpha x^{2}
  a_{i}.\nA link [Org] and [to sub] and [self] and 1.  Footnote. Timestamp\
 n[2026-12-26 Sat] and <2026-12-27 Sun 09:00-10:00>.
CATEGORIES:t1,a
END:VEVENT
BEGIN:VTODO
UID:TODO-UUID
DTSTAMP:20261226T100000Z
DTSTART:20261228T100000
SUMMARY:Heading 日本語
DESCRIPTION:Some *bold* /italic/ `verb' `code' +strike+ _under_ alpha x^{2}
  a_{i}.\nA link [Org] and [to sub] and [self] and 1.  Footnote. Timestamp\
 n[2026-12-26 Sat] and <2026-12-27 Sun 09:00-10:00>.
CATEGORIES:t1,a
SEQUENCE:1
PRIORITY:5
STATUS:NEEDS-ACTION
END:VTODO
END:VCALENDAR
---
link: "** Sub"
store: "file:DIR/a.org::*Heading 日本語"
idfind: "Heading 日本語"
newid: t
ts: "Footnote[fn:1]. Timestamp [2026-12-26 Sat] and <2027-01-28 Thu 09:00-10:00>."
