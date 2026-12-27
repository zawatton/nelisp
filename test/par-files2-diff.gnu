diff: (diff-mode "diff -u ROOT/a ROOT/b
--- ROOT/a
+++ ROOT/b
@@ -1,5 +1,5 @@
 l1
-l2
+l2 changed
 l3
 l4
 l5
@@ -7,6 +7,7 @@
 l7
 l8
 l9
-l10
+l10 new
 l11
 l12
+l13

Diff finished
")
hunk-nav: (3 10 19 10 3)
file-next: 118
bounds: (61 118)
source-loc: ("a" 0 (1 . 16) "l1
l2
l3
l4
l5
")
apply: "l1
l2 changed
l3
l4
l5
l6
l7
l8
l9
l10
l11
l12
"
apply-buffer: "l1
l2 changed
l3
l4
l5
l6
l7
l8
l9
l10 new
l11
l12
l13
"
reverse: "--- a
+++ a
@@ -1,5 +1,5 @@
 l1
-l2 changed
+l2
 l3
 l4
 l5
@@ -7,7 +7,6 @@
 l7
 l8
 l9
-l10 new
+l10
 l11
 l12
-l13
"
kill-hunk: "--- a
+++ a
@@ -7,6 +7,7 @@
 l7
 l8
 l9
-l10
+l10 new
 l11
 l12
+l13
"
split: "--- a
+++ a
@@ -1,2 +1,2 @@
 l1
-l2
+l2 changed
@@ -3,3 +3,3 @@
 l3
 l4
 l5
@@ -7,6 +7,7 @@
 l7
 l8
 l9
-l10
+l10 new
 l11
 l12
+l13
"
context: "*** a
--- a
***************
*** 1,5 ****
  l1
! l2
  l3
  l4
  l5
--- 1,5 ----
  l1
! l2 changed
  l3
  l4
  l5
***************
*** 7,12 ****
  l7
  l8
  l9
! l10
  l11
  l12
--- 7,13 ----
  l7
  l8
  l9
! l10 new
  l11
  l12
+ l13
"
back: "--- a
+++ a
@@ -1,5 +1,5 @@
 l1
-l2
+l2 changed
 l3
 l4
 l5
@@ -7,6 +7,7 @@
 l7
 l8
 l9
-l10
+l10 new
 l11
 l12
+l13
"
fixup: "--- a
+++ a
@@ -1,5 +1,6 @@
 l1
-l2
+extra
+l2 changed
 l3
 l4
 l5
@@ -7,6 +7,7 @@
 l7
 l8
 l9
-l10
+l10 new
 l11
 l12
+l13
"
refine: ((33 37 nil) (36 37 nil) (37 49 nil) (41 48 diff-refine-added))
font-lock: (diff-header diff-header diff-hunk-header diff-context diff-indicator-removed diff-indicator-added diff-context diff-context diff-context diff-hunk-header diff-context diff-context diff-context diff-indicator-removed diff-indicator-added diff-context diff-context diff-indicator-added)
goto-source: ("a" 2)
no-index: "diff -u ROOT/a ROOT/a

Diff 
"
diff-buffer-with-file: "
---
+++
@@ -1,3 +1,4 @@
+top
 l1
 l2 changed
 l3


"
smerge-next: (5 94 5)
smerge-keep-upper: "top
mine 1
same
mid
<<<<<<< HEAD
foo bar
=======
foo baz
>>>>>>> b2
end
"
smerge-keep-lower: "top
theirs 1
same
mid
<<<<<<< HEAD
foo bar
=======
foo baz
>>>>>>> b2
end
"
smerge-keep-base: "top
orig
same
mid
<<<<<<< HEAD
foo bar
=======
foo baz
>>>>>>> b2
end
"
smerge-keep-all: "top
mine 1
same
orig
same
theirs 1
same
mid
<<<<<<< HEAD
foo bar
=======
foo baz
>>>>>>> b2
end
"
smerge-keep-current: (ERR error ("Not inside a version"))
smerge-resolve: (ERR user-error ("Don’t know how to resolve"))
smerge-resolve-all: "top
<<<<<<< HEAD
mine 1
same
||||||| base
orig
same
=======
theirs 1
same
>>>>>>> branch
mid
foo baz
end
"
smerge-diff: "---
+++
@@ -1,2 +1,2 @@
-orig
+mine 1
 same
"
smerge-refine: ((18 22 nil) (18 30 nil) (61 67 nil) (61 75 nil) (107 115 nil) (111 114 nil) (123 131 nil) (127 130 nil))
ediff: ((ediff-mode 0) 0 "At end of the difference list" 0 "Sorry, comparison of identical variants is not what I am made for..." "l1
l2 changed
l3
l4
l5
l6
l7
l8
l9
l10 new
l11
l12
l13
" "Sorry, comparison of identical variants is not what I am made for..." "l1
l2 changed
l3
l4
l5
l6
l7
l8
l9
l10 new
l11
l12
l13
" "kill-region: Bad diff region number, 3.  Valid numbers are 1 to 0" 0)
