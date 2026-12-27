root: "w"
responsible: Git
state-clean: up-to-date
state-edited: edited
state-unreg: unregistered
working-rev-len: 40
registered: (t nil)
mode-line: #(" Git:main" 1 9 (help-echo "Locally modified file under the Git version control system
Current revision: 0e55925da97826d7b48739be054aac9c03969102
mouse-1: Version Control menu" face vc-edited-state local-map (keymap (mode-line keymap (down-mouse-1 menu-item "Version Control" vc-menu-map :filter vc-menu-map-filter))) mouse-face mode-line-highlight))
diff: (diff-mode "diff --git a/a.txt b/a.txt
index
--- a/a.txt
+++ b/a.txt
@@ -1,3 +1,4 @@
 one
-two
+TWO
 three
+four
")
root-diff: 10
log: (vc-git-log-view-mode "commit HASH
Author: A U Thor <a@example.com>
Date:   Wed Jan 1 12:00:00 2020 +0000

    first commit
")
root-log: "*  (HEAD -> main)HASH..: A U Thor 2020-01-01 first commit
"
annotate: (vc-annotate-mode "^0e55925 (A U Thor 2020-01-01 1) bee
")
commit: (vc-git-log-edit-mode "Summary: 

second commit

body line
")
commit-finish: nil
after-commit: "HASH second commit
body line

HASH first commit

"
state-after: up-to-date
register: added
dir: "VC backend : Git
Working dir: ROOT/
Branch     : main
Stash      : Nothing stashed

                         ./
     added               new.txt

"
branches: ("main")
create-branch: ("topic" "main")
switch: ("main" "topic")
switch-topic: ("topic" "main")
tag: "v1
"
stash: "stash@{0}: On topic: wip
"
stash-list: ("             {0}: On topic: wip")
stash-pop: "stash me
"
revert: "one
TWO
three
four
"
find-revision: ("one
two
three
")
previous-rev: 6
rename: "R  b.txt -> c.txt
A  new.txt
?? a.txt.~main~1~
"
delete: "D  b.txt
A  new.txt
?? a.txt.~main~1~
?? c.txt~
"
