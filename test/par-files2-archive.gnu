have: (t t)
tar-open: (tar-mode " drwxr-xr-x       u/g             0 src/
 -rw-r--r--       u/g             6 src/a.txt
 -rw-r--r--       u/g             5 src/b.txt
 drwxr-xr-x       u/g             0 src/sub/
 -rw-r--r--       u/g            10 src/sub/日本.txt
")
tar-next: "src/b.txt"
tar-extract: ("a.txt (t.tar)" text-mode "alpha
")
tar-copy: "beta
"
tar-delete: "src/
src/a.txt
src/sub/
src/sub/日本.txt
"
tar-rename: "src/
src/aa.txt
src/sub/
src/sub/日本.txt
"
tar-subedit: "alpha
more
"
targz: (tar-mode 5)
zip-open: (archive-mode "M    Mode     Si       Date&time         Filename
- ----------  --  --------------------  ----------------
  drwxr-xr-x   0   1-Jan-2020 12:00:00  src/
  -rw-r--r--   5   1-Jan-2020 12:00:00  src/b.txt
  drwxr-xr-x   0   1-Jan-2020 12:00:00  src/sub/
  -rw-r--r--  10   1-Jan-2020 12:00:00  src/sub/日本.txt
  -rw-r--r--   6   1-Jan-2020 12:00:00  src/a.txt
- ----------  --  --------------------  ----------------
              21                         5 files
")
zip-extract: ("a.txt (t.zip)" "alpha
")
zip-next: (ERR error ("Line does not describe a member of the archive"))
zip-extract-jp: "にほん
"
zip-edit: "beta
zz
"
zip-delete: "src/
src/b.txt
src/sub/
src/sub/日本.txt
"
