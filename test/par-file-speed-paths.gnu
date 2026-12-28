(file-name-directory "file-name-directory")
(file-name-nondirectory "file-name-nondirectory")
(file-name-as-directory "file-name-as-directory")
(directory-file-name "directory-file-name")
("" nil "")
("/" "/" "")
("a/" "a/" "")
("/a/b" "/a/" "b")
("文字/葉" "文字/" "葉")
("//x" "/b" "/base/dir/a/b/" "/base/dir/文字/葉")
("/absolute/é/文件.txt" t)
(wrong-type-argument (stringp 1))
"/absolute/é/文件.txt"
"/absolute/é/文件.txt"
"/base/dir/relative/a"
("/test-home" "/root/" t nil)
("a/" nil 233 233)
("./" "a/" "//" "a")
"/leaf"
(nil nil nil)
