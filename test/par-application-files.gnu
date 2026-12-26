file-exists-p : t same
file-exists-p top: t same
file-exists-p top/: nil same
file-exists-p data: t same
file-exists-p data/: t same
file-exists-p data/deep/er/words.txt: t same
file-exists-p no: nil same
file-exists-p data/no/x: nil same
file-exists-p data/../top: t same
file-exists-p ./data/./deep//er: t same
file-exists-p data/.: t same
file-exists-p data/deep/..: t same
file-readable-p : t same
file-readable-p top: t same
file-readable-p top/: nil same
file-readable-p data: t same
file-readable-p data/: t same
file-readable-p data/deep/er/words.txt: t same
file-readable-p no: nil same
file-readable-p data/no/x: nil same
file-readable-p data/../top: t same
file-readable-p ./data/./deep//er: t same
file-readable-p data/.: t same
file-readable-p data/deep/..: t same
file-directory-p : t same
file-directory-p top: nil same
file-directory-p top/: nil same
file-directory-p data: t same
file-directory-p data/: t same
file-directory-p data/deep/er/words.txt: nil same
file-directory-p no: nil same
file-directory-p data/no/x: nil same
file-directory-p data/../top: nil same
file-directory-p ./data/./deep//er: t same
file-directory-p data/.: t same
file-directory-p data/deep/..: t same
file-accessible-directory-p : t same
file-accessible-directory-p top: nil same
file-accessible-directory-p top/: nil same
file-accessible-directory-p data: t same
file-accessible-directory-p data/: t same
file-accessible-directory-p data/deep/er/words.txt: nil same
file-accessible-directory-p no: nil same
file-accessible-directory-p data/no/x: nil same
file-accessible-directory-p data/../top: nil same
file-accessible-directory-p ./data/./deep//er: t same
file-accessible-directory-p data/.: t same
file-accessible-directory-p data/deep/..: t same
file-regular-p : nil same
file-regular-p top: t same
file-regular-p top/: t same
file-regular-p data: nil same
file-regular-p data/: nil same
file-regular-p data/deep/er/words.txt: t same
file-regular-p no: nil same
file-regular-p data/no/x: nil same
file-regular-p data/../top: t same
file-regular-p ./data/./deep//er: nil same
file-regular-p data/.: nil same
file-regular-p data/deep/..: nil same
file-symlink-p : nil same
file-symlink-p top: nil same
file-symlink-p top/: nil same
file-symlink-p data: nil same
file-symlink-p data/: nil same
file-symlink-p data/deep/er/words.txt: nil same
file-symlink-p no: nil same
file-symlink-p data/no/x: nil same
file-symlink-p data/../top: nil same
file-symlink-p ./data/./deep//er: nil same
file-symlink-p data/.: nil same
file-symlink-p data/deep/..: nil same
file-executable-p : t same
file-executable-p top: nil same
file-executable-p top/: nil same
file-executable-p data: t same
file-executable-p data/: t same
file-executable-p data/deep/er/words.txt: nil same
file-executable-p no: nil same
file-executable-p data/no/x: nil same
file-executable-p data/../top: nil same
file-executable-p ./data/./deep//er: t same
file-executable-p data/.: t same
file-executable-p data/deep/..: t same
expand-file-name : "ROOT/" same
expand-file-name top: "ROOT/top" same
expand-file-name top/: "ROOT/top/" same
expand-file-name data: "ROOT/data" same
expand-file-name data/: "ROOT/data/" same
expand-file-name data/deep/er/words.txt: "ROOT/data/deep/er/words.txt" same
expand-file-name no: "ROOT/no" same
expand-file-name data/no/x: "ROOT/data/no/x" same
expand-file-name data/../top: "ROOT/top" same
expand-file-name ./data/./deep//er: "ROOT/data/deep/er" same
expand-file-name data/.: "ROOT/data" same
expand-file-name data/deep/..: "ROOT/data" same
file-truename : "ROOT/" same
file-truename top: "ROOT/top" same
file-truename top/: "ROOT/top/" same
file-truename data: "ROOT/data" same
file-truename data/: "ROOT/data/" same
file-truename data/deep/er/words.txt: "ROOT/data/deep/er/words.txt" same
file-truename no: "ROOT/no" same
file-truename data/no/x: "ROOT/data/no/x" same
file-truename data/../top: "ROOT/top" same
file-truename ./data/./deep//er: "ROOT/data/deep/er" same
file-truename data/.: "ROOT/data" same
file-truename data/deep/..: "ROOT/data" same
file-name-directory : "ROOT/" same
file-name-directory top: "ROOT/" same
file-name-directory top/: "ROOT/top/" same
file-name-directory data: "ROOT/" same
file-name-directory data/: "ROOT/data/" same
file-name-directory data/deep/er/words.txt: "ROOT/data/deep/er/" same
file-name-directory no: "ROOT/" same
file-name-directory data/no/x: "ROOT/data/no/" same
file-name-directory data/../top: "ROOT/data/../" same
file-name-directory ./data/./deep//er: "ROOT/./data/./deep//" same
file-name-directory data/.: "ROOT/data/" same
file-name-directory data/deep/..: "ROOT/data/deep/" same
file-name-nondirectory : "" same
file-name-nondirectory top: "top" same
file-name-nondirectory top/: "" same
file-name-nondirectory data: "data" same
file-name-nondirectory data/: "" same
file-name-nondirectory data/deep/er/words.txt: "words.txt" same
file-name-nondirectory no: "no" same
file-name-nondirectory data/no/x: "x" same
file-name-nondirectory data/../top: "top" same
file-name-nondirectory ./data/./deep//er: "er" same
file-name-nondirectory data/.: "." same
file-name-nondirectory data/deep/..: ".." same
file-name-as-directory : "ROOT/" same
file-name-as-directory top: "ROOT/top/" same
file-name-as-directory top/: "ROOT/top/" same
file-name-as-directory data: "ROOT/data/" same
file-name-as-directory data/: "ROOT/data/" same
file-name-as-directory data/deep/er/words.txt: "ROOT/data/deep/er/words.txt/" same
file-name-as-directory no: "ROOT/no/" same
file-name-as-directory data/no/x: "ROOT/data/no/x/" same
file-name-as-directory data/../top: "ROOT/data/../top/" same
file-name-as-directory ./data/./deep//er: "ROOT/./data/./deep//er/" same
file-name-as-directory data/.: "ROOT/data/./" same
file-name-as-directory data/deep/..: "ROOT/data/deep/../" same
directory-file-name : "ROOT" same
directory-file-name top: "ROOT/top" same
directory-file-name top/: "ROOT/top" same
directory-file-name data: "ROOT/data" same
directory-file-name data/: "ROOT/data" same
directory-file-name data/deep/er/words.txt: "ROOT/data/deep/er/words.txt" same
directory-file-name no: "ROOT/no" same
directory-file-name data/no/x: "ROOT/data/no/x" same
directory-file-name data/../top: "ROOT/data/../top" same
directory-file-name ./data/./deep//er: "ROOT/./data/./deep//er" same
directory-file-name data/.: "ROOT/data/." same
directory-file-name data/deep/..: "ROOT/data/deep/.." same
file-remote-p : nil same
file-remote-p top: nil same
file-remote-p top/: nil same
file-remote-p data: nil same
file-remote-p data/: nil same
file-remote-p data/deep/er/words.txt: nil same
file-remote-p no: nil same
file-remote-p data/no/x: nil same
file-remote-p data/../top: nil same
file-remote-p ./data/./deep//er: nil same
file-remote-p data/.: nil same
file-remote-p data/deep/..: nil same
file-name-absolute-p : t same
file-name-absolute-p top: t same
file-name-absolute-p top/: t same
file-name-absolute-p data: t same
file-name-absolute-p data/: t same
file-name-absolute-p data/deep/er/words.txt: t same
file-name-absolute-p no: t same
file-name-absolute-p data/no/x: t same
file-name-absolute-p data/../top: t same
file-name-absolute-p ./data/./deep//er: t same
file-name-absolute-p data/.: t same
file-name-absolute-p data/deep/..: t same
directory-files : ("." ".." "data" "lisp" "top") same
directory-files data: ("." ".." "bytes.bin" "deep" "dos.txt" "latin.txt") same
directory-files data/deep/: ("." ".." "empty" "er") same
directory-files top: (signal file-error "Opening directory" "Not a directory" "ROOT/top") same
directory-files no: (signal file-missing "Opening directory" "No such file or directory" "ROOT/no") same
directory-files data/deep/er: ("." ".." "words.txt") same
(lambda (name) (directory-files name t)) : ("ROOT/." "ROOT/.." "ROOT/data" "ROOT/lisp" "ROOT/top") same
(lambda (name) (directory-files name t)) data: ("ROOT/data/." "ROOT/data/.." "ROOT/data/bytes.bin" "ROOT/data/deep" "ROOT/data/dos.txt" "ROOT/data/latin.txt") same
(lambda (name) (directory-files name t)) data/deep/: ("ROOT/data/deep/." "ROOT/data/deep/.." "ROOT/data/deep/empty" "ROOT/data/deep/er") same
(lambda (name) (directory-files name t)) top: (signal file-error "Opening directory" "Not a directory" "ROOT/top") same
(lambda (name) (directory-files name t)) no: (signal file-missing "Opening directory" "No such file or directory" "ROOT/no") same
(lambda (name) (directory-files name t)) data/deep/er: ("ROOT/data/deep/er/." "ROOT/data/deep/er/.." "ROOT/data/deep/er/words.txt") same
(lambda (name) (directory-files name nil \.txt\')) : nil same
(lambda (name) (directory-files name nil \.txt\')) data: ("dos.txt" "latin.txt") same
(lambda (name) (directory-files name nil \.txt\')) data/deep/: nil same
(lambda (name) (directory-files name nil \.txt\')) top: (signal file-error "Opening directory" "Not a directory" "ROOT/top") same
(lambda (name) (directory-files name nil \.txt\')) no: (signal file-missing "Opening directory" "No such file or directory" "ROOT/no") same
(lambda (name) (directory-files name nil \.txt\')) data/deep/er: ("words.txt") same
(lambda (name) (length (directory-files name nil nil nil 2))) : 2 same
(lambda (name) (length (directory-files name nil nil nil 2))) data: 2 same
(lambda (name) (length (directory-files name nil nil nil 2))) data/deep/: 2 same
(lambda (name) (length (directory-files name nil nil nil 2))) top: (signal file-error "Opening directory" "Not a directory" "ROOT/top") same
(lambda (name) (length (directory-files name nil nil nil 2))) no: (signal file-missing "Opening directory" "No such file or directory" "ROOT/no") same
(lambda (name) (length (directory-files name nil nil nil 2))) data/deep/er: 2 same
(lambda (name) (directory-files-recursively name s)) : ("ROOT/data/deep/er/words.txt" "ROOT/data/bytes.bin" "ROOT/data/dos.txt") same
(lambda (name) (directory-files-recursively name s)) data: ("ROOT/data/deep/er/words.txt" "ROOT/data/bytes.bin" "ROOT/data/dos.txt") same
(lambda (name) (directory-files-recursively name s)) data/deep/: ("ROOT/data/deep/er/words.txt") same
(lambda (name) (directory-files-recursively name s)) top: (signal file-error "Opening directory" "Not a directory" "ROOT/top") same
(lambda (name) (directory-files-recursively name s)) no: (signal file-missing "Opening directory" "No such file or directory" "ROOT/no") same
(lambda (name) (directory-files-recursively name s)) data/deep/er: ("ROOT/data/deep/er/words.txt") same
(lambda (name) (sort (file-name-all-completions d name) #'string<)) : ("data/") same
(lambda (name) (sort (file-name-all-completions d name) #'string<)) data: ("deep/" "dos.txt") same
(lambda (name) (sort (file-name-all-completions d name) #'string<)) data/deep/: nil same
(lambda (name) (sort (file-name-all-completions d name) #'string<)) top: (signal file-error "Opening directory" "Not a directory" "ROOT/top") same
(lambda (name) (sort (file-name-all-completions d name) #'string<)) no: (signal file-missing "Opening directory" "No such file or directory" "ROOT/no") same
(lambda (name) (sort (file-name-all-completions d name) #'string<)) data/deep/er: nil same
(lambda (name) (file-name-completion d name)) : "data/" same
(lambda (name) (file-name-completion d name)) data: "d" same
(lambda (name) (file-name-completion d name)) data/deep/: nil same
(lambda (name) (file-name-completion d name)) top: (signal file-error "Opening directory" "Not a directory" "ROOT/top") same
(lambda (name) (file-name-completion d name)) no: (signal file-missing "Opening directory" "No such file or directory" "ROOT/no") same
(lambda (name) (file-name-completion d name)) data/deep/er: nil same
(lambda (name) (mapcar #'car (directory-files-and-attributes name))) : ("." ".." "data" "lisp" "top") same
(lambda (name) (mapcar #'car (directory-files-and-attributes name))) data: ("." ".." "bytes.bin" "deep" "dos.txt" "latin.txt") same
(lambda (name) (mapcar #'car (directory-files-and-attributes name))) data/deep/: ("." ".." "empty" "er") same
(lambda (name) (mapcar #'car (directory-files-and-attributes name))) top: (signal file-error "Opening directory" "Not a directory" "ROOT/top") same
(lambda (name) (mapcar #'car (directory-files-and-attributes name))) no: (signal file-missing "Opening directory" "No such file or directory" "ROOT/no") same
(lambda (name) (mapcar #'car (directory-files-and-attributes name))) data/deep/er: ("." ".." "words.txt") same
(lambda (name) (with-temp-buffer (list (insert-file-contents name) (buffer-string) (point)))) top: (("ROOT/top" 10) "0123456789" 1) same
(lambda (name) (with-temp-buffer (list (insert-file-contents name) (buffer-string) (point)))) data/deep/er/words.txt: (("ROOT/data/deep/er/words.txt" 12) "zürich
bern
" 1) same
(lambda (name) (with-temp-buffer (list (insert-file-contents name) (buffer-string) (point)))) data/deep/empty: (("ROOT/data/deep/empty" 0) "" 1) same
(lambda (name) (with-temp-buffer (list (insert-file-contents name) (buffer-string) (point)))) data/dos.txt: (("ROOT/data/dos.txt" 8) "one
two
" 1) same
(lambda (name) (with-temp-buffer (list (insert-file-contents name) (buffer-string) (point)))) data/bytes.bin: (("ROOT/data/bytes.bin" 6) " \377\200

" 1) same
(lambda (name) (with-temp-buffer (list (insert-file-contents name) (buffer-string) (point)))) data/latin.txt: (("ROOT/data/latin.txt" 5) #("café
" 0 5 (charset iso-8859-1)) 1) same
(lambda (name) (with-temp-buffer (list (insert-file-contents name) (buffer-string) (point)))) no: (signal file-missing "Opening input file" "No such file or directory" "ROOT/no") same
(lambda (name) (with-temp-buffer (list (insert-file-contents name) (buffer-string) (point)))) data: (signal file-error "Read error" "Is a directory" "ROOT/data") same
(lambda (name) (with-temp-buffer (insert-file-contents name) (and (string-match-p [^[:ascii:]] (buffer-string)) buffer-file-coding-system))) top: nil same
(lambda (name) (with-temp-buffer (insert-file-contents name) (and (string-match-p [^[:ascii:]] (buffer-string)) buffer-file-coding-system))) data/deep/er/words.txt: utf-8-unix same
(lambda (name) (with-temp-buffer (insert-file-contents name) (and (string-match-p [^[:ascii:]] (buffer-string)) buffer-file-coding-system))) data/deep/empty: nil same
(lambda (name) (with-temp-buffer (insert-file-contents name) (and (string-match-p [^[:ascii:]] (buffer-string)) buffer-file-coding-system))) data/dos.txt: nil same
(lambda (name) (with-temp-buffer (insert-file-contents name) (and (string-match-p [^[:ascii:]] (buffer-string)) buffer-file-coding-system))) data/bytes.bin: no-conversion same
(lambda (name) (with-temp-buffer (insert-file-contents name) (and (string-match-p [^[:ascii:]] (buffer-string)) buffer-file-coding-system))) data/latin.txt: iso-latin-1-unix same
(lambda (name) (with-temp-buffer (insert-file-contents name) (and (string-match-p [^[:ascii:]] (buffer-string)) buffer-file-coding-system))) no: (signal file-missing "Opening input file" "No such file or directory" "ROOT/no") same
(lambda (name) (with-temp-buffer (insert-file-contents name) (and (string-match-p [^[:ascii:]] (buffer-string)) buffer-file-coding-system))) data: (signal file-error "Read error" "Is a directory" "ROOT/data") same
(lambda (name) (with-temp-buffer (set-buffer-multibyte nil) (list (insert-file-contents-literally name nil 2 5) (buffer-string)))) top: (("ROOT/top" 3) "234") same
(lambda (name) (with-temp-buffer (set-buffer-multibyte nil) (list (insert-file-contents-literally name nil 2 5) (buffer-string)))) data/deep/er/words.txt: (("ROOT/data/deep/er/words.txt" 3) "\274ri") same
(lambda (name) (with-temp-buffer (set-buffer-multibyte nil) (list (insert-file-contents-literally name nil 2 5) (buffer-string)))) data/deep/empty: (("ROOT/data/deep/empty" 0) "") same
(lambda (name) (with-temp-buffer (set-buffer-multibyte nil) (list (insert-file-contents-literally name nil 2 5) (buffer-string)))) data/dos.txt: (("ROOT/data/dos.txt" 3) "e
") same
(lambda (name) (with-temp-buffer (set-buffer-multibyte nil) (list (insert-file-contents-literally name nil 2 5) (buffer-string)))) data/bytes.bin: (("ROOT/data/bytes.bin" 3) "\200
") same
(lambda (name) (with-temp-buffer (set-buffer-multibyte nil) (list (insert-file-contents-literally name nil 2 5) (buffer-string)))) data/latin.txt: (("ROOT/data/latin.txt" 3) "f\351
") same
(lambda (name) (with-temp-buffer (set-buffer-multibyte nil) (list (insert-file-contents-literally name nil 2 5) (buffer-string)))) no: (signal file-missing "Opening input file" "No such file or directory" "ROOT/no") same
(lambda (name) (with-temp-buffer (set-buffer-multibyte nil) (list (insert-file-contents-literally name nil 2 5) (buffer-string)))) data: (signal file-error "Read error" "Is a directory" "ROOT/data") same
(lambda (name) (with-temp-buffer (insert abc) (goto-char 2) (list (insert-file-contents name) (buffer-string) (point)))) top: (("ROOT/top" 10) "a0123456789bc" 2) same
(lambda (name) (with-temp-buffer (insert abc) (goto-char 2) (list (insert-file-contents name) (buffer-string) (point)))) data/deep/er/words.txt: (("ROOT/data/deep/er/words.txt" 12) "azürich
bern
bc" 2) same
(lambda (name) (with-temp-buffer (insert abc) (goto-char 2) (list (insert-file-contents name) (buffer-string) (point)))) data/deep/empty: (("ROOT/data/deep/empty" 0) "abc" 2) same
(lambda (name) (with-temp-buffer (insert abc) (goto-char 2) (list (insert-file-contents name) (buffer-string) (point)))) data/dos.txt: (("ROOT/data/dos.txt" 8) "aone
two
bc" 2) same
(lambda (name) (with-temp-buffer (insert abc) (goto-char 2) (list (insert-file-contents name) (buffer-string) (point)))) data/bytes.bin: (("ROOT/data/bytes.bin" 6) "a \377\200

bc" 2) same
(lambda (name) (with-temp-buffer (insert abc) (goto-char 2) (list (insert-file-contents name) (buffer-string) (point)))) data/latin.txt: (("ROOT/data/latin.txt" 5) #("acafé
bc" 1 6 (charset iso-8859-1)) 2) same
(lambda (name) (with-temp-buffer (insert abc) (goto-char 2) (list (insert-file-contents name) (buffer-string) (point)))) no: (signal file-missing "Opening input file" "No such file or directory" "ROOT/no") same
(lambda (name) (with-temp-buffer (insert abc) (goto-char 2) (list (insert-file-contents name) (buffer-string) (point)))) data: (signal file-error "Read error" "Is a directory" "ROOT/data") same
(lambda (name) (with-temp-buffer (insert abc) (list (insert-file-contents name nil nil nil t) (buffer-string)))) top: (("ROOT/top" 10) "0123456789") same
(lambda (name) (with-temp-buffer (insert abc) (list (insert-file-contents name nil nil nil t) (buffer-string)))) data/deep/er/words.txt: (("ROOT/data/deep/er/words.txt" 12) "zürich
bern
") same
(lambda (name) (with-temp-buffer (insert abc) (list (insert-file-contents name nil nil nil t) (buffer-string)))) data/deep/empty: (("ROOT/data/deep/empty" 0) "") same
(lambda (name) (with-temp-buffer (insert abc) (list (insert-file-contents name nil nil nil t) (buffer-string)))) data/dos.txt: (("ROOT/data/dos.txt" 8) "one
two
") same
(lambda (name) (with-temp-buffer (insert abc) (list (insert-file-contents name nil nil nil t) (buffer-string)))) data/bytes.bin: (("ROOT/data/bytes.bin" 6) " \377\200

") same
(lambda (name) (with-temp-buffer (insert abc) (list (insert-file-contents name nil nil nil t) (buffer-string)))) data/latin.txt: (("ROOT/data/latin.txt" 5) #("café
" 0 5 (charset iso-8859-1))) same
(lambda (name) (with-temp-buffer (insert abc) (list (insert-file-contents name nil nil nil t) (buffer-string)))) no: (signal file-missing "Opening input file" "No such file or directory" "ROOT/no") same
(lambda (name) (with-temp-buffer (insert abc) (list (insert-file-contents name nil nil nil t) (buffer-string)))) data: (signal file-error "Read error" "Is a directory" "ROOT/data") same
(lambda (name) (with-temp-buffer (let ((coding-system-for-read 'latin-1)) (insert-file-contents name)) (buffer-string))) top: "0123456789" same
(lambda (name) (with-temp-buffer (let ((coding-system-for-read 'latin-1)) (insert-file-contents name)) (buffer-string))) data/deep/er/words.txt: #("zÃ¼rich
bern
" 0 13 (charset iso-8859-1)) same
(lambda (name) (with-temp-buffer (let ((coding-system-for-read 'latin-1)) (insert-file-contents name)) (buffer-string))) data/deep/empty: "" same
(lambda (name) (with-temp-buffer (let ((coding-system-for-read 'latin-1)) (insert-file-contents name)) (buffer-string))) data/dos.txt: "one
two
" same
(lambda (name) (with-temp-buffer (let ((coding-system-for-read 'latin-1)) (insert-file-contents name)) (buffer-string))) data/bytes.bin: #(" ÿ

" 0 6 (charset iso-8859-1)) same
(lambda (name) (with-temp-buffer (let ((coding-system-for-read 'latin-1)) (insert-file-contents name)) (buffer-string))) data/latin.txt: #("café
" 0 5 (charset iso-8859-1)) same
(lambda (name) (with-temp-buffer (let ((coding-system-for-read 'latin-1)) (insert-file-contents name)) (buffer-string))) no: (signal file-missing "Opening input file" "No such file or directory" "ROOT/no") same
(lambda (name) (with-temp-buffer (let ((coding-system-for-read 'latin-1)) (insert-file-contents name)) (buffer-string))) data: (signal file-error "Read error" "Is a directory" "ROOT/data") same
(lambda (name) (and (file-regular-p name) (file-attribute-size (file-attributes name)))) top: 10 same
(lambda (name) (and (file-regular-p name) (file-attribute-size (file-attributes name)))) data/deep/er/words.txt: 13 same
(lambda (name) (and (file-regular-p name) (file-attribute-size (file-attributes name)))) data/deep/empty: 0 same
(lambda (name) (and (file-regular-p name) (file-attribute-size (file-attributes name)))) data/dos.txt: 10 same
(lambda (name) (and (file-regular-p name) (file-attribute-size (file-attributes name)))) data/bytes.bin: 6 same
(lambda (name) (and (file-regular-p name) (file-attribute-size (file-attributes name)))) data/latin.txt: 5 same
(lambda (name) (and (file-regular-p name) (file-attribute-size (file-attributes name)))) no: nil same
(lambda (name) (and (file-regular-p name) (file-attribute-size (file-attributes name)))) data: nil same
(lambda (name) (file-attribute-type (file-attributes name))) top: nil same
(lambda (name) (file-attribute-type (file-attributes name))) data/deep/er/words.txt: nil same
(lambda (name) (file-attribute-type (file-attributes name))) data/deep/empty: nil same
(lambda (name) (file-attribute-type (file-attributes name))) data/dos.txt: nil same
(lambda (name) (file-attribute-type (file-attributes name))) data/bytes.bin: nil same
(lambda (name) (file-attribute-type (file-attributes name))) data/latin.txt: nil same
(lambda (name) (file-attribute-type (file-attributes name))) no: nil same
(lambda (name) (file-attribute-type (file-attributes name))) data: t same
(lambda (name) (access-file name Reading)) top: nil same
(lambda (name) (access-file name Reading)) data/deep/er/words.txt: nil same
(lambda (name) (access-file name Reading)) data/deep/empty: nil same
(lambda (name) (access-file name Reading)) data/dos.txt: nil same
(lambda (name) (access-file name Reading)) data/bytes.bin: nil same
(lambda (name) (access-file name Reading)) data/latin.txt: nil same
(lambda (name) (access-file name Reading)) no: (signal file-missing "Reading" "No such file or directory" "ROOT/no") same
(lambda (name) (access-file name Reading)) data: nil same
visit: ("ROOT/data/deep/er/words.txt" "words.txt" "zürich
bern
" nil "ROOT/data/deep/er/" t) same
relative: (t "ROOT/y" "ROOT" "ROOT" "ROOT/lisp/data" t "34") same
copy: " \377\200

" same
newer: (t nil) same
(lambda (name) (load name nil t)) lisp/par-app-nothing: t same
(lambda (name) (load name nil t)) lisp/par-app-nothing.el: t same
(lambda (name) (load name nil t)) lisp/no: (signal file-missing "Cannot open load file" "No such file or directory" "ROOT/lisp/no") same
(lambda (name) (load name nil t)) top: t same
(lambda (name) (load name t t)) lisp/par-app-nothing: t same
(lambda (name) (load name t t)) lisp/par-app-nothing.el: t same
(lambda (name) (load name t t)) lisp/no: nil same
(lambda (name) (load name t t)) top: t same
(lambda (name) (load name nil t t)) lisp/par-app-nothing: (signal file-missing "Cannot open load file" "No such file or directory" "ROOT/lisp/par-app-nothing") same
(lambda (name) (load name nil t t)) lisp/par-app-nothing.el: t same
(lambda (name) (load name nil t t)) lisp/no: (signal file-missing "Cannot open load file" "No such file or directory" "ROOT/lisp/no") same
(lambda (name) (load name nil t t)) top: t same
(lambda (name) (load name t t nil t)) lisp/par-app-nothing: t same
(lambda (name) (load name t t nil t)) lisp/par-app-nothing.el: t same
(lambda (name) (load name t t nil t)) lisp/no: nil same
(lambda (name) (load name t t nil t)) top: t same
locate-library: ("ROOT/lisp/par-app-one.el" nil) same
locate-file: "ROOT/lisp/par-app-two.el" same
require: (par-app-one ("ä" 1) ("ROOT/lisp/par-app-one.el" t) "ROOT/lisp/par-app-two.el") same
require absent: (signal file-missing "Cannot open load file" "No such file or directory" "par-app-no") same
require nothing: error same
load after: t same
load lisp/par-app-broken nil: (end-of-file)
load lisp/par-app-broken t: (end-of-file)
load lisp/par-app-broken.el nil: (end-of-file)
load lisp/par-app-broken.el t: (end-of-file)
load lisp nil: (file-error "Cannot open load file" "Is a directory" "/application:/lisp")
load lisp t: (no-error nil)
load data/deep/ nil: (file-error "Cannot open load file" "Is a directory" "/application:/data/deep/")
load data/deep/ t: (no-error nil)
write-region: "(file-error \"Opening output file\" \"Read-only file system\" \"/application:/new\")"
delete-file: "(file-error \"Removing old name\" \"Read-only file system\" \"/application:/top\")"
rename-file: "(file-error \"Renaming\" \"Read-only file system\" \"/application:/top\")"
rename-file: "(file-error \"Renaming\" \"Read-only file system\" \"WORK/program.exe\")"
copy-file: "(file-error \"Copying file\" \"Read-only file system\" \"WORK/program.exe\" \"/application:/x\")"
make-directory: "(file-error \"Creating directory\" \"Read-only file system\" \"/application:/new\")"
delete-directory: "(file-error \"Removing directory\" \"Read-only file system\" \"/application:/data\")"
set-file-modes: "(file-error \"Doing chmod\" \"Read-only file system\" \"/application:/top\")"
file-writable-p: "nil"
file-modes: "292"
file-modes: "365"
nelisp-application-file: "\"/application:/data/x\""
