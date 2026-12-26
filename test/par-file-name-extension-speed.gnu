(case alpha.txt nil) "txt"
(case alpha.txt t) ".txt"
(case /long/path/with/abcdefghijklmnopqrstuvwxyzabcdefghijklmnopqrstuvwxyzabcdefghijklmnopqrstuvwxyzabcdefghijklmnopqrstuvwxyz.el nil) "el"
(case /long/path/with/abcdefghijklmnopqrstuvwxyzabcdefghijklmnopqrstuvwxyzabcdefghijklmnopqrstuvwxyzabcdefghijklmnopqrstuvwxyz.el t) ".el"
(case 文/字.txt nil) "txt"
(case 文/字.txt t) ".txt"
(case .profile nil) nil
(case .profile t) ""
(case file. nil) ""
(case file. t) "."
(case name.tar.gz nil) "gz"
(case name.tar.gz t) ".gz"
(case dir.with.dot/name nil) nil
(case dir.with.dot/name t) ""
(case foo.c~ nil) "c"
(case foo.c~ t) ".c"
(case foo.c.~42~ nil) "c"
(case foo.c.~42~ t) ".c"
(error-case nil) (error wrong-type-argument (stringp nil))
(error-case 5) (error wrong-type-argument (stringp 5))
match-data-preserved t
