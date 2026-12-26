insert undo=t mod=nil log=((first 28 nil)) pt=7 mk=(1 3 4 5 8 10 11 16 22) ul=t
"one abtwo three
four five six
"
insert undo=t mod=t log=nil pt=7 mk=(1 3 4 5 10 12 13 18 24) ul=t
"one ababtwo three
four five six
"
insert undo=t mod=nil log=((first 32 nil)) pt=7 mk=(1 3 4 5 12 14 15 20 26) ul=t
"one abababtwo three
four five six
"
delete undo=t mod=nil log=((first 28 nil)) pt=4 mk=(1 3 4 4 4 4 5 10 16) ul=t
"one three
four five six
"
delete undo=t mod=t log=nil pt=4 mk=(1 3 4 4 4 4 4 6 12) ul=t
"oneee
four five six
"
delete undo=t mod=nil log=((first 20 nil)) pt=4 mk=(1 3 4 4 4 4 4 4 8) ul=t
"oneour five six
"
delete-char undo=t mod=nil log=((first 28 nil)) pt=5 mk=(1 3 4 5 5 7 8 13 19) ul=t
"one wo three
four five six
"
delete-char undo=t mod=t log=nil pt=5 mk=(1 3 4 5 5 6 7 12 18) ul=t
"one o three
four five six
"
delete-char undo=t mod=nil log=((first 26 nil)) pt=5 mk=(1 3 4 5 5 5 6 11 17) ul=t
"one  three
four five six
"
inhibit undo=t mod=nil log=nil pt=4 mk=(1 2 2 3 5 7 8 13 19) ul=t
"o ztwo three
four five six
"
inhibit undo=t mod=t log=nil pt=4 mk=(1 2 2 2 4 6 7 12 18) ul=t
"otzwo three
four five six
"
inhibit undo=t mod=nil log=nil pt=4 mk=(1 2 2 2 2 5 6 11 17) ul=t
"owzo three
four five six
"
replace undo=t mod=nil log=((first 28 nil)) pt=3 mk=(1 4 5 6 7 9 10 15 21) ul=t
"XYne two three
four five six
"
replace undo=t mod=t log=nil pt=6 mk=(1 4 6 7 8 10 11 16 22) ul=t
"XYnXY two three
four five six
"
replace undo=t mod=nil log=((first 30 nil)) pt=11 mk=(1 4 6 7 8 11 12 17 23) ul=t
"XYnXY twXY three
four five six
"
insert undo=nil mod=nil log=((first 28 nil)) pt=7 mk=(1 3 4 5 8 10 11 16 22) ul=((5 . 7) (t . 0))
"one abtwo three
four five six
"
insert undo=nil mod=t log=nil pt=7 mk=(1 3 4 5 10 12 13 18 24) ul=((5 . 7) (5 . 7) (t . 0))
"one ababtwo three
four five six
"
insert undo=nil mod=nil log=((first 32 nil)) pt=7 mk=(1 3 4 5 12 14 15 20 26) ul=((5 . 7) (t . 0) (5 . 7) (5 . 7) (t . 0))
"one abababtwo three
four five six
"
delete undo=nil mod=nil log=((first 28 nil)) pt=4 mk=(1 3 4 4 4 4 5 10 16) ul=((" two" . 4) (#<marker (moves after insertion) at 4 in  *temp*> . 4) (#<marker at 4 in  *temp*> . -1) (#<marker (moves after insertion) at 4 in  *temp*> . 2) (t . 0))
"one three
four five six
"
delete undo=nil mod=t log=nil pt=4 mk=(1 3 4 4 4 4 4 6 12) ul=((" thr" . 4) (#<marker (moves after insertion) at 4 in  *temp*> . 4) (#<marker (moves after insertion) at 4 in  *temp*> . 4) (#<marker (moves after insertion) at 4 in  *temp*> . 4) (#<marker at 4 in  *temp*> . -1) (" two" . 4) (#<marker (moves after insertion) at 4 in  *temp*> . 4) (#<marker at 4 in  *temp*> . -1) (#<marker (moves after insertion) at 4 in  *temp*> . 2) (t . 0))
"oneee
four five six
"
delete undo=nil mod=nil log=((first 20 nil)) pt=4 mk=(1 3 4 4 4 4 4 4 8) ul=(("ee
f" . 4) (#<marker (moves after insertion) at 4 in  *temp*> . 4) (#<marker (moves after insertion) at 4 in  *temp*> . 4) (#<marker (moves after insertion) at 4 in  *temp*> . 4) (#<marker (moves after insertion) at 4 in  *temp*> . 2) (t . 0) (" thr" . 4) (#<marker (moves after insertion) at 4 in  *temp*> . 4) (#<marker (moves after insertion) at 4 in  *temp*> . 4) (#<marker (moves after insertion) at 4 in  *temp*> . 4) (#<marker at 4 in  *temp*> . -1) (" two" . 4) (#<marker (moves after insertion) at 4 in  *temp*> . 4) (#<marker at 4 in  *temp*> . -1) (#<marker (moves after insertion) at 4 in  *temp*> . 2) (t . 0))
"oneour five six
"
delete-char undo=nil mod=nil log=((first 28 nil)) pt=5 mk=(1 3 4 5 5 7 8 13 19) ul=(("t" . 5) (t . 0))
"one wo three
four five six
"
delete-char undo=nil mod=t log=nil pt=5 mk=(1 3 4 5 5 6 7 12 18) ul=(("w" . 5) (#<marker (moves after insertion) at 5 in  *temp*> . 1) ("t" . 5) (t . 0))
"one o three
four five six
"
delete-char undo=nil mod=nil log=((first 26 nil)) pt=5 mk=(1 3 4 5 5 5 6 11 17) ul=(("o" . 5) (#<marker (moves after insertion) at 5 in  *temp*> . 1) (t . 0) ("w" . 5) (#<marker (moves after insertion) at 5 in  *temp*> . 1) ("t" . 5) (t . 0))
"one  three
four five six
"
inhibit undo=nil mod=nil log=nil pt=4 mk=(1 2 2 3 5 7 8 13 19) ul=(("ne" . 2) (#<marker at 2 in  *temp*> . -1) (5 . 6) (t . 0))
"o ztwo three
four five six
"
inhibit undo=nil mod=t log=nil pt=4 mk=(1 2 2 2 4 6 7 12 18) ul=((" z" . 2) (#<marker (moves after insertion) at 2 in  *temp*> . 2) (#<marker at 2 in  *temp*> . -1) (5 . 6) ("ne" . 2) (#<marker at 2 in  *temp*> . -1) (5 . 6) (t . 0))
"otzwo three
four five six
"
inhibit undo=nil mod=nil log=nil pt=4 mk=(1 2 2 2 2 5 6 11 17) ul=(("tz" . 2) (#<marker (moves after insertion) at 2 in  *temp*> . 2) (5 . 6) (t . 0) (" z" . 2) (#<marker (moves after insertion) at 2 in  *temp*> . 2) (#<marker at 2 in  *temp*> . -1) (5 . 6) ("ne" . 2) (#<marker at 2 in  *temp*> . -1) (5 . 6) (t . 0))
"owzo three
four five six
"
replace undo=nil mod=nil log=((first 28 nil)) pt=3 mk=(1 4 5 6 7 9 10 15 21) ul=(("o" . -1) (t . 0) (2 . 4) (t . 0))
"XYne two three
four five six
"
replace undo=nil mod=t log=nil pt=6 mk=(1 4 6 7 8 10 11 16 22) ul=(("e" . -4) (5 . 7) ("o" . -1) (t . 0) (2 . 4) (t . 0))
"XYnXY two three
four five six
"
replace undo=nil mod=nil log=((first 30 nil)) pt=11 mk=(1 4 6 7 8 11 12 17 23) ul=(("o" . -9) (t . 0) (10 . 12) (t . 0) ("e" . -4) (5 . 7) ("o" . -1) (t . 0) (2 . 4) (t . 0))
"XYnXY twXY three
four five six
"
keep (10 146 250) size 260 pt 146
