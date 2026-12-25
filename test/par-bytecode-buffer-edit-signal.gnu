delete/error outcome=(error error) calls=1 text="adefgh" point=2 undo-records=(("bc" . 2))
delete/error restored=t text="abcdefgh"
insert/error outcome=(error error) calls=1 text="abXYcdefgh" point=5 undo-records=((3 . 5))
insert/error restored=t text="abcdefgh"
indent/error outcome=(error error) calls=1 text="ab    cdefgh" point=7 undo-records=((3 . 7))
indent/error restored=t text="abcdefgh"
delete/throw outcome=hook-throw calls=1 text="adefgh" point=2 undo-records=(("bc" . 2))
delete/throw restored=t text="abcdefgh"
insert/throw outcome=hook-throw calls=1 text="abXYcdefgh" point=5 undo-records=((3 . 5))
insert/throw restored=t text="abcdefgh"
indent/throw outcome=hook-throw calls=1 text="ab    cdefgh" point=7 undo-records=((3 . 7))
indent/throw restored=t text="abcdefgh"
delete/quit outcome=(quit quit) calls=1 text="adefgh" point=2 undo-records=(("bc" . 2))
delete/quit restored=t text="abcdefgh"
insert/quit outcome=(quit quit) calls=1 text="abXYcdefgh" point=5 undo-records=((3 . 5))
insert/quit restored=t text="abcdefgh"
indent/quit outcome=(quit quit) calls=1 text="ab    cdefgh" point=7 undo-records=((3 . 7))
indent/quit restored=t text="abcdefgh"
