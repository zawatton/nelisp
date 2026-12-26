("\\(?:a[bc]\\)" t 2 5 (error wrong-type-argument (stringp 4)) nil (error error ("Unknown rx symbol ‘bad’")))
