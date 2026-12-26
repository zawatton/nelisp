== ruby.rb ruby-mode
lines 574 574
changed 0
== sql.sql sql-mode
lines 37 37
4 "id          INTEGER PRIMARY KEY,"
5 "name        VARCHAR(80) NOT NULL,"
6 "born        DATE DEFAULT NULL"
10 "id          INTEGER PRIMARY KEY,"
11 "author_id   INTEGER REFERENCES author (id),"
12 "title       TEXT NOT NULL,"
13 "price       NUMERIC(8, 2) CHECK (price > 0)"
18 "FROM author a"
19 "JOIN book b ON b.author_id = a.id"
20 "WHERE b.price IS NOT NULL"
21 "ORDER BY a.name, b.price DESC;"
24 "with a block comment. */"
27 "IF who IS NULL THEN"
28 "RETURN 0;"
29 "END IF;"
30 "RETURN (SELECT SUM(price) FROM book WHERE author_id = who);"
changed 16
== css.css css-mode
lines 34 34
7 "    --accent: #336699;"
11 "    margin: 0;"
12 "    font-family: \"Helvetica Neue\", Arial, sans-serif;"
13 "    color: var(--accent);"
17 "    content: \" \\2192\";"
18 "    color: rgb(255, 0, 0) !important;"
22 "    .nav > li + li,"
23 "    #main [data-kind=\"x\"] {"
24 "	display: none;"
25 "	width: calc(100% - 2em);"
26 "    }"
30 "    from { opacity: 0; }"
31 "    50% { opacity: .5; }"
32 "    to { opacity: 1; }"
changed 14
== scss.scss scss-mode
lines 115 115
changed 0
== less.less less-css-mode
lines 40 40
changed 0

