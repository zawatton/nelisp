(nil "(define-abbrev-table 'cxman4-description-table
  '(
    (\"alpha\" \"first\" nil :count 1)
    (\"zeta\" \"last\" nil :count 2)
   ))

")
(nil "(cxman4-description-table)

\"alpha\"	       1    \"first\"
\"zeta\"	       2    \"last\"


")
(nil "(define-abbrev-table 'cxman4-empty-description-table '())

")
(wrong-number-of-arguments ((1 . 2) 3))
(void-variable (missing-cxman4-table))
