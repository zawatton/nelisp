("*cxman3-gbc-new*" t)
(error wrong-type-argument (stringp nil))
(error error ("Empty string for buffer name is not allowed"))
(error wrong-number-of-arguments (get-buffer-create 0))
