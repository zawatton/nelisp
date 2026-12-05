("" nil (error "\"\" is not a valid key definition; see ‘key-valid-p’"))
("C-abc" nil (error "\"C-abc\" is not a valid key definition; see ‘key-valid-p’"))
("a  b" nil (error "\"a  b\" is not a valid key definition; see ‘key-valid-p’"))
("M-C-x" nil (error "\"M-C-x\" is not a valid key definition; see ‘key-valid-p’"))
("<broken" nil (error "\"<broken\" is not a valid key definition; see ‘key-valid-p’"))
("C-x x" t ignore)
(t parent-command nil backward-char nil (error "Key sequence p q starts with non-prefix key p") ignore ignore (menu-item "Fixture" ignore :help "Fixture help"))
parent-command
