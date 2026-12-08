(:constructor-bytecode t)
(:structure (keymap "Parity" (P\ Run menu-item "P Run" ignore :enable par-enabled :help "Run it") (P\ Hide) (P\ Tools menu-item "P Tools" (keymap "P Tools" (P\ Edit menu-item "P Edit" ignore :enable 'nil)) :help "Tools" :enable par-enabled :visible par-show) (P\ Run-3 menu-item "P Run" keyboard-quit :visible par-show)))
(:filter t t (keymap "Filtered" (P\ Added menu-item "P Added" ignore)) par-show 'nil "Filtered help")
(:invisible nil)
