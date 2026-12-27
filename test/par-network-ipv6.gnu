(server listen [0 0 0 0 0 0 0 1 PORT])
((client (:host "::1")) open "SIX\n" [0 0 0 0 0 0 0 1 PORT])
((client (:host "::1" :family ipv6)) open "SIX\n" [0 0 0 0 0 0 0 1 PORT])
((client (:host "::1" :nowait t)) open "SIX\n" [0 0 0 0 0 0 0 1 PORT])
