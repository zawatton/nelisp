(source "short-short" "long-long" "p!q-literal" "" "long-long" "p!q-uninterned" "p!q-same" "long-same")
(outside "p!q-same" nil "")
(buffer ("expanded-!eval" "xy!literal" "" "+") "expanded-!read" "xy!read" ("empty-" "+" "empty-+") "expanded-!intern" "expanded-!read" ("expanded-!private" t nil))
(other-buffer ("caller-!other" "caller-!runtime") "caller-!other" t)
