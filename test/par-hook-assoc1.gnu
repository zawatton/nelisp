(depth-and-duplicates (earlier middle (lambda nil 'first) (lambda nil 'second) last))
(local-and-default (local-first t local-last) (earlier middle (lambda nil 'first) (lambda nil 'second) last))
(local-removal nil (earlier middle (lambda nil 'first) (lambda nil 'second) last))
(global-removal (earlier middle (lambda nil 'second) last))
