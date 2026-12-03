:local
(void-variable tree-par-local)
(1 1 1 1)
(2 2 2 2)
(2 2 2)
((:lexical :bound) :global)
(:throw :throw ((error tree-par-signal) :error :global))
(11 11 ((tree-par-local . 11) (tree-par-local . 20) t))
((t tree-par-failing-call 42) (wrong-type-argument listp 42))
