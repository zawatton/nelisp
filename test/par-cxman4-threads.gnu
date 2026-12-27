(t nil (wrong-number-of-arguments (threadp 0)))
(nil t (wrong-number-of-arguments (thread-name 2)))
((wrong-number-of-arguments (current-thread 1)) (wrong-type-argument (threadp nil)) (wrong-type-argument (threadp nil)) (wrong-number-of-arguments (thread-live-p 0)))
