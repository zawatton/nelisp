#("abcdefghij" 0 5 (test #1=(a b)) 7 10 (test #1#))
(#2=(a b) #1="xyz" #1# #3=#("abcdefghij" 0 5 (test #2#) 7 10 (test #2#)) #3#)
#("abcdefghij" 0 5 (test (a b)) 7 10 (test (a b)))
((a b) "xyz" "xyz" #("abcdefghij" 0 5 (test (a b)) 7 10 (test (a b))) #("abcdefghij" 0 5 (test (a b)) 7 10 (test (a b))))
