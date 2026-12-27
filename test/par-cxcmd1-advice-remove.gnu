Remove advice from function: NAME advice-remove
TEXT "alpha beta
gamma delta
"
POINT 1
MARK 6
KILL nil
MESSAGES nil
MATCH (1 6 5 6 #<buffer *command-sweep*>)
MODE text-mode
VARS (t 70 8 t t nil "" "\\|[ 	]*$" "[ 	]*$")
ERROR "Wrong type argument: stringp, nil"
