rotate-symbols (nil 2 3 1)
rotate-single (nil 9)
rotate-empty nil
shift (1 2 3 3)
psetf-order (2 1 (a b))
psetf-vector [2 1]
psetf-empty nil
macro-rotate (progn (setf a (prog1 b (setf b a))) nil)
macro-shift (prog1 a (setq a (cl-shiftf b c)))
macro-psetf (progn (setf a (prog1 b (setf b a))) nil)
compiled (2 1)
