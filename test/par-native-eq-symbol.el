;;; par-native-eq-symbol.el --- Native eq against an ordinary symbol -*- lexical-binding: t; -*-

(when (fboundp 'nelisp-nc-select)
  (unless (and (byte-code-function-p (symbol-function 'delq))
               (nelisp-nc-select 'nelisp--delq-splice 'native))
    (error "Expected lexical delq entry with a native splice worker")))

(let* ((exclude (make-symbol "exclude"))
       (other (make-symbol "exclude"))
       (result (delq exclude (list 0 exclude -1 other exclude nil t))))
  ;; Compare identity so removing the other uninterned symbol cannot pass
  ;; just because both symbols print with the same name.
  (prin1 (list (nth 0 result) (nth 1 result) (eq (nth 2 result) other)
               (eq (nth 2 result) exclude) (nth 3 result) (nth 4 result)
               (length result)))
  (terpri))
