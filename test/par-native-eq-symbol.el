;;; par-native-eq-symbol.el --- Native eq against an ordinary symbol -*- lexical-binding: t; -*-

(when (fboundp 'nelisp-nc-select)
  ;; `delq' is a builtin since eaaf9f142, and native as such.
  (unless (or (nelisp-nc-select 'delq 'native) (subrp (symbol-function 'delq)))
    (error "Missing delq native row")))

(let* ((exclude (make-symbol "exclude"))
       (other (make-symbol "exclude"))
       (result (delq exclude (list 0 exclude -1 other exclude nil t))))
  ;; Compare identity so removing the other uninterned symbol cannot pass
  ;; just because both symbols print with the same name.
  (prin1 (list (nth 0 result) (nth 1 result) (eq (nth 2 result) other)
               (eq (nth 2 result) exclude) (nth 3 result) (nth 4 result)
               (length result)))
  (terpri))
