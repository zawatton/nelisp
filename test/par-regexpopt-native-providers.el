;;; par-regexpopt-native-providers.el --- Native regexp-opt primitives -*- lexical-binding: t; -*-

(defun par-regexpopt-native-record-p (name)
  "Check the live record on NeLisp, or accept the GNU primitive path."
  (or (not (fboundp 'nelisp--fx-run))
      (let* ((fn (nelisp-nc--closure-list (indirect-function name)))
             (rec (gethash (nthcdr 3 fn) nelisp--fx-table)))
        (and (vectorp rec) (<= (aref rec 1) -16)))))

(let ((case-fold-search nil)
      (words '("arm" "barn" "car" "cart" "elm" "farm" "yam"))
      (string (propertize "A日本z" 'face 'bold))
      (table (make-char-table 'par-regexpopt-native)))
  (aset table ?a t)
  (aset table ?日 'wide)
  (let ((slice (substring-no-properties string -3 -1)))
    (prin1 (list slice (text-properties-at 0 slice)
                 (not (null (get-text-property 1 'face string)))
                 (reverse string) (text-properties-at 0 (reverse string))))
    (terpri))
  (prin1 (list (aref table ?a) (aref table ?日) (aref table ?b)
               (try-completion "ca" words) (all-completions "ca" words)
               (mapcar (lambda (s) (and (string-match-p (regexp-opt words 'words) s) t))
                       '("barn" "barnacle" "arm" "arms"))))
  (terpri))

(prin1 (condition-case err
           (funcall #'try-completion "ca")
         (wrong-number-of-arguments (cdr err))))
(terpri)

(dolist (name '(substring-no-properties
                emacs-minibuffer-builtins--check-arity
                make-char-table emacs-char-table--raw-set
                emacs-char-table--topology-set-char
                emacs-char-table--owner-set-char))
  (prin1 (list name (par-regexpopt-native-record-p name)))
  (terpri))
