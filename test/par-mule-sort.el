;;; par-mule-sort.el --- DDSKK dictionary collation -*- lexical-binding: t; -*-

(defun par-mule-sort-lessp (left right)
  (string< (encode-coding-string left 'emacs-mule)
           (encode-coding-string right 'emacs-mule)))

(dolist (language '("English" "Japanese"))
  (set-language-environment language)
  (prin1 (list (par-mule-sort-lessp "かんじ" "せってい")
               (par-mule-sort-lessp "せってい" "かんじ")
               (par-mule-sort-lessp "かんじ" "かんじ")
               (sort (list "かな" "が" "か" "ｶﾅ" "かんじ" "あ" "カナ" "Ａ")
                     #'par-mule-sort-lessp)))
  (terpri))
