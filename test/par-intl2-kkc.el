;;; par-intl2-kkc.el --- kana-kanji dictionary lookup and SKK dictionary conversion -*- lexical-binding: t; -*-

(require 'ja-dic-utl)
(require 'kkc)
(require 'ja-dic-cnv)

(defun par-intl2-try (f)
  (condition-case e (funcall f) (error (list 'error (car e)))))

(dolist (s '("かんじ" "にほん" "へんかん" "かく" "かいて" "よみ" "たべる" "いきました" "うつくしい"
             "きょうと" "がっこう" "せんせい" "ひと" "こ" "き" "あ" "ん" "ー" "ぁ" "abc" ""
             "とうきょうと" "おおきな" "しずかに" "げんき" "すうがく" "いち" "だい3" "そうじき"))
  (let ((vec (string-to-vector s)))
    (dolist (len (list nil (length vec)))
      (dolist (postfix '(nil t))
        (princ (format "%S %S %S %S\n" s len postfix
                       (par-intl2-try (lambda () (skkdic-lookup-key vec (or len (length vec)) postfix)))))))
    (princ (format "%S lookup %S\n" s
                   (par-intl2-try (lambda () (kkc-lookup-key vec nil t)))))))

;; Conversion of an SKK dictionary.
(let ((source (make-temp-file "skk"))
      (dir (make-temp-file "jadic" t)))
  (with-temp-file source
    (set-buffer-file-coding-system 'euc-jp)
    (insert ";; -*- mode: fundamental; coding: euc-jp -*-\n"
            ";; okuri-ari entries.\n"
            "かk /書/欠/\nたb /食/\nうつくs /美/\n"
            ";; okuri-nasi entries.\n"
            "かんじ /漢字/幹事/感じ;feeling/\nにほん /日本/二本/\nせん# /千/\n"
            "だい# /第#3/\nあ /亜/阿/\n>てき /的/\nぜん> /全/\n#にん /#1人/\n"))
  (princ (format "%S\n" (par-intl2-try
                         (lambda ()
                           (skkdic-convert source dir)
                           (with-temp-buffer
                             (let ((coding-system-for-read 'utf-8-emacs-unix))
                               (insert-file-contents (expand-file-name "ja-dic.el" dir)))
                             (goto-char (point-min))
                             (while (re-search-forward "^;.*\n" nil t)
                               (replace-match ""))
                             (buffer-string))))))
  (delete-file source))

;;; par-intl2-kkc.el ends here
