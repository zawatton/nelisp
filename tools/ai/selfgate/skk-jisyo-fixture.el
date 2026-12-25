;;; skk-jisyo-fixture.el --- Shared synthetic SKK dictionary -*- lexical-binding: t; -*-

(defun selfgate-skk-write-jisyo (file &optional okuri-ari)
  "Write the sorted UTF-8 SKK regression dictionary to FILE.
When OKURI-ARI is non-nil, include descending okuri-ari entries."
  (let ((coding-system-for-write 'utf-8-unix))
    (with-temp-file file
      (insert ";; -*- coding: utf-8 -*-\n;; okuri-ari entries.\n")
      (when okuri-ari
        (insert "わらu /笑/嗤/\nなk /亡/無/鳴/泣/[く/無/鳴/泣/]/[き/亡/]/\n"
                "かk /書/描/\nうごk /動/[く/動/]/\n"))
      (insert ";; okuri-nasi entries.\nかんじ /漢字/幹事/感じ/\nせってい /設定/\n")
      (dotimes (last 80)
        (dotimes (first 38)
          (let ((index (+ (* first 80) last)))
            (when (< index 3000)
              (insert (format "てすと%c%c /試験%d/\n" (+ #x3042 last)
                              (+ #x3042 first) index))))))
      (insert "とうきょう /東京/\nにほんご /日本語/\nひらがな /平仮名/\n"
              "ぶんしょう /文章/\nへんかん /変換/\nほぞん /保存/\n"))))

(defvar skk-henkan-key)
(defvar skk-henkan-okurigana)

(defun selfgate-skk-search (file key &optional okuri)
  "Look up KEY and OKURI in FILE using DDSKK's public search entry."
  (with-temp-buffer
    (let ((skk-henkan-key key)
          (skk-henkan-okurigana okuri))
      (skk-search-jisyo-file file 10000 t))))
