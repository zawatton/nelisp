;;; ir-skc-row.el --- Census UTF-8 jisyo search -*- lexical-binding: t; -*-
;; Fixture is byte-for-byte slowcensus1 r150 SKK-JISYO (86034 bytes).
;; Stage the unmodified DDSKK package with stage-skn.sh; no user init is used.
(unless (getenv "SELFGATE_DDSKK") (error "Stage SELFGATE_DDSKK first"))
(defvar selfgate-skc-file
  (cons (expand-file-name "skk-census-jisyo" (file-name-directory load-file-name))
        'utf-8-unix))
(defun selfgate-skc (n)
  (let ((load-path (cons (getenv "SELFGATE_DDSKK") load-path)))
    (require 'skk)
    (require 'skk-num)
    (let ((skk-henkan-key "かな") (skk-henkan-okurigana nil)
          (skk-okuri-char nil))
      (unless (equal (skk-search-jisyo-file selfgate-skc-file 0 t) '("仮名" "佳奈"))
        (error "Unexpected census warm-up result"))
      (pcf-ir-request 0)
      (dotimes (_ n)
        (setq selfgate-sink (skk-search-jisyo-file selfgate-skc-file 0 t)))
      (pcf-ir-request 1)
      (unless (equal selfgate-sink '("仮名" "佳奈"))
        (error "Unexpected census result: %S" selfgate-sink))))
  (princ "IR-ROW-COMPLETE\n"))
