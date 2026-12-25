;;; ir-orgfl-row.el --- font-lock of a long Org journal -*- lexical-binding: t; -*-
;; Every search that needs the syntax-property proof used to walk the whole
;; buffer; this row keeps that cost visible as the journal grows.
(require 'org)

(defconst orgfl-ir--entries 150)
(defconst orgfl-ir--expected-runs 2349
  "Face runs after `font-lock-ensure' of the fixture, from GNU Emacs 31.1.")

(defun orgfl-ir--fixture ()
  (dotimes (i orgfl-ir--entries)
    (insert (format "** %s 設備点検 No.%d :点検:work:\n<2026-%02d-%02d 月 09:00>\n- 電圧 %d V を確認。[[https://example.com/%d][報告書]] を作成する。\n- [ ] *重要* な予定 =code%d= を調整、次回は会議で報告する。\n本文の説明です。数値は正常で、異常はありません。\n"
                    (if (= 0 (% i 3)) "TODO" "DONE") i (1+ (% i 12)) (1+ (% i 28)) (+ 100 (% i 10)) i i))))

(defun orgfl-ir--runs ()
  (let ((count 0) (position 1))
    (while (setq position (next-single-property-change position 'face))
      (setq count (1+ count)))
    count))

(defun selfgate-orgfl (n)
  "Fontify the whole fixture N times and compare the face runs to GNU."
  (with-temp-buffer
    (orgfl-ir--fixture)
    (org-mode)
    (font-lock-ensure)
    (unless (= (orgfl-ir--runs) orgfl-ir--expected-runs)
      (error "Org font-lock face runs differ from GNU 31.1: %d" (orgfl-ir--runs)))
    (pcf-ir-request 0)
    (unwind-protect
        (dotimes (_ n)
          (font-lock-unfontify-region (point-min) (point-max))
          (font-lock-ensure))
      (pcf-ir-request 1))
    (unless (or (= n 0) (= (orgfl-ir--runs) orgfl-ir--expected-runs))
      (error "Timed Org font-lock differed from GNU 31.1")))
  (princ "IR-ROW-COMPLETE\n"))
