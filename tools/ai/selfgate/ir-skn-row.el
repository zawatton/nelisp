;;; ir-skn-row.el --- DDSKK kana entry -*- lexical-binding: t; -*-

;; Export SELFGATE_DDSKK and run stage-skn.sh on the DDSKK sources first.
(unless (getenv "SELFGATE_DDSKK") (error "See tools/ai/selfgate/stage-skn.sh"))
(defun selfgate-skn (n)
  (let* ((root (make-temp-file "skn" t))
         (default-directory (file-name-as-directory root))
         (user-emacs-directory default-directory)
         (load-path (cons (getenv "SELFGATE_DDSKK") load-path))
         (kill-emacs-hook nil)
         (process-environment (copy-sequence process-environment))
         (buf (generate-new-buffer " *skn*")))
    (unwind-protect
        (progn
          (setenv "HOME" root)
          (load "skk-autoloads" nil t)
          (require 'skk)
          (switch-to-buffer buf)
          (setq default-directory (file-name-as-directory root))
          (let ((coding-system-for-write 'utf-8-unix))
            (write-region ";; okuri-ari entries.\n;; okuri-nasi entries.\nにほんご /日本語/\n"
                          nil "dict" nil 'silent))
          (setq skk-jisyo (expand-file-name "personal")
                skk-init-file (expand-file-name "absent.el")
                skk-jisyo-code 'utf-8-unix
                skk-large-jisyo (cons (expand-file-name "dict") 'utf-8-unix)
                skk-server-host nil skk-servers-list nil skk-kakutei-jisyo nil
                skk-search-prog-list '((skk-search-jisyo-file skk-large-jisyo 0))
                skk-show-tooltip nil)
          (setq skk-record-file (expand-file-name "record"))
          (write-region "" nil skk-record-file nil 'silent)
          (write-region ";; okuri-ari entries.\n;; okuri-nasi entries.\n" nil skk-jisyo nil 'silent)
          (pcf-ir-request 0)
          (dotimes (_ n)
            (skk-mode 1)
            (execute-kbd-macro "nihongo"))
          (pcf-ir-request 1)
          (when (> n 0)
            (execute-kbd-macro "Nihongo \C-j")
            (unless (equal (buffer-string) "にほんご日本語")
              (error "Unexpected SKK result %s" (buffer-string)))))
      (kill-buffer buf)
      (delete-directory root t)))
  (princ "IR-ROW-COMPLETE\n"))
