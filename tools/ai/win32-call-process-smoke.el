;;; win32-call-process-smoke.el --- Bare Windows process smoke -*- lexical-binding: t; -*-

(let* ((exit-zero (call-process "cmd.exe" nil nil nil "/c" "exit 0"))
       (exit-three (call-process "cmd.exe" nil nil nil "/c" "exit 3"))
       (capture (with-temp-buffer
                  (let ((code (call-process "cmd.exe" nil t nil "/c" "echo hello")))
                    (list code (buffer-string)))))
       (temp (getenv "TEMP"))
       (file (condition-case err
                 (make-temp-file "winproc-")
               (error err))))
  (unwind-protect
      (progn
        (princ (format "exit-0=%S exit-3=%S capture=%S TEMP=%S file=%S\n"
                       exit-zero exit-three capture temp file))
        (unless (and (eq system-type 'windows-nt)
                     (equal exit-zero 0)
                     (equal exit-three 3)
                     (equal (car capture) 0)
                     (member (cadr capture) '("hello\n" "hello\r\n"))
                     (stringp file)
                     (file-exists-p file)
                     (equal (file-name-directory (expand-file-name file))
                            (file-name-as-directory (expand-file-name temp))))
          (error "Windows call-process smoke failed"))
        (princ "WIN32-CALL-PROCESS-PASS\n"))
    (when (and (stringp file) (file-exists-p file))
      (delete-file file))))
