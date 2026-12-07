;;; par-bytecode-buffer-scope.el --- Bytecode buffer restoration -*- lexical-binding: t; -*-
(require 'bytecomp)

(defun par-buffer-scope--exit (mode)
  (if (eq mode 'throw)
      (throw 'par-buffer-scope 'thrown)
    (signal 'arith-error nil)))

(let* ((original (generate-new-buffer " *par-buffer-scope-original*" t))
       (other (generate-new-buffer " *par-buffer-scope-other*" t))
       (runners
        (mapcar
         (lambda (form)
           (byte-compile
            `(lambda (other mode kill)
               (let ((saved (current-buffer)))
                 (,form
                   (narrow-to-region 3 6)
                   (goto-char 5)
                   (save-current-buffer
                     (set-buffer other)
                     (unless (eq (current-buffer) other)
                       (error "Buffer selection was lost")))
                   (unless (eq (current-buffer) saved)
                     (error "Nested buffer selection was not restored"))
                   (set-buffer other)
                   (when kill (kill-buffer saved))
                   (par-buffer-scope--exit mode))))))
         '(save-current-buffer save-excursion save-restriction))))
  (unwind-protect
      (dolist (mode '(throw signal))
        (dolist (runner runners)
          (dolist (kill '(nil t))
            (unless (buffer-live-p original)
              (setq original (generate-new-buffer " *par-buffer-scope-original*" t)))
            (set-buffer original)
            (widen)
            (erase-buffer)
            (insert "0123456789")
            (narrow-to-region 2 9)
            (goto-char 4)
            (let* ((value (catch 'par-buffer-scope
                            (condition-case error
                                (funcall runner other mode kill)
                              (arith-error (car error)))))
                   (selected (eq (current-buffer) other)))
              (prin1 (list value selected (buffer-live-p original)
                           (and (buffer-live-p original)
                                (with-current-buffer original
                                  (list (point) (point-min) (point-max))))))
              (terpri)))))
    (kill-buffer other)
    (when (buffer-live-p original) (kill-buffer original))))

(let ((runner
       (byte-compile
        '(lambda ()
           (with-restriction 2 9 :label 'outer
             (list (save-restriction
                     (with-restriction 3 8 :label 'inner
                       (without-restriction :label 'inner
                         (list (point-min) (point-max)))))
                   (point-min) (point-max)))))))
  (with-temp-buffer
    (insert "0123456789")
    (prin1 (list (funcall runner) (point-min) (point-max)))
    (terpri)))

(let* ((modern (byte-compile '(lambda (buffer) (save-current-buffer (set-buffer buffer)))))
       (bytes (copy-sequence (aref modern 1)))
       (other (generate-new-buffer " *par-buffer-scope-legacy*" t)))
  (unwind-protect
      (with-temp-buffer
        (let ((original (current-buffer)))
          (unless (= (aref bytes 0) 114)
            (error "Buffer fixture did not emit save-current-buffer"))
          ;; GNU still accepts the save-current-buffer opcode used up to v19.
          (aset bytes 0 97)
          (let ((legacy (make-byte-code (aref modern 0) bytes (aref modern 2) (aref modern 3))))
            (prin1 (list (eq (funcall legacy other) other)
                         (eq (current-buffer) original)))
            (terpri))))
    (kill-buffer other)))

(let* ((body '(progn (set-buffer other) (throw 'par-buffer-scope 'spilled)))
       (other (generate-new-buffer " *par-buffer-scope-spill*" t)))
  (dotimes (_ 30)
    (setq body (list 'save-current-buffer body)))
  (let ((runner (byte-compile (list 'lambda '(other) body))))
    (unwind-protect
        (with-temp-buffer
          (let ((original (current-buffer)))
            (prin1 (list (catch 'par-buffer-scope (funcall runner other))
                         (eq (current-buffer) original)))
            (terpri)))
      (kill-buffer other))))
