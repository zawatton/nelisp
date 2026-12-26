;; -*- lexical-binding: t; -*-
(defun nelisp--autoload-do-load-1 (autoload name macro-only)
  "Transactional body of `autoload-do-load' for a real AUTOLOAD object."
  (let ((kind (nth 4 autoload)))
    (if (and (eq macro-only 'macro) (not (memq kind '(t macro))))
        autoload
      (let ((nelisp--autoload-queue t) (load-error nil))
        (condition-case err
            (save-match-data (load (nth 1 autoload)))
          (error (setq load-error err)))
        (if load-error
            (progn
              (while (consp nelisp--autoload-queue)
                (let ((event (car nelisp--autoload-queue)))
                  (if (eq (car event) 'function)
                      (fset (nth 1 event) (nth 2 event))
                    (setq features (nth 1 event))))
                (setq nelisp--autoload-queue (cdr nelisp--autoload-queue)))
              (signal (car load-error) (cdr load-error)))
          (when name
            (let ((definition (indirect-function name)))
              (if (equal autoload definition)
                  (error "Autoloading file %s failed to define function %s"
                         (nth 1 autoload) name)
                definition))))))))
(add-to-list 'load-path (file-name-directory load-file-name))
(autoload 'cxcmd1-autoload-match-data "cxcmd1-autoload-load-fixture")
(set-match-data nil)
(autoload-do-load (symbol-function 'cxcmd1-autoload-match-data)
                  'cxcmd1-autoload-match-data)
(princ (format "autoload-match=%S\n" (match-data t)))
