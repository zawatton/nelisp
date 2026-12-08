;;; comp-run.el --- NeLisp worker for the GNU compilation queue -*- lexical-binding: t; -*-

(require 'cl-lib)

;; Resolve the vendored library without this directory, then load it with
;; the usual search path so GNU's dependencies find their regular providers.
(let* ((directory (file-name-directory load-file-name))
       (search (cl-remove-if
                (lambda (entry)
                  (equal (file-name-as-directory
                          (expand-file-name (or entry default-directory)))
                         directory))
                load-path))
       (library (locate-file "comp-run" search (get-load-suffixes))))
  (unless library
    (signal 'file-missing '("Cannot find the GNU comp-run library")))
  (load library nil 'nomessage t))

(defvar nelisp-comp-async--timer nil)
(defvar nelisp-comp-async--active nil)
(defvar comp--no-native-compile (make-hash-table :test 'equal))
(defvar comp-no-native-file-h (make-hash-table :test 'equal))

(defun nelisp-comp-async--schedule ()
  (unless (or nelisp-comp-async--timer nelisp-comp-async--active)
    (setq nelisp-comp-async--timer (run-at-time 0 nil #'nelisp-comp-async--step)))
  nil)

(defun nelisp-comp-async--warn (file reason)
  (let ((native-level native-comp-async-report-warnings-errors))
    (when native-level
      (let ((warning-suppress-types
             (if (eq native-level 'silent)
                 (cons '(native-compiler) warning-suppress-types)
               warning-suppress-types)))
        (display-warning 'native-compiler
                         (format "%s: retaining Lisp code (%s)" file reason)
                         :warning comp-async-buffer-name)))))

(defun nelisp-comp-async--compile (source load)
  (condition-case err
      (if (not (progn (require 'nelisp-comp) (native-comp-available-p)))
          (progn
            (puthash source 'unavailable comp-no-native-file-h)
            (nelisp-comp-async--warn source "native compilation unavailable"))
        (let ((output (comp-el-to-eln-filename source)))
          (when (or native-comp-always-compile load
                    (file-newer-than-file-p source output))
            ;; GNU binds comp-async-compilation only inside its subprocess.
            ;; Its error handler exits the process in that mode.
            (let ((comp-running-batch-compilation t)
                  (comp-async-compilation nil))
              (when (native-compile source output)
                (remhash source comp-no-native-file-h)
                (when load (native-elisp-load output (eq load 'late))))))))
    (error
     (puthash source err comp-no-native-file-h)
     (nelisp-comp-async--warn source (error-message-string err)))))

(defun nelisp-comp-async--step ()
  (setq nelisp-comp-async--timer nil)
  (let ((nelisp-comp-async--active t))
    (when-let ((job (pop comp-files-queue)))
      (let ((source (car job)))
        (nelisp-comp-async--compile source (cdr job))
        (run-hook-with-args 'native-comp-async-cu-done-functions source))))
  (if comp-files-queue
      (nelisp-comp-async--schedule)
    (run-hooks 'native-comp-async-all-done-hook)))

(defun nelisp-comp-async--enqueue (enqueue &rest arguments)
  "Use GNU's selection and queue with the in-process NeLisp worker."
  (cl-letf (((symbol-function 'comp--run-async-workers)
             #'nelisp-comp-async--schedule)
            ;; Selection can enqueue fallbacks even when the probe failed.
            ((symbol-function 'comp-ensure-native-compiler) #'ignore))
    (apply enqueue arguments)))

(when (fboundp 'nelisp--native-subr-create)
  (advice-add 'native--compile-async :around #'nelisp-comp-async--enqueue))
