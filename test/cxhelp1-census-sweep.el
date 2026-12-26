;;; par-cxhelp1-census.el --- Describe command census -*- lexical-binding: t; -*-

(require 'cl-lib)
(load-file (expand-file-name "cxhelp1-census-cases.el"
                             (file-name-directory load-file-name)))
(when (fboundp 'nelisp--write-stdout-bytes)
  (load-file (expand-file-name "../packages/emacs-lib-core/src/emacs-help.el"
                               (file-name-directory load-file-name)))
  (load-file (expand-file-name "../packages/emacs-lib-core/src/nemacs-loadup.el"
                               (file-name-directory load-file-name)))
  (nemacs-loadup--restore-gnu-source-history)
  (nemacs-loadup--ensure-global-menu-items))

(defun cxhelp1-census--normalize-text (text)
  "Scrub paths and addresses, returning TEXT and original offset spans."
  (let ((spans nil)
        (start 0))
    (while (string-match "/[^ \"'()<>[:space:]]+" text start)
      (push (list (match-beginning 0) (match-end 0) (length "<PATH>")) spans)
      (setq start (match-end 0)))
    (setq start 0)
    (while (string-match "[+-]?0x[[:xdigit:]]+" text start)
      (let ((begin (match-beginning 0))
            (end (match-end 0)))
        (unless (cl-some (lambda (span)
                           (and (>= begin (car span)) (< begin (cadr span))))
                         spans)
          (push (list begin end (length "<ADDR>")) spans))
        (setq start end)))
    (setq spans (sort spans (lambda (left right) (< (car left) (car right)))))
    (setq text (replace-regexp-in-string
                "/[^ \"'()<>[:space:]]+" "<PATH>" text))
    (setq text (replace-regexp-in-string "[+-]?0x[[:xdigit:]]+" "<ADDR>" text))
    (list text spans)))

(defun cxhelp1-census--normalize-offset (offset spans)
  "Map original zero-based OFFSET through normalization SPANS."
  (let ((shift 0)
        inside)
    (dolist (span spans)
      (let ((begin (nth 0 span))
            (end (nth 1 span))
            (new-length (nth 2 span)))
        (cond
         ((and (>= offset begin) (< offset end))
          (setq inside (+ begin shift)))
         ((>= offset end)
          (setq shift (+ shift (- new-length (- end begin))))))))
    (or inside (+ offset shift))))

(defun cxhelp1-census--snapshot (kind name)
  (let* ((symbol (intern name))
         (row
          (condition-case err
              (progn
                (if (eq kind 'function)
                    (describe-function symbol)
                  (describe-variable symbol))
                (with-current-buffer "*Help*"
                  (let* ((text (buffer-substring-no-properties (point-min) (point-max)))
                         (normalized (cxhelp1-census--normalize-text text))
                         (spans (cadr normalized))
                         (properties nil)
                         (buttons nil)
                         (map (current-local-map)))
                    (setq text (car normalized))
                    (dotimes (i (buffer-size))
                      (let ((face (get-text-property (1+ i) 'face))
                            (button (get-text-property (1+ i) 'button))
                            (mouse (get-text-property (1+ i) 'mouse-face)))
                        (when (and (or face button mouse)
                                   (not (cl-some
                                         (lambda (span)
                                           (and (>= i (car span)) (< i (cadr span))))
                                         spans)))
                          (push (list (cxhelp1-census--normalize-offset i spans)
                                      (and (symbolp face) face) (and button t)
                                      (and (symbolp mouse) mouse)) properties))))
                    (save-excursion
                      (goto-char (point-min))
                      (let (button)
                        (while (setq button (next-button (point) t))
                          (push (list (1+ (cxhelp1-census--normalize-offset
                                           (1- (button-start button)) spans))
                                      (1+ (cxhelp1-census--normalize-offset
                                           (1- (button-end button)) spans))
                                      (and (symbolp (button-type button))
                                           (button-type button))) buttons)
                          (goto-char (min (point-max) (1+ (button-end button)))))))
                    (list kind name
                          (1+ (cxhelp1-census--normalize-offset (1- (point)) spans))
                          text (nreverse properties) (nreverse buttons)
                          (cons (keymapp map)
                                (mapcar
                                 (lambda (key)
                                   (let ((binding (lookup-key map key)))
                                     (cond ((symbolp binding) binding)
                                           ((consp binding) (car binding))
                                           ((functionp binding) 'function)
                                           (t binding))))
                                 (list "q" (kbd "RET") [mouse-2])))))))
            (error (list kind name 'error (error-message-string err))))))
    (princ (base64-encode-string
            (encode-coding-string (prin1-to-string row) 'utf-8-unix t) t))
    (terpri)))

(defun cxhelp1-census--run-index (index)
  (let* ((kind (if (< index 200) 'function 'variable))
         (cases (if (eq kind 'function)
                    cxhelp1-census-function-cases
                  cxhelp1-census-variable-cases))
         (name (aref cases (if (< index 200) index (- index 200)))))
    (cxhelp1-census--snapshot kind name)))

(let* ((inhibit-message t)
       (message-log-max nil)
       (arguments (if (equal (car command-line-args-left) "--")
                      (cdr command-line-args-left)
                    command-line-args-left))
       (start (string-to-number (or (car arguments) "0")))
       (count (string-to-number (or (cadr arguments) "400"))))
  (princ (format "functions=%d variables=%d start=%d count=%d\n"
                 (length cxhelp1-census-function-cases)
                 (length cxhelp1-census-variable-cases) start count))
  (dotimes (offset count)
    (cxhelp1-census--run-index (+ start offset))))

