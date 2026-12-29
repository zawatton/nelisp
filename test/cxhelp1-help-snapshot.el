;;; cxhelp1-help-snapshot.el --- Help buffer state capture -*- lexical-binding: t; -*-

(require 'cl-lib)

(defun cxhelp1-help--normalize-text (text)
  "Scrub paths and addresses, returning TEXT and original offset spans."
  (let ((spans nil) (start 0))
    (while (string-match "/[^ \"'()<>[:space:]]+" text start)
      (push (list (match-beginning 0) (match-end 0) (length "<PATH>")) spans)
      (setq start (match-end 0)))
    (setq start 0)
    (while (string-match "[+-]?0x[[:xdigit:]]+" text start)
      (let ((begin (match-beginning 0)) (end (match-end 0)))
        (unless (cl-some (lambda (span) (and (>= begin (car span)) (< begin (cadr span)))) spans)
          (push (list begin end (length "<ADDR>")) spans))
        (setq start end)))
    (setq spans (sort spans (lambda (a b) (< (car a) (car b)))))
    (setq text (replace-regexp-in-string "/[^ \"'()<>[:space:]]+" "<PATH>" text))
    (setq text (replace-regexp-in-string "[+-]?0x[[:xdigit:]]+" "<ADDR>" text))
    (list text spans)))

(defun cxhelp1-help--normalize-offset (offset spans)
  "Map original zero-based OFFSET through normalization SPANS."
  (let ((shift 0) inside)
    (dolist (span spans)
      (let ((begin (nth 0 span)) (end (nth 1 span)) (new-length (nth 2 span)))
        (cond ((and (>= offset begin) (< offset end)) (setq inside (+ begin shift)))
              ((>= offset end) (setq shift (+ shift (- new-length (- end begin))))))))
    (or inside (+ offset shift))))

(defun cxhelp1-help--snapshot (buffer-name)
  "Return normalized text, point, properties, buttons and local map."
  (with-current-buffer buffer-name
    (let* ((normalized (cxhelp1-help--normalize-text
                        (buffer-substring-no-properties (point-min) (point-max))))
           (text (car normalized))
           (spans (cadr normalized))
           (properties nil)
           (buttons nil)
           (map (current-local-map)))
      (dotimes (i (buffer-size))
        (let ((face (get-text-property (1+ i) 'face))
              (button (get-text-property (1+ i) 'button))
              (mouse (get-text-property (1+ i) 'mouse-face)))
          (when (and (or face button mouse)
                     (not (cl-some (lambda (span) (and (>= i (car span)) (< i (cadr span)))) spans)))
            (push (list (cxhelp1-help--normalize-offset i spans)
                        (and (symbolp face) face) (and button t) (and (symbolp mouse) mouse))
                  properties))))
      (save-excursion
        (goto-char (point-min))
        (let (button)
          (while (setq button (next-button (point) t))
            (push (list (1+ (cxhelp1-help--normalize-offset (1- (button-start button)) spans))
                        (1+ (cxhelp1-help--normalize-offset (1- (button-end button)) spans))
                        (and (symbolp (button-type button)) (button-type button))) buttons)
            (goto-char (min (point-max) (1+ (button-end button)))))))
      (list buffer-name
            (1+ (cxhelp1-help--normalize-offset (1- (point)) spans))
            (string-to-list text) (nreverse properties) (nreverse buttons)
            (cons (keymapp map)
                  (mapcar (lambda (key)
                            (let ((binding (lookup-key map key)))
                              (cond ((symbolp binding) binding)
                                    ((consp binding) (car binding))
                                    ((functionp binding) 'function)
                                    (t binding))))
                          (list "q" (kbd "RET") [mouse-2])))))))

(defun cxhelp1-help--print-snapshot (buffer-name)
  "Print an ASCII encoding of BUFFER-NAME's normalized state."
  (let ((print-escape-nonascii t))
    (princ (format "SNAPSHOT=%s\n"
                   (base64-encode-string
                    (encode-coding-string
                     (prin1-to-string
                      (cxhelp1-help--snapshot (substring-no-properties buffer-name)))
                     'utf-8-unix t) t)))))

(provide 'cxhelp1-help-snapshot)
;;; cxhelp1-help-snapshot.el ends here
