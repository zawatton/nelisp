;;; flock1-workloads.el --- Checked editing workloads  -*- lexical-binding: t; -*-

(defvar org-inhibit-startup)
(defun selfgate-flock-fixture (row)
  "Return the text fixture for ROW."
  (pcase row
    ((or 'font 'indent)
     (apply #'concat
            (make-list 100
                       (if (eq row 'indent)
                           "(defun flock-example (value)\n;; Sample comment.\n(let ((text \"sample\"))\n(list text (1+ value))))\n\n"
                         "(defun flock-example (value)\n  ;; Sample comment.\n  (let ((text \"sample\"))\n    (list text (1+ value))))\n\n"))))
    ('comment (apply #'concat (make-list 500 "  (message \"sample\")\n\n")))
    ('org (apply #'concat (make-list 300 "* Flock heading\nBody with *literal* text.\n")))))

(defun selfgate-flock-check (row source)
  "Check ROW's output in the current buffer against SOURCE where applicable."
  (pcase row
    ('font
     (goto-char (point-min))
     (dotimes (_ 100)
       ;; The function name, comment, and string each have a distinct face.
       (unless (and (eq (get-text-property (+ (point) 7) 'face) 'font-lock-function-name-face)
                    (eq (get-text-property (+ (point) 35) 'face) 'font-lock-comment-face)
                    (eq (get-text-property (+ (point) 67) 'face) 'font-lock-string-face))
         (error "Unexpected font-lock faces at %s" (point)))
       (forward-line 5)))
    ((or 'indent 'comment)
     (unless (equal (buffer-string) source)
       (error "Unexpected edited text for %s" row)))
    ('org
     (goto-char (point-min))
     (dotimes (_ 300)
       (when (invisible-p (point))
         (error "Org heading hidden at %s" (point)))
       (forward-line 1)
       (unless (invisible-p (point))
         (error "Org body visible at %s" (point)))
       (forward-line 1)))))

(defun selfgate-flock-step (row)
  "Byte-compile the public operation for ROW."
  (let ((step
         (byte-compile
          (pcase row
            ('font '(lambda () (font-lock-ensure (point-min) (point-max))))
            ('indent '(lambda () (indent-region (point-min) (point-max))))
            ('comment '(lambda () (comment-region (point-min) (point-max))))
            ('org '(lambda () (org-cycle-global)))))))
    (unless (byte-code-function-p step)
      (error "Flock1 caller did not byte-compile"))
    step))

(defun selfgate-flock-loop (row n input expected step timings)
  "Run STEP N times in fresh buffers with INPUT, checking EXPECTED."
  (let ((inhibit-message t) elapsed)
    (dotimes (_ n)
      (with-temp-buffer
        (insert input)
        (if (eq row 'org)
            (let ((org-inhibit-startup t)) (org-mode))
          (emacs-lisp-mode))
        (when (eq row 'font)
          (font-lock-mode 1)
          (font-lock-flush))
        (goto-char (point-min))
        (let ((last-command nil)
              (this-command 'org-cycle-global)
              (start (and timings (float-time))))
          (funcall step)
          (when timings
            (push (* 1000.0 (- (float-time) start)) elapsed)))
        (selfgate-flock-check row expected)))
    (nreverse elapsed)))

(defun selfgate-flock-workload (row n &optional timings)
  "Run ROW N times, checking every result. Return elapsed operation times in ms."
  (require 'font-lock)
  (require 'newcomment)
  (when (eq row 'org) (require 'org))
  (let ((input (selfgate-flock-fixture row))
        (expected (pcase row
                    ('indent (selfgate-flock-fixture 'font))
                    ('comment
                     (apply #'concat (make-list 500 "  ;; (message \"sample\")\n\n")))))
        (loop (byte-compile (symbol-function 'selfgate-flock-loop))))
    (unless (byte-code-function-p loop)
      (error "Flock1 loop did not byte-compile"))
    (funcall loop row n input expected (selfgate-flock-step row) timings)))

;;; flock1-workloads.el ends here
