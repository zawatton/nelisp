;;; ir-jlo-row.el --- JIT fontification of generated Org text -*- lexical-binding: t; -*-

(require 'org)

(defun selfgate-jlo-prepare ()
  (dotimes (section 160)
    (insert (format "* TODO Section %03d :work:\n" section)
            "A short paragraph with *bold* and /italic/ text.\n"
            "- [ ] Review the notes at [[https://example.org][the project]].\n"
            "\n"))
  (org-mode)
  (let ((noninteractive nil))
    (font-lock-set-defaults)
    (jit-lock-register #'font-lock-fontify-region)))

(defun selfgate-jlo (n)
  "Measure N passes of five 1500-character JIT chunks."
  (with-temp-buffer
    (selfgate-jlo-prepare)
    (pcf-ir-request 0)
    (dotimes (_ n)
      (dotimes (chunk 5)
        (let ((start (+ (point-min) (* chunk 1500))))
          (jit-lock-fontify-now start (+ start 1500))))
      (when (> n 1)
        (jit-lock-refontify)))
    (pcf-ir-request 1)
    (when (= n 1)
      (unless (and (not (text-property-not-all 1 7501 'fontified t))
                   (eq (get-text-property 1 'face) 'org-level-1))
        (error "Org text was not fontified with heading faces")))
    (princ "IR-ROW-COMPLETE\n")))
