;;; cxspeed4-case-region-source.el --- focused load for parity row -*- lexical-binding: t; -*-

(defun nelisp--case-region (begin end action noncontiguous)
  "Case BEGIN through END with ACTION and optional NONCONTIGUOUS bounds."
  (if noncontiguous
      (dolist (bounds (funcall region-extract-function 'bounds))
        (nelisp--case-region (car bounds) (cdr bounds) action nil))
    (let* ((first (nelisp--case-region-bound begin))
           (last (nelisp--case-region-bound end)))
      (let ((low (min first last)) (high (max first last)))
        (unless (and (>= low (point-min)) (<= high (point-max)))
          (signal 'args-out-of-range (list (current-buffer) first last)))
        (when (< low high)
          ;; Validate all writable characters before any replacement.
          (when (and (boundp 'buffer-read-only) buffer-read-only
                     (not (and (boundp 'inhibit-read-only) inhibit-read-only)))
            (signal 'buffer-read-only (list (current-buffer))))
          (let ((position (if (nelisp-buffer-text-properties (current-buffer)) low high)))
            (while (< position high)
              (let ((readonly (get-text-property position 'read-only)))
                (when (and readonly
                           (not (and (boundp 'inhibit-read-only)
                                     (if (listp inhibit-read-only)
                                         (memq readonly inhibit-read-only)
                                       inhibit-read-only))))
                  (signal 'text-read-only nil)))
              (setq position (1+ position))))
          (let* ((ovb (current-buffer))
                 (ohigh high)
                 (ovold (and (nelisp-buffer-overlays ovb)
                             (progn (nelisp-ov--before-change ovb low high)
                                    (nelisp-buffer-substring low high ovb)))))
          (if (let* ((b (current-buffer))
                     (text (nelisp-buffer-substring low high b))
                     (n (length text)) (k 0))
                ;; Same-width ASCII and long multibyte uppercase/lowercase regions
                ;; can be converted and spliced in one step.
                (while (and (< k n) (< (aref text k) 128)) (setq k (1+ k)))
                (let* ((ascii (= k n))
                       (converted (and (not ascii) (memq action '(upper lower))
                                       (>= n 256)
                                       (if (eq action 'upper)
                                           (upcase text)
                                         (downcase text)))))
                  (and (or ascii (and converted (= (length converted) n)))
                       (let* ((new (or converted
                                       (cond
                                        ((and (memq action '(upper lower))
                                              (eq (current-case-table) (standard-case-table)))
                                         (let ((out (copy-sequence text)) (i 0)
                                               (up (eq action 'upper)))
                                           (while (< i n)
                                             (let ((c (aref out i)))
                                               (if up
                                                   (when (and (>= c ?a) (<= c ?z)) (aset out i (- c 32)))
                                                 (when (and (>= c ?A) (<= c ?Z)) (aset out i (+ c 32)))))
                                             (setq i (1+ i)))
                                           out))
                                        ((eq action 'upper) (upcase text))
                                        ((eq action 'lower) (downcase text))
                                        ((eq action 'capitalize) (capitalize text))
                                        (t (upcase-initials text)))))
                              (si (1- low)))
                         (setf (nelisp-buffer-modified b) t)
                         (unless (equal new text)
                           (nelisp--gb-overwrite b si new))
                         (dotimes (_ (nelisp--case-modiff-ticks (- high low)))
                           (nelisp-buffer--bump-tick b))
                         t))))
              nil
          (let ((table (nelisp--case-prepare-table))
                (multibyte (nelisp--buffer-multibyte-p (current-buffer)))
                (position low) (inword nil))
            ;; GNU modify_text marks even an unchanged nonempty range.
            (setf (nelisp-buffer-modified (current-buffer)) t)
            ;; Reserve one increment until the end to invalidate any text
            ;; cached while same-width characters are being replaced.
            (dotimes (_ (1- (nelisp--case-modiff-ticks (- high low))))
              (nelisp-buffer--bump-tick (current-buffer)))
            (while (< position high)
              (let* ((character (char-after position))
                     (key (if (and (not multibyte) (>= character 128))
                              (+ character #x3fff00) character))
                     (word (and (nelisp--case-word-character-p key)
                                (or inword
                                    (not (and (fboundp 'nelisp--syntax-flags)
                                              (not (= 0 (logand 16 (nelisp--syntax-flags
                                                                   (syntax-table) key)))))))))
                     (mode (cond ((eq action 'capitalize) (if inword 'lower 'title))
                                 ((eq action 'initials) (and (not inword) 'title))
                                 (t action)))
                     (old (char-to-string character))
                     (piece (if mode
                                (nelisp--case-character-piece key mode table multibyte)
                              (char-to-string key))))
                (when (and multibyte inword (= key #x3a3)
                           (not (equal old piece))
                           (or (= (1+ position) high)
                               (not (nelisp--case-word-character-p
                                     (char-after (1+ position))))))
                  (setq piece "ς"))
                (unless multibyte
                  (setq piece (unibyte-string (logand (aref piece 0) 255))))
                (let ((delta (if (equal old piece) 0
                               (nelisp--case-region-replace position piece))))
                  (setq high (+ high delta) position (+ position 1 delta)
                        inword word))))
            (nelisp-buffer--bump-tick (current-buffer))))
          (when ovold
            (nelisp-ov--case-after ovb low ohigh high ovold)))))))
  nil)
