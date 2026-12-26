;;; emacs-cc-json-1.el --- Compact JSON insertion -*- lexical-binding: t; -*-

;;; Code:

(require 'json)
(require 'emacs-buffer-builtins)

(defvar emacs-cc-json-1--native-gap-p (fboundp 'nelisp--json-insert-bytes))

(defun emacs-cc-json-1--write-gap (packet notify)
  "Commit serialized PACKET, leaving point before the text if NOTIFY."
  (if (stringp packet)
      (let ((buffer (current-buffer)) (at (point)))
        (insert-and-inherit
         (if enable-multibyte-characters (decode-coding-string packet 'utf-8) packet))
        (let ((written (- (point) at)))
          (when notify (nelisp-goto-char at buffer))
          written))
    (let ((buffer (current-buffer)))
      (when (nelisp-buffer-pend buffer)
        (nelisp-buffer--settle buffer))
      (let* ((at (point))
             (unmodified (not (buffer-modified-p)))
             (peers (and emacs-buffer-builtins--indirect-made
                         (emacs-buffer-builtins--peer-points buffer)))
             (overlays (nelisp-buffer-overlays buffer))
             (tick (nelisp-buffer-tick buffer)))
        (when overlays
          (nelisp-ov--before-change buffer at at))
        (let ((n (or (nelisp--json-insert-bytes buffer packet)
                     (signal 'memory-full nil))))
          (when (nelisp-buffer-narrow-end buffer)
            (setf (nelisp-buffer-narrow-end buffer)
                  (+ (nelisp-buffer-narrow-end buffer) n)))
          (setf (nelisp-buffer-modified buffer) t
                (nelisp-buffer-tick buffer) (+ tick (nelisp--case-modiff-ticks n)))
          (when (nelisp-buffer-markers buffer)
            (nelisp-buffer--shift-markers-on-insert buffer at n))
          (when overlays
            (nelisp-buffer--shift-overlays-on-insert buffer at n))
          (when (nelisp-buffer-text-properties buffer)
            ;; GNU adjust_after_insert offsets intervals with stickiness.
            (let ((nelisp--tp-inherit t))
              (nelisp-buffer--tp-after-insert buffer at n nil))
            (nelisp--syntax-keys-shift buffer tick (1- at) n nil))
          (when overlays
            (nelisp-ov--after-change buffer at 0 n))
          (when peers
            (emacs-buffer-builtins--adjust-peers peers 'insert at at n)
            (emacs-buffer-builtins--share-text buffer))
          (unless (eq buffer-undo-list t)
            (files--record-insert at (+ at n) unmodified))
          (when notify (nelisp-goto-char at buffer))
          n)))))

(defun emacs-cc-json-1--prepare ()
  "Check that point can be modified and run before-change hooks."
  (let ((start (point))
        (buffer (current-buffer)))
    (emacs-buffer-builtins--barf-if-buffer-read-only start)
    (when (nelisp-buffer-text-properties buffer)
      (emacs-buffer-builtins--verify-interval-modification start start))
    (unless inhibit-modification-hooks
      (let* ((first-change (emacs-buffer-builtins--first-change-p))
             (marker (when (or first-change before-change-functions
                               (nelisp-buffer-overlays buffer))
                       (copy-marker start)))
             (inhibit-modification-hooks t))
        ;; Edits by one notification can move the position sent to the next.
        (unwind-protect
            (progn
              (when first-change (emacs-buffer-builtins-run-first-change))
              (when before-change-functions
                (let ((position (if marker (marker-position marker) start)) finished)
                  (unwind-protect
                      (progn (run-hook-with-args 'before-change-functions position position)
                             (setq finished t))
                    (unless finished (setq before-change-functions nil)))))
              (when (nelisp-buffer-overlays (current-buffer))
                (let ((position (if marker (marker-position marker) start)))
                  (emacs-buffer-builtins--report-overlay-modification position position nil))))
          (when marker (set-marker marker nil))))
      (setq deactivate-mark t))))

(defun emacs-cc-json-1--change (packet)
  "Commit PACKET and notify the buffer of the completed insertion."
  ;; A before hook can move point, edit the buffer or change its encoding.
  (let* ((buffer (current-buffer))
         (at (point))
         (size (buffer-size))
         (written (let ((inhibit-modification-hooks t))
                    (emacs-cc-json-1--write-gap packet t))))
    (unless inhibit-modification-hooks
      (if (and combine-after-change-calls
               (or (null before-change-functions)
                   (and (equal before-change-functions '(t syntax-ppss-flush-cache))
                        (null (default-value 'before-change-functions))))
               (not (nelisp-buffer-overlays buffer)))
          (progn
            (when (and emacs-buffer-builtins--after-change-buffer
                       (not (eq buffer emacs-buffer-builtins--after-change-buffer)))
              (let ((previous emacs-buffer-builtins--after-change-buffer))
                (emacs-buffer-builtins--flush-after-change previous)
                (emacs-buffer--set-pending-after-change buffer
                                                        (emacs-buffer--pending-after-change previous))
                (emacs-buffer--set-pending-after-change previous nil)))
            (setq emacs-buffer-builtins--after-change-buffer buffer)
            (emacs-buffer--ensure-ext buffer)
            (let ((pending (emacs-buffer--pending-after-change buffer))
                  (tail (- size (1- at))))
              (if pending
                  (progn (aset pending 0 (min at (aref pending 0)))
                         (aset pending 1 (min tail (aref pending 1)))
                         (aset pending 2 (+ written (aref pending 2))))
                (emacs-buffer--set-pending-after-change buffer (vector at tail written)))))
        (let ((behind emacs-buffer-builtins--interval-insert-behind-hooks)
              (front emacs-buffer-builtins--interval-insert-in-front-hooks)
              (end (+ at written)))
          (when emacs-buffer-builtins--after-change-buffer
            (emacs-buffer-builtins--flush-after-change
             emacs-buffer-builtins--after-change-buffer))
          (let ((inhibit-modification-hooks t))
            (when after-change-functions
              (let (finished)
                (unwind-protect
                    (progn (run-hook-with-args 'after-change-functions at end 0)
                           (setq finished t))
                  (unless finished (setq after-change-functions nil)))))
            (setq emacs-buffer-builtins--interval-insert-behind-hooks behind
                  emacs-buffer-builtins--interval-insert-in-front-hooks front)
            (when (nelisp-buffer-overlays (current-buffer))
              (emacs-buffer-builtins--report-overlay-modification at end t 0))
            (emacs-buffer-builtins--report-interval-modification at end)))))
    (nelisp-goto-char (+ (point) written) (current-buffer))))

(defun emacs-cc-json-1--insert-native (object options)
  "Serialize OBJECT with OPTIONS and prepare the insertion."
  ;; When no hook can run before the insertion, the packet may borrow the
  ;; writer's buffer (0), which the next call of the writer overwrites.
  (let* ((quiet (emacs-buffer-builtins--quiet-edit-p))
         (packet (if emacs-cc-json-1--native-gap-p
                     (or (nelisp--json-writer-result
                          (nelisp--json-writer object options (if quiet 0 t)))
                         (signal 'memory-full nil))
                   (nelisp--json-serialize-value object options))))
    (if quiet
        (progn (unless inhibit-modification-hooks (setq deactivate-mark t)) packet)
      (emacs-cc-json-1--prepare)
      (vector packet))))

(defun emacs-cc-json-1--insert-with-format (object options)
  "Prepare insertion with GNU's temporary float format."
  (let ((saved-format float-output-format)
        (float-output-format nil))
    (unwind-protect
        (emacs-cc-json-1--insert-native object options)
      (setq float-output-format saved-format))))

(defun emacs-cc-json-1-insert (object &rest args)
  "Insert OBJECT as compact JSON with configurable null and false."
  (let* ((options (if args (nelisp--w302-json-options args nil)
                    nelisp--json-default-parse-options))
         (prepared (if float-output-format
                       (emacs-cc-json-1--insert-with-format object options)
                     (emacs-cc-json-1--insert-native object options))))
    (if (vectorp prepared)
        (emacs-cc-json-1--change (aref prepared 0))
      (emacs-cc-json-1--write-gap prepared nil)))
  nil)

(unless (fboundp 'json-insert)
  (defalias 'json-insert #'emacs-cc-json-1-insert))

(provide 'emacs-cc-json-1)
;;; emacs-cc-json-1.el ends here
