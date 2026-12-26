;;; emacs-cc-buffer-1.el --- GNU buffer.c primitives -*- lexical-binding: t; -*-

;;; Code:

(defun emacs-cc-buffer-1--buffer (object)
  "Return OBJECT as a live buffer, or signal GNU's buffer validation error."
  (unless (bufferp object)
    (signal 'wrong-type-argument (list 'bufferp object)))
  (unless (buffer-live-p object)
    (signal 'error (list "Selecting deleted buffer" object)))
  object)

(progn
  (defun barf-if-buffer-read-only (&rest arguments)
  "Signal a `buffer-read-only' error if the current buffer is read-only.
If the text under POSITION (which defaults to point) has the
`inhibit-read-only' text property set, the error will not be raised."
  (when (> (length arguments) 1)
    (signal 'wrong-number-of-arguments
            (list 'barf-if-buffer-read-only (length arguments))))
  (let ((position (car arguments)))
    (unless (or (null position) (fixnump position))
      (signal 'wrong-type-argument (list 'fixnump position)))
    (let ((pos (or position (point))))
      (when (and buffer-read-only
                 (not (and (boundp 'inhibit-read-only) inhibit-read-only))
                 (not (get-char-property pos 'inhibit-read-only)))
        (signal 'buffer-read-only (list (current-buffer))))
      nil))))

(defun buffer-last-name (&rest arguments)
  "Return the last name of BUFFER, or its current name."
  (when (> (length arguments) 1)
    (signal 'wrong-number-of-arguments
            (list 'buffer-last-name (length arguments))))
  (let* ((buffer (emacs-cc-buffer-1--buffer (or (car arguments) (current-buffer))))
         (last-name (and (boundp 'emacs-fileio--buffer-last-names)
                         (gethash buffer emacs-fileio--buffer-last-names))))
    (or last-name (buffer-name buffer))))

(defun emacs-cc-buffer-1--text-state (buffer)
  "What `buffer-swap-text' moves of BUFFER.
buffer.c exchanges the text with its multibyteness, point, narrowing
and modification state."
  (with-current-buffer buffer
    (list enable-multibyte-characters
          (save-restriction (widen) (buffer-substring (point-min) (point-max)))
          (point) (point-min) (point-max) (buffer-modified-p))))

(defun emacs-cc-buffer-1--restore-text-state (buffer state)
  "Give BUFFER the text STATE of `emacs-cc-buffer-1--text-state'."
  (with-current-buffer buffer
    (let ((inhibit-read-only t)
          (inhibit-modification-hooks t))
      (widen)
      (erase-buffer)
      (set-buffer-multibyte (nth 0 state))
      (insert (nth 1 state))
      (narrow-to-region (nth 3 state) (nth 4 state))
      (goto-char (nth 2 state))
      (set-buffer-modified-p (nth 5 state)))))

(declare-function nelisp-itree--iter-start "nelisp-stdlib-prelude" (tree beg end order))
(declare-function nelisp-itree--iter-next "nelisp-stdlib-prelude" (it))

(defun emacs-cc-buffer-1--swap-entries (table a b)
  "Exchange the values TABLE has for the keys A and B."
  (let* ((none (list nil)) (va (gethash a table none)) (vb (gethash b table none)))
    (if (eq vb none) (remhash a table) (puthash a vb table))
    (if (eq va none) (remhash b table) (puthash b va table))))

(defun emacs-cc-buffer-1--adopt-text (buffer)
  "Make the markers and overlays in BUFFER's record belong to BUFFER."
  (when (nelisp-buffer-markers buffer)
    (maphash (lambda (marker _) (setf (nelisp-marker-buffer marker) buffer))
             (nelisp-buffer-markers buffer)))
  (when (nelisp-buffer-overlays buffer)
    (let ((it (nelisp-itree--iter-start (nelisp-buffer-overlays buffer)
                                        -1 most-positive-fixnum 1))
          node)
      (while (setq node (nelisp-itree--iter-next it))
        (setf (nelisp-ov--buffer (nelisp-itn-ov node)) buffer)))))

(unless (fboundp 'buffer-swap-text)
  (defun buffer-swap-text (buffer)
    "Swap the text between current buffer and BUFFER.
Using this function from `save-excursion' might produce surprising
results, see Info node `(elisp)Swapping Text'."
    (unless (bufferp buffer) (signal 'wrong-type-argument (list 'bufferp buffer)))
    (unless (buffer-live-p buffer) (error "Cannot swap a dead buffer's text"))
    (let ((here (current-buffer)) (other buffer) (i 2) tick)
      (when (or (buffer-base-buffer here) (buffer-base-buffer other))
        (error "Cannot swap indirect buffers's text"))
      (dolist (b (buffer-list))
        (when (memq (buffer-base-buffer b) (list here other))
          (error "One of the buffers to swap has indirect buffers")))
      (setq tick (1+ (max (nelisp-buffer-tick here) (nelisp-buffer-tick other))))
      ;; Every slot but the name belongs to the text: the store with its gap,
      ;; point, the restriction, markers, overlays and properties.
      (while (< i 21)
        (let ((value (aref here i)))
          (aset here i (aref other i))
          (aset other i value))
        (setq i (1+ i)))
      (emacs-cc-buffer-1--adopt-text here)
      (emacs-cc-buffer-1--adopt-text other)
      ;; What was saved stays with the text; both ticks advance.
      (let* ((initial (files--buffer-initial-tick-value))
             (a (assq here files--buffer-save-ticks))
             (b (assq other files--buffer-save-ticks))
             (va (if a (cdr a) initial)) (vb (if b (cdr b) initial))
             (xa (gethash here emacs-buffer--state))
             (xb (gethash other emacs-buffer--state))
             (da (if xa (aref xa 9) 0)) (db (if xb (aref xb 9) 0)))
        (if a (setcdr a vb) (push (cons here vb) files--buffer-save-ticks))
        (if b (setcdr b va) (push (cons other va) files--buffer-save-ticks))
        (when xa (aset xa 9 db) (setq da 0))
        (when xb (aset xb 9 da) (setq db 0))
        (setf (nelisp-buffer-tick here) (+ tick da db)
              (nelisp-buffer-tick other) (+ tick da db)))
      ;; `mark-marker' comes from one of two files.
      (dolist (symbol '(emacs-stub--mark-markers emacs-cc-mark--markers))
        (when (boundp symbol)
          (emacs-cc-buffer-1--swap-entries (symbol-value symbol) here other)))
      (emacs-cc-buffer-1--swap-entries nelisp--buffer-multibyte-table here other)
      (dolist (symbol '(buffer-undo-list mark-active bidi-display-reordering
                        bidi-paragraph-direction bidi-paragraph-separate-re
                        bidi-paragraph-start-re))
        (let ((a (buffer-local-value symbol here)) (b (buffer-local-value symbol other)))
          (unless (eq a b)
            (set (make-local-variable symbol) b)
            (with-current-buffer other (set (make-local-variable symbol) a)))))
      (setq-local point-before-scroll nil)
      (with-current-buffer other (setq-local point-before-scroll nil))
      (let ((a enable-multibyte-characters)
            (b (buffer-local-value 'enable-multibyte-characters other)))
        (unless (eq a b)
          (nelisp--bset-enable-multibyte-characters b)
          (with-current-buffer other (nelisp--bset-enable-multibyte-characters a))))
      ;; The windows' own point follows their buffer, not the text.
      (when (fboundp 'walk-windows)
        (walk-windows
         (lambda (window)
           (let ((shown (window-buffer window)))
             (when (and (memq shown (list here other))
                        (not (and (eq window (selected-window)) (eq shown here))))
               (set-window-point window (with-current-buffer shown (point-min))))))
         t t))
      nil)))

(defun emacs-cc-buffer-1--take-text (buffer)
  "Return (TEXT POINT MIN MAX MARKERS) describing all of BUFFER's text."
  (with-current-buffer buffer
    (let ((point (point))
          (min (point-min))
          (max (point-max))
          (table (and (fboundp 'nelisp-buffer-markers)
                      (nelisp-buffer-markers buffer)))
          (markers nil))
      (when table
        (maphash (lambda (marker _)
                   (when (marker-position marker)
                     (push (cons marker (marker-position marker)) markers)))
                 table))
      (save-restriction
        (widen)
        (list (buffer-substring (point-min) (point-max))
              point min max markers enable-multibyte-characters
              (buffer-modified-p))))))

(defun emacs-cc-buffer-1--put-text (buffer state)
  "Make BUFFER hold the text STATE, from `emacs-cc-buffer-1--take-text'."
  (with-current-buffer buffer
    (let ((inhibit-read-only t)
          (inhibit-modification-hooks t))
      (widen)
      (erase-buffer)
      (set-buffer-multibyte (nth 5 state))
      (insert (nth 0 state))
      (dolist (marker (nth 4 state))
        (set-marker (car marker) (cdr marker) buffer))
      (narrow-to-region (nth 2 state) (nth 3 state))
      (goto-char (nth 1 state))
      (set-buffer-modified-p (nth 6 state)))))

(unless (fboundp 'bury-buffer-internal)
  (defun bury-buffer-internal (buffer)
    "Move BUFFER to the end of the buffer list."
    (nelisp-buffer-bury-buffer (emacs-cc-buffer-1--buffer buffer))))

(unless (fboundp 'delete-all-overlays)
  (defun delete-all-overlays (&optional buffer)
    "Delete all overlays of BUFFER, defaulting to the current buffer."
    (let ((target (or buffer (current-buffer))))
      (unless (bufferp target) (signal 'wrong-type-argument (list 'bufferp target)))
      (when (buffer-live-p target)
        (if (fboundp 'emacs-buffer-delete-all-overlays)
            (emacs-buffer-delete-all-overlays target)
          (with-current-buffer target (mapc #'delete-overlay (overlays-in (point-min) (point-max))))))
      nil)))

(unless (fboundp 'find-buffer)
  (defun find-buffer (variable value)
    "Return a live buffer whose buffer-local VARIABLE equals VALUE."
    (unless (symbolp variable) (signal 'wrong-type-argument (list 'symbolp variable)))
    (catch 'found
      (dolist (buffer (buffer-list))
        (when (and (buffer-live-p buffer)
                   (local-variable-p variable buffer)
                   (equal (buffer-local-value variable buffer) value))
          (throw 'found buffer)))
      nil)))

(unless (fboundp 'get-truename-buffer)
  (defun get-truename-buffer (filename)
    "Return the first live buffer whose file truename equals FILENAME.
Compare FILENAME directly with `buffer-file-truename', without resolving
the file name.  Symbols compare by their names, as with `string-equal'."
    (catch 'found
      (dolist (buffer (buffer-list))
        (when (buffer-live-p buffer)
          (let ((true (condition-case nil
                          (buffer-local-value 'buffer-file-truename buffer)
                        (void-variable nil))))
            (when (and true (string-equal true filename))
              (throw 'found buffer)))))
      nil)))

(unless (fboundp 'internal--set-buffer-modified-tick)
  (defun internal--set-buffer-modified-tick (tick &optional buffer)
    "Set BUFFER's modification tick to TICK when supported."
    (let ((target (or buffer (current-buffer))))
      (unless (fixnump tick) (signal 'wrong-type-argument (list 'fixnump tick)))
      (emacs-cc-buffer-1--buffer target)
      (when (fboundp 'emacs-buffer-set-modified-tick)
        (emacs-buffer-set-modified-tick tick target))
      tick)))

(unless (fboundp 'other-buffer)
  (defun other-buffer (&optional buffer visible-ok frame)
    "Return the most recently selected buffer other than BUFFER."
    (let* ((exclude (and (bufferp buffer) (buffer-live-p buffer) buffer))
           (buffers (if (and frame (frame-live-p frame))
                        (buffer-list frame) (buffer-list)))
           (chosen (or (cl-find-if (lambda (b) (and (not (eq b exclude))
                                                   (not (string-prefix-p " " (buffer-name b)))
                                                   (or visible-ok (not (get-buffer-window b t))))) buffers)
                       (cl-find-if (lambda (b) (and (not (eq b exclude))
                                                   (not (string-prefix-p " " (buffer-name b)))))
                                   (buffer-list)))))
      (or chosen (get-buffer-create "*scratch*")))))

(unless (fboundp 'set-buffer-major-mode)
  (defun set-buffer-major-mode (buffer)
    "Set an appropriate major mode for BUFFER."
    (let ((target (emacs-cc-buffer-1--buffer buffer)))
      (with-current-buffer target
        (funcall (if (equal (buffer-name target) "*scratch*")
                     initial-major-mode (default-value 'major-mode))))
      nil)))

(provide 'emacs-cc-buffer-1)
;;; emacs-cc-buffer-1.el ends here
