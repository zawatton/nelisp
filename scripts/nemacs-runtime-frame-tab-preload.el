;;; nemacs-runtime-frame-tab-preload.el --- frame/tab runtime image cells -*- lexical-binding: t; -*-

;;; Code:

;; Byte-compiling during the bake before the GNU libraries are loaded
;; autoloads bytecomp, which drags cl-generic in early and breaks its
;; later preload (void-variable method-cache).  Compile at once when
;; bytecomp is already loaded; otherwise queue the names, and the image
;; preload compiles them once bytecomp loads.
(defvar nemacs-runtime--deferred-byte-compile nil
  "Function names whose byte-compilation waits for bytecomp.")
(unless (fboundp 'nemacs-runtime-defer-byte-compile)
  (defun nemacs-runtime-defer-byte-compile (symbols)
    "Byte-compile SYMBOLS now if bytecomp is loaded, else queue them."
    (if (featurep 'bytecomp)
        (dolist (symbol symbols)
          (byte-compile symbol))
      (setq nemacs-runtime--deferred-byte-compile
            (append nemacs-runtime--deferred-byte-compile symbols)))))

(dolist (symbol '(defface make-mode-line-mouse-map
                          define-derived-mode easy-menu-binding
                          substitute-command-keys))
  (put symbol 'emacs-stub-bulk t))

(unless (fboundp 'defface)
  (defmacro defface (name spec doc &rest opts)
    "Early runtime-image fallback for top-level face declarations."
    `(progn
       (if (fboundp 'custom-declare-face)
           (custom-declare-face ',name ,spec ,doc ,@opts)
         (put ',name 'face-defface-spec ,spec))
       ',name)))

(unless (fboundp 'make-mode-line-mouse-map)
  (fset 'make-mode-line-mouse-map
        #'(lambda (mouse function)
           (let ((map (if (fboundp 'make-sparse-keymap)
                          (make-sparse-keymap)
                        (list 'keymap))))
             (if (fboundp 'define-key)
                 (define-key map (vector 'mode-line mouse) function)
               (setcdr map (cons (cons (vector 'mode-line mouse) function)
                                 (cdr map))))
             map))))

(unless (fboundp 'define-derived-mode)
  (defmacro define-derived-mode (child parent name &optional doc &rest body)
    "Early runtime-image fallback for calendar/text-mode top-level modes."
    (if (fboundp 'emacs-mode-define-derived-mode)
        (append (list 'emacs-mode-define-derived-mode child parent name doc)
                body)
      `(progn
         (defun ,child ()
           ,doc
           (interactive)
           ,@body)
         (put ',child 'derived-mode-parent ',parent)
         ',child))))

(unless (fboundp 'easy-menu-binding)
  (defmacro easy-menu-binding (&rest _maps)
    "Early runtime-image fallback for menu probes."
    nil))

(unless (fboundp 'substitute-command-keys)
  (fset 'substitute-command-keys
        #'(lambda (string &optional _no-face)
           string)))

(unless (fboundp 'assq)  ; native in current NeLisp; never shadow it
  (fset 'assq
        #'(lambda (key alist)
           (let ((tail alist)
                 (found nil))
             (while tail
               (if (eq (car (car tail)) key)
                   (progn
                     (setq found (car tail))
                     (setq tail nil))
                 (setq tail (cdr tail))))
             found))))

(unless (fboundp 'nth)  ; native in current NeLisp; never shadow it
  (fset 'nth
        #'(lambda (index list)
           (let ((tail list)
                 (i index))
             (while (> i 0)
               (setq tail (cdr tail))
               (setq i (- i 1)))
             (car tail)))))

;; Variadic `append': earlier args are copied, the final arg is the tail
;; (used as-is).  The previous 2-arg form silently dropped every argument
;; past the second, which broke backquote splicing `(a ,x ,@b)' -> the macro
;; expander emits `(append (list 'a) (list x) b)' (3 args), so `,@b' vanished;
;; that in turn broke `with-current-buffer' (its `(progn (set-buffer ..) ,@body)'
;; lost its body) and any cl-macro built on backquote.
(unless (fboundp 'append)  ; native in current NeLisp; never shadow it
  (fset 'append
        #'(lambda (&rest lists)
           (cond
            ((null lists) nil)
            ((null (cdr lists)) (car lists))
            (t
             (let* ((rev (reverse lists))
                    (result (car rev))    ; last list = tail, used as-is
                    (earlier (cdr rev)))  ; remaining lists, last-to-first
               (while earlier
                 ;; Collect this arg's elements (reversed) into ACC.  Non-final
                 ;; args may be a list, vector, or string -- match the core
                 ;; `append', which converts any sequence (this is why
                 ;; `(append VECTOR nil)' / `vconcat' work).
                 (let ((acc nil) (cur (car earlier)))
                   (cond
                    ((consp cur)
                     (while (consp cur)
                       (setq acc (cons (car cur) acc))
                       (setq cur (cdr cur))))
                    ((or (vectorp cur) (stringp cur))
                     (let ((i 0) (n (length cur)))
                       (while (< i n)
                         (setq acc (cons (aref cur i) acc))
                         (setq i (1+ i))))))
                   (while acc
                     (setq result (cons (car acc) result))
                     (setq acc (cdr acc))))
                 (setq earlier (cdr earlier)))
               result))))))

(setq emacs-frame--runtime-id-counter 0)
(setq emacs-frame--runtime-registry nil)
(setq emacs-frame--runtime-selected-frame nil)

(defun emacs-frame--runtime-cell (frame key)
  "Return FRAME's cell for KEY."
  (assq key frame))

(defun emacs-frame--runtime-ref (frame key)
  "Return FRAME's value for KEY."
  (cdr (assq key frame)))

(fset 'emacs-frame--runtime-set
      #'(lambda (frame key value)
         (let ((cell (emacs-frame--runtime-cell frame key)))
           (if cell
               (setcdr cell value)
             (setq frame (cons (cons key value) frame)))
           value)))

(fset 'emacs-frame--runtime-frame-object-p
      #'(lambda (object)
         ;; A frame object is an alist; other cons objects (e.g. the
         ;; `(emacs-window ...)' window list `framep' sees via `window-frame')
         ;; have non-cons elements, on which this runtime's `assq' signals
         ;; (wrong-type-argument listp SYMBOL) instead of skipping them.
         (if (consp object)
             (if (consp (car object))
                 (if (assq 'nemacs-frame object) t nil)
               nil)
           nil)))

(defun emacs-frame--runtime-live-p (object)
  "Return non-nil when OBJECT is a registered frame not marked dead."
  ;; Registry membership establishes identity before inspecting slots.
  (and (memq object emacs-frame--runtime-registry)
       (not (cdr (assq 'dead object)))))

;; Every runtime frame query goes through these; compiled, not interpreted.
;; runtime-cell and runtime-ref stay closures: their FX and native rows
;; (row 4290) are faster than bytecode.
(nemacs-runtime-defer-byte-compile '(emacs-frame--runtime-live-p))

(fset 'emacs-frame--runtime-put-parameter
      #'(lambda (frame key value)
         (let* ((pcell (emacs-frame--runtime-cell frame 'parameters))
                (plist (cdr pcell))
                (existing (assq key plist)))
           (if existing
               (setcdr existing value)
             (setcdr pcell (cons (cons key value) plist)))
           value)))

(fset 'emacs-frame--runtime-apply-parameters
      #'(lambda (frame parameters)
         (dolist (pair parameters)
           (let ((key (car pair))
                 (value (cdr pair)))
             (cond
              ((eq key 'width)
               (emacs-frame--runtime-set frame 'width value)
               (emacs-frame--runtime-set frame 'pixel-width (* value 8)))
              ((eq key 'height)
               (emacs-frame--runtime-set frame 'height value)
               (emacs-frame--runtime-set frame 'pixel-height (* value 16)))
              ((eq key 'left)
               (emacs-frame--runtime-set frame 'left value))
              ((eq key 'top)
               (emacs-frame--runtime-set frame 'top value))
              ((eq key 'name)
               (emacs-frame--runtime-set frame 'name value))
              ((eq key 'visibility)
               (emacs-frame--runtime-set frame 'visible value)))
             (emacs-frame--runtime-put-parameter frame key value)))
         ;; Turning the TTY menu bar off or on gives its row back or takes
         ;; it again: lay the windows out and repaint, as GNU Emacs does.
         (if (and (assq 'menu-bar-lines parameters)
                  (fboundp 'nemacs-main--menu-bar-lines-changed))
             (nemacs-main--menu-bar-lines-changed frame parameters))
         frame))

(fset 'emacs-frame--runtime-make-frame-object
      #'(lambda (&optional parameters)
         (setq emacs-frame--runtime-id-counter
               (+ emacs-frame--runtime-id-counter 1))
         (let* ((id emacs-frame--runtime-id-counter)
                (frame (list (cons 'nemacs-frame t)
                             (cons 'id id)
                             (cons 'backend 'stub)
                             (cons 'name (concat "F" (number-to-string id)))
                             (cons 'width 80)
                             (cons 'height (if noninteractive 25 24))
                             (cons 'pixel-width 640)
                             (cons 'pixel-height 384)
                             (cons 'left 0)
                             (cons 'top 0)
                             (cons 'visible t)
                             ;; GNU's terminal frame reports the terminal's colors.
                             (cons 'parameters
                                   (list (cons 'tab-bar-lines 0)
                                         (cons 'foreground-color "unspecified-fg")
                                         (cons 'background-color "unspecified-bg")
                                         (cons 'background-mode 'dark)))
                             (cons 'dead nil))))
           (if parameters
               (emacs-frame--runtime-apply-parameters frame parameters)
             nil)
           frame)))

(fset 'emacs-frame--runtime-ensure-initial
      #'(lambda ()
         (if (emacs-frame--runtime-live-p emacs-frame--runtime-selected-frame)
             nil
           (let ((frame (emacs-frame--runtime-make-frame-object nil)))
             (setq emacs-frame--runtime-registry (list frame))
             (setq emacs-frame--runtime-selected-frame frame)))
         emacs-frame--runtime-selected-frame))

(fset 'emacs-frame--runtime-get
      #'(lambda (&optional frame)
         (let ((target (if frame
                           frame
                         (emacs-frame--runtime-ensure-initial))))
           (cond
            ((emacs-frame--runtime-live-p target) target)
            ;; A value that can name no frame is an error, as is a dead
            ;; frame.  Frame records of other providers, which GNU's
            ;; frame.el passes here while preloading, fall back.
            ((or (symbolp target) (numberp target) (stringp target)
                 (emacs-frame--runtime-frame-object-p target))
             (signal 'wrong-type-argument (list 'frame-live-p target)))
            (t (emacs-frame--runtime-ensure-initial))))))

(fset 'emacs-frame-reset
      #'(lambda ()
         (setq emacs-frame--runtime-id-counter 0)
         (setq emacs-frame--runtime-registry nil)
         (setq emacs-frame--runtime-selected-frame nil)
         nil))

(fset 'framep
      #'(lambda (object)
         ;; A terminal frame answers t, as in GNU Emacs.
         (let ((backend (if (emacs-frame--runtime-frame-object-p object)
                            (emacs-frame--runtime-ref object 'backend))))
           (if (memq backend '(stub tui)) t backend))))

(fset 'frame-live-p
      #'(lambda (object)
         ;; Registry and slot reads inlined: `display-graphic-p' reaches this
         ;; through `terminal-live-p' several times a cursor key.  Kept a
         ;; closure so the baked native row (compall-baked-pin) still covers it.
         (let ((backend (and (memq object emacs-frame--runtime-registry)
                             (not (cdr (assq 'dead object)))
                             (cdr (assq 'backend object)))))
           (if (memq backend '(stub tui)) t backend))))

(defun emacs-frame--runtime-window-system (&optional frame)
  "Return the window system of FRAME, nil for a terminal or stub frame."
  ;; The synthetic batch frame is a terminal for Lisp callers.
  (let* ((target (or frame (selected-frame)))
         (type (framep target)))
    (unless type
      (signal 'wrong-type-argument (list 'framep target)))
    (unless (memq type '(t stub)) type)))

(nemacs-runtime-defer-byte-compile '(emacs-frame--runtime-window-system))

(fset 'window-system #'emacs-frame--runtime-window-system)

;; Core's `nelisp--check-live-frame' (nelisp-stdlib-prelude.el) is the single
;; chokepoint behind `internal-lisp-face-p', `internal-make-lisp-face',
;; `internal-copy-lisp-face', `internal-get/set-lisp-face-attribute',
;; `internal-lisp-face-empty-p', `internal-merge-in-global-face',
;; and `frame-parameter'/`set-frame-parameter': it
;; unconditionally signals `wrong-type-argument' for ANY non-nil FRAME, on
;; the documented assumption that "this runtime never creates a frame" (so
;; `frame-list' is always `(nil)' and no FRAME argument can ever be live).
;; That assumption no longer holds once this file installs a real frame
;; registry above (`frame-list'/`frame-live-p'/`make-frame' etc. now return
;; genuine, non-nil frame objects), so every vendor `make-face' call's
;; `(dolist (frame (frame-list)) (internal-make-lisp-face face frame))'
;; aborts on its first iteration -- observed via the magit/transient bundle's
;; `defface' forms (S5.4).  All of the functions above use a single
;; global-only store regardless of which particular frame is passed (their
;; own comments say so: "F is always NULL in this runtime's terms"), so
;; accepting a genuinely live frame here is safe: it degrades to exactly the
;; same global-store behavior core already gives a nil FRAME.  Override
;; unconditionally (core's own `nelisp--check-live-frame' is not
;; `unless fboundp'-guarded), consulting the real `frame-live-p' just
;; defined above instead of unconditionally rejecting every FRAME.
(defun emacs-frame--runtime-check-live-frame (frame)
  "Signal `wrong-type-argument' unless FRAME is a live frame."
  (unless (frame-live-p frame)
    (signal 'wrong-type-argument (list 'frame-live-p frame))))

(nemacs-runtime-defer-byte-compile '(emacs-frame--runtime-check-live-frame))

(fset 'nelisp--check-live-frame #'emacs-frame--runtime-check-live-frame)

(fset 'selected-frame
      #'(lambda ()
         (emacs-frame--runtime-ensure-initial)))

(fset 'emacs-frame--runtime-frame-list
      #'(lambda ()
          "Return a fresh list of live runtime frames in registry order."
          (if (assq 'frame-list (bound-and-true-p emacs-frame-backend-alist))
              (emacs-frame-backend-call 'frame-list)
            (let ((selected (emacs-frame--runtime-ensure-initial))
                  (frames emacs-frame--runtime-registry)
                  live)
              (if (and (eq (car frames) selected) (null (cdr frames)))
                  (list selected)
                (dolist (frame frames (nreverse live))
                  (unless (cdr (assq 'dead frame))
                    (push frame live))))))))

(defalias 'frame-list #'emacs-frame--runtime-frame-list)

(fset 'make-frame
      #'(lambda (&optional parameters)
         (emacs-frame--runtime-ensure-initial)
         (let ((frame (emacs-frame--runtime-make-frame-object parameters)))
           (setq emacs-frame--runtime-registry
                 (append emacs-frame--runtime-registry (list frame)))
           frame)))

(fset 'delete-frame
      #'(lambda (&optional frame force)
         ;; A backend's frames are its own; else deleting a dead frame
         ;; does nothing, as in GNU.
         (if (assq 'delete-frame (bound-and-true-p emacs-frame-backend-alist))
             (emacs-frame-backend-call 'delete-frame frame force)
         (unless (and frame (emacs-frame--runtime-frame-object-p frame)
                      (cdr (assq 'dead frame)))
           (when (and frame (or (symbolp frame) (numberp frame) (stringp frame)))
             (signal 'wrong-type-argument (list 'framep frame)))
           (let ((target (emacs-frame--runtime-get frame)))
             (when (<= (length (frame-list)) 1)
               (error "Attempt to delete the sole visible or iconified frame"))
             (emacs-frame--runtime-set target 'dead t)
             (when (eq target emacs-frame--runtime-selected-frame)
               (setq emacs-frame--runtime-selected-frame (car (frame-list))))
             nil)))))

(fset 'delete-other-frames
      #'(lambda (&optional frame)
         (let ((keep (emacs-frame--runtime-get frame)))
           (dolist (candidate (frame-list))
             (if (eq candidate keep)
                 nil
               (delete-frame candidate)))
           nil)))

(fset 'window-frame
      #'(lambda (&optional window)
         (cond
          ((framep window) window)
          ((and window (not (windowp window)))
           (signal 'wrong-type-argument (list 'window-valid-p window)))
          (t (selected-frame)))))

(fset 'frame-width
      #'(lambda (&optional frame)
         (emacs-frame--runtime-ref (emacs-frame--runtime-get frame) 'width)))

(fset 'frame-height
      #'(lambda (&optional frame)
         (emacs-frame--runtime-ref (emacs-frame--runtime-get frame) 'height)))

;; A batch or terminal frame has one-character cells, as in GNU; only a
;; graphical frame keeps the 8x16 pseudo-pixel cell.
;; The variable costs a tenth of `display-graphic-p', and redisplay asks often.
(fset 'frame-char-width
      #'(lambda (&optional frame)
         (if (and frame (not (framep frame)))
             (signal 'wrong-type-argument (list 'framep frame))
           (if window-system 8 1))))
(fset 'frame-char-height
      #'(lambda (&optional frame)
         (if (and frame (not (framep frame)))
             (signal 'wrong-type-argument (list 'framep frame))
           (if window-system 16 1))))

(fset 'frame-pixel-width
      #'(lambda (&optional frame)
         (emacs-frame--runtime-ref
          (emacs-frame--runtime-get frame) 'pixel-width)))

(fset 'frame-pixel-height
      #'(lambda (&optional frame)
         (emacs-frame--runtime-ref
          (emacs-frame--runtime-get frame) 'pixel-height)))

(fset 'set-frame-size
      #'(lambda (frame cols lines &optional pixelwise)
         (if (assq 'set-frame-size (bound-and-true-p emacs-frame-backend-alist))
             (emacs-frame-backend-call 'set-frame-size frame cols lines pixelwise)
         (let ((target (emacs-frame--runtime-get frame)))
           (unless (integerp cols) (signal 'wrong-type-argument (list 'integerp cols)))
           (unless (integerp lines) (signal 'wrong-type-argument (list 'integerp lines)))
           (emacs-frame--runtime-set target 'width cols)
           (emacs-frame--runtime-set target 'height lines)
           (emacs-frame--runtime-set target 'pixel-width (* cols 8))
           (emacs-frame--runtime-set target 'pixel-height (* lines 16))
           nil))))

(fset 'set-frame-position
      #'(lambda (frame x y)
         (if (assq 'set-frame-position (bound-and-true-p emacs-frame-backend-alist))
             (emacs-frame-backend-call 'set-frame-position frame x y)
         (let ((target (emacs-frame--runtime-get frame)))
           (unless (integerp x) (signal 'wrong-type-argument (list 'integerp x)))
           (unless (integerp y) (signal 'wrong-type-argument (list 'integerp y)))
           (emacs-frame--runtime-set target 'left x)
           (emacs-frame--runtime-set target 'top y)
           nil))))

(fset 'frame-parameters
      #'(lambda (&optional frame)
         (when (and frame (or (symbolp frame) (numberp frame) (stringp frame)))
           (signal 'wrong-type-argument (list 'framep frame)))
         (let ((target (emacs-frame--runtime-get frame)))
           (append
            (list (cons 'width (emacs-frame--runtime-ref target 'width))
                  (cons 'height (emacs-frame--runtime-ref target 'height))
                  (cons 'left (emacs-frame--runtime-ref target 'left))
                  (cons 'top (emacs-frame--runtime-ref target 'top))
                  (cons 'name (emacs-frame--runtime-ref target 'name))
                  (cons 'visibility
                        (emacs-frame--runtime-ref target 'visible)))
            (emacs-frame--runtime-ref target 'parameters)))))

(defun emacs-frame--runtime-frame-parameter (frame parameter)
  "Return FRAME's PARAMETER, as (cdr (assq PARAMETER (frame-parameters FRAME))).
A live runtime frame record answers a parameter that `frame-parameters'
does not compute or overlay straight from the record's own parameter
alist, the entry `frame-parameters' would return first; window edge
functions ask for scroll-bar parameters several times a cursor key.
Every other query builds the parameter list as before."
  (when (and frame (or (symbolp frame) (numberp frame) (stringp frame)))
    (signal 'wrong-type-argument (list 'framep frame)))
  (unless (symbolp parameter)
    (signal 'wrong-type-argument (list 'symbolp parameter)))
  (if (and frame
           (symbolp parameter)
           ;; Computed here, or overlaid by the shared frame's geometry.
           (not (memq parameter '(width height pixel-width pixel-height left
                                  top name visibility menu-bar-lines
                                  tool-bar-lines)))
           (not (and (fboundp 'emacs-frame-p) (emacs-frame-p frame)))
           (emacs-frame--runtime-live-p frame))
      (cdr (assq parameter (emacs-frame--runtime-ref frame 'parameters)))
    (cdr (assq parameter (frame-parameters frame)))))

(nemacs-runtime-defer-byte-compile '(emacs-frame--runtime-frame-parameter))

(fset 'frame-parameter #'emacs-frame--runtime-frame-parameter)

(fset 'set-frame-parameter
      #'(lambda (frame parameter value)
         (emacs-frame--runtime-apply-parameters
          (emacs-frame--runtime-get frame)
          (list (cons parameter value)))
         value))

(fset 'modify-frame-parameters
      #'(lambda (frame alist)
          (if (assq 'modify-frame-parameters (bound-and-true-p emacs-frame-backend-alist))
              (emacs-frame-backend-call 'modify-frame-parameters frame alist)
            (progn
              (emacs-frame--runtime-apply-parameters
               (emacs-frame--runtime-get frame) alist)
              nil))))

(defun emacs-frame--runtime-frame-visible-p (frame)
  "Return the `visible' slot of the live frame FRAME."
  (unless frame
    (signal 'wrong-type-argument (list 'frame-live-p frame)))
  (emacs-frame--runtime-ref (emacs-frame--runtime-get frame) 'visible))

(nemacs-runtime-defer-byte-compile '(emacs-frame--runtime-frame-visible-p))

(fset 'frame-visible-p #'emacs-frame--runtime-frame-visible-p)

(fset 'make-frame-visible
      #'(lambda (&optional frame)
          (if (assq 'make-frame-visible (bound-and-true-p emacs-frame-backend-alist))
              (emacs-frame-backend-call 'make-frame-visible frame)
            (let ((target (emacs-frame--runtime-get frame)))
              (emacs-frame--runtime-set target 'visible t)
              target))))

(fset 'make-frame-invisible
      #'(lambda (&optional frame force)
         (if (assq 'make-frame-invisible (bound-and-true-p emacs-frame-backend-alist))
             (emacs-frame-backend-call 'make-frame-invisible frame force)
         (let ((target (emacs-frame--runtime-get frame)))
           (unless (or force (< 1 (length (frame-list))))
             (error "Attempt to make invisible the sole visible or iconified frame"))
           (emacs-frame--runtime-set target 'visible nil)
           nil))))

(fset 'raise-frame
      '(lambda (&optional frame)
         (interactive "")
         (emacs-frame--runtime-get frame)
         nil))
(fset 'lower-frame
      '(lambda (&optional frame)
         (interactive "")
         (emacs-frame--runtime-get frame)
         nil))

(fset 'select-frame
      #'(lambda (frame &optional norecord)
           (unless frame
             (signal 'wrong-type-argument (list 'frame-live-p frame)))
         (setq emacs-frame--runtime-selected-frame
               (emacs-frame--runtime-get frame))))

(fset 'frame-focus
      #'(lambda (&optional frame)
         ;; There is no focus redirection.
         (emacs-frame--runtime-get frame)
         nil))

(fset 'frame-windows '(lambda (&optional frame) nil))
(fset 'display-pixel-width '(lambda (&optional display) 1024))
(fset 'display-pixel-height '(lambda (&optional display) 768))

(provide 'frame)
(provide 'emacs-frame-builtins)

;;; nemacs-runtime-frame-tab-preload.el ends here
