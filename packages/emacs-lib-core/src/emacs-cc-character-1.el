;;; emacs-cc-character-1.el --- character.c primitives -*- lexical-binding: t; -*-

(unless (fboundp 'char-resolve-modifiers)
  (defun char-resolve-modifiers (char)
    "Resolve modifiers in the character CHAR.
The value is a character with modifiers resolved into the character
code.  Unresolved modifiers are kept in the value."
    (unless (fixnump char)
      (signal 'wrong-type-argument (list 'fixnump char)))
    (let ((control #x4000000) (shift #x2000000) (modifiers #xfc00000))
      ;; Reflect Shift/Control only into ASCII.  Preserve all other modifier
      ;; bits and unresolved modifiers, matching character.c.
      (when (<= (logand char (lognot modifiers)) 127)
        (when (/= 0 (logand char shift))
          (let ((byte (logand char 255)))
            (cond
             ((and (>= byte ?A) (<= byte ?Z))
              (setq char (logand char (lognot shift))))
             ((and (>= byte ?a) (<= byte ?z))
              (setq char (- (logand char (lognot shift)) 32)))
             ((<= (logand char (lognot modifiers)) 32)
              (setq char (logand char (lognot shift)))))))
        (when (/= 0 (logand char control))
          (let ((byte (logand char 255)) (base (logand char 127)))
            (cond
             ((= byte 32) (setq char (logand char (lognot (logior 127 control)))))
             ((= byte 63)
              (setq char (logior 127 (logand char (lognot (logior 127 control))))))
             ((or (and (>= (logand char 95) ?A) (<= (logand char 95) ?Z))
                  (and (>= base ?@) (<= base ?_)))
              (setq char (logand char (logior 31 (lognot (logior 127 control))))))))))
      char)))

(unless (fboundp 'get-byte)
  (defun get-byte (&optional position string)
  "Return a byte value of a character at point."
  (if string
      (progn
        (unless (stringp string)
          (signal 'wrong-type-argument (list 'stringp string)))
        (let* ((index (or position 0))
               (_ (unless (and (integerp index) (>= index 0))
                    (signal 'wrong-type-argument (list 'wholenump index))))
               (char (aref string index)))
          (if (multibyte-string-p string)
              (emacs-cc-character-1--byte-from-char char)
            char)))
    (let* ((pos (or position (point)))
           (char (char-after pos)))
      (if enable-multibyte-characters
          (emacs-cc-character-1--byte-from-char char)
        char)))))

(defun emacs-cc-character-1--byte-from-char (char)
  "Return CHAR as a byte, signaling when it has no byte representation."
  (let ((byte (multibyte-char-to-unibyte char)))
    (if (< byte 0)
        (error "Not an ASCII nor an 8-bit character: %d" char)
      byte)))

(provide 'emacs-cc-character-1)

(defvar emacs-cc-character-1--raw-char-from-name
  (and (fboundp 'char-from-name) (symbol-function 'char-from-name)))

(when emacs-cc-character-1--raw-char-from-name
  (defun char-from-name (&rest arguments)
    "Return a character as a number from its Unicode name STRING."
    (when (or (< (length arguments) 1) (> (length arguments) 2))
      (signal 'wrong-number-of-arguments
              (list '(1 . 2) (length arguments))))
    (apply emacs-cc-character-1--raw-char-from-name arguments)))

(defvar emacs-cc-character-1--raw-char-to-name
  (and (fboundp 'char-to-name) (symbol-function 'char-to-name)))

(when emacs-cc-character-1--raw-char-to-name
  (defun char-to-name (&rest arguments)
    "Return the Unicode name for CHAR, if it has one, else nil."
    (unless (= (length arguments) 1)
      (signal 'wrong-number-of-arguments
              (list '(1 . 1) (length arguments))))
    (apply emacs-cc-character-1--raw-char-to-name arguments)))

(defvar emacs-cc-character-1--raw-get-char-code-property
  (and (fboundp 'get-char-code-property)
       (symbol-function 'get-char-code-property)))
(defvar emacs-cc-character-1--raw-put-char-code-property
  (and (fboundp 'put-char-code-property)
       (symbol-function 'put-char-code-property)))

(when emacs-cc-character-1--raw-get-char-code-property
  (defun get-char-code-property (&rest arguments)
    "Return the value of CHAR's PROPNAME property."
    (unless (= (length arguments) 2)
      (signal 'wrong-number-of-arguments
              (list '(2 . 2) (length arguments))))
    (apply emacs-cc-character-1--raw-get-char-code-property arguments)))

(when emacs-cc-character-1--raw-put-char-code-property
  (defun put-char-code-property (&rest arguments)
    "Store CHAR's PROPNAME property with VALUE."
    (unless (= (length arguments) 3)
      (signal 'wrong-number-of-arguments
              (list '(3 . 3) (length arguments))))
    (apply emacs-cc-character-1--raw-put-char-code-property arguments)))

(defun emacs-cc-character-1--checked-arity (name minimum maximum native &rest arguments)
  (unless (and (>= (length arguments) minimum)
               (<= (length arguments) maximum))
    (signal 'wrong-number-of-arguments
            (list (cons minimum maximum) (length arguments))))
  (apply native arguments))
(when emacs-cc-character-1--raw-char-from-name
  (fset 'char-from-name
        (apply-partially #'emacs-cc-character-1--checked-arity
                         'char-from-name 1 2
                         emacs-cc-character-1--raw-char-from-name)))
(when emacs-cc-character-1--raw-char-to-name
  (fset 'char-to-name
        (apply-partially #'emacs-cc-character-1--checked-arity
                         'char-to-name 1 1
                         emacs-cc-character-1--raw-char-to-name)))
(when emacs-cc-character-1--raw-get-char-code-property
  (fset 'get-char-code-property
        (apply-partially #'emacs-cc-character-1--checked-arity
                         'get-char-code-property 2 2
                         emacs-cc-character-1--raw-get-char-code-property)))
(when emacs-cc-character-1--raw-put-char-code-property
  (fset 'put-char-code-property
        (apply-partially #'emacs-cc-character-1--checked-arity
                         'put-char-code-property 3 3
                         emacs-cc-character-1--raw-put-char-code-property)))
