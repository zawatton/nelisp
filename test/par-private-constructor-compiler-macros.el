;;; par-private-constructor-compiler-macros.el --- Constructor expansion parity  -*- lexical-binding: t; -*-

(require 'cl-lib)
(require 'cl-macs)
(require 'bytecomp)

(unless (featurep 'nelisp-emacs-compat)
  (let* ((root (expand-file-name ".." (file-name-directory load-file-name)))
         (load-path
          (append (mapcar (lambda (dir) (expand-file-name dir root))
                          '("src" "packages/emacs-lib-core/src"
                            "packages/nelisp-regex/src"))
                  load-path)))
    (require 'nelisp-emacs-compat)))

(defun par-private-constructor-values (fn)
  (let* ((objects (funcall fn 5))
         (text (nth 0 objects))
         (buffer (nth 1 objects))
         (marker (nth 2 objects)))
    (list (nelisp-text-buffer-p text)
          (nelisp-text-buffer-gap-start text)
          (nelisp-text-buffer-char-count text)
          (nelisp-text-buffer-multibyte-p text)
          (nelisp-ec-buffer-p buffer)
          (nelisp-ec-buffer-name buffer)
          (nelisp-ec-buffer-point buffer)
          (nelisp-ec-marker-p marker)
          (nelisp-ec-marker-position marker)
          (nelisp-ec-marker-insertion-type marker))))

(let* ((form '(lambda (value)
                (list (nelisp-text-buffer--make-raw :char-count value :multibyte-p nil)
                      (nelisp-ec-buffer--make-raw :name "example" :point (+ 1 value))
                      (nelisp-ec-marker--make-raw :position (* 2 value) :insertion-type t))))
       (source (eval form t))
       (expected (par-private-constructor-values source)))
  (dotimes (_ 2)
    (let* ((calls (cdr (nth 2 form)))
           (expansions (mapcar #'cl-compiler-macroexpand calls))
           (expanded (cons 'lambda (cons '(value) (list (cons 'list expansions)))))
           (compiled (byte-compile form))
           (expansion (par-private-constructor-values (eval expanded t)))
           (compiled-result (par-private-constructor-values compiled)))
      (prin1 (list (cl-every (lambda (call expansion) (not (eq call expansion)))
                           calls expansions)
                   (byte-code-function-p compiled) expected
                   (equal expansion expected)
                   (equal compiled-result expected)))
      (terpri))
    (garbage-collect)
    (garbage-collect)))

;;; par-private-constructor-compiler-macros.el ends here
