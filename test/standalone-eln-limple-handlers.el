;;; standalone-eln-limple-handlers.el --- Exercise generated ELN handler frames -*- lexical-binding: t; -*-

(defvar native-comp-eln-load-path)
(defvar gc-cons-threshold)

(defmacro nelisp-test-eln-assert (form)
  `(unless ,form (error "ELN handler check failed: %S" ',form)))

(defun nelisp-test-eln-signal (payload)
  (garbage-collect)
  (signal 'wrong-type-argument (list 'integerp payload)))

(defun nelisp-test-eln-fork (value)
  (let ((status (syscall-direct 9 0 4096 3 34 -1 0))
        (pid (syscall-direct 57 0 0 0 0 0 0)))
    (nelisp-test-eln-assert (and (> status 4096) (>= pid 0)))
    (if (= pid 0)
        (let ((caught (nelisp-test-eln-catch
                       value (lambda (tag) (throw tag tag)) value)))
          (garbage-collect)
          (nelisp-test-eln-assert (eq caught value))
          (princ "ELN-HANDLER-FORK-CHILD\n")
          (kill-emacs 0))
      (nelisp-test-eln-assert
       (and (= (syscall-direct 61 pid status 0 0 0 0) pid)
            (= (ptr-read-u32 status 0) 0)))
      (syscall-direct 11 status 4096 0 0 0 0)
      (nelisp-test-eln-signal value))))

(let* ((directory (file-name-as-directory (getenv "NELISP_ELN_HANDLER_TEST_TMP")))
       (user-emacs-directory (expand-file-name "user/" directory))
       (native-comp-eln-load-path (list (expand-file-name "eln/" directory)))
       (fixture (expand-file-name "standalone-eln-limple-handler-fixture.el"
                                  (file-name-directory load-file-name)))
       (unit (or (getenv "NELISP_ELN_HANDLER_TEST_UNIT")
                 (expand-file-name "handler.eln" directory)))
       (mode (getenv "NELISP_ELN_HANDLER_TEST_MODE")))
  (make-directory user-emacs-directory t)
  (make-directory (car native-comp-eln-load-path) t)
  (when (or (equal mode "compile") (not (getenv "NELISP_ELN_HANDLER_TEST_UNIT")))
    (require 'nelisp-comp)
    (nelisp-test-eln-assert (nelisp-comp--initialize-backend))
    (nelisp-test-eln-assert (native-comp-available-p))
    (nelisp-test-eln-assert (equal (native-compile fixture unit) unit)))
  (unless (equal mode "compile")
    (require 'nelisp-eln-limple)
    (require 'nelisp-eln-runtime-services)
    (require 'nelisp-eln-handler-port)
    (when (equal mode "nested") (require 'bytecomp))
    (let ((gc-cons-threshold 32768))
      (garbage-collect)
      (if (equal mode "owned")
          (let* ((ran nil)
		 (collect (lambda (&rest _)
                            (unless ran (setq ran t) (garbage-collect)))))
            (advice-add 'nelisp-eln-limple-register-subr :before collect)
            (unwind-protect (native-elisp-load unit)
              (advice-remove 'nelisp-eln-limple-register-subr collect))
            (nelisp-test-eln-assert ran))
	(native-elisp-load unit))
      (garbage-collect)
      (dolist (name '(nelisp-test-eln-condition nelisp-test-eln-catch
						nelisp-test-eln-cleanup nelisp-test-eln-pass
						nelisp-test-eln-assigned nelisp-test-eln-owned))
	(nelisp-test-eln-assert (subr-native-elisp-p (symbol-function name))))
      (let ((payload (vector (list (make-symbol "rooted"))))
            (tag (make-symbol "catch-tag"))
            (count 0))
	(cond
	 ((equal mode "condition")
          (let ((caught (nelisp-test-eln-condition #'nelisp-test-eln-signal payload)))
            (nelisp-test-eln-assert
             (and (eq (car caught) payload) (eq (nth 1 caught) 'wrong-type-argument)
                  (eq (nth 3 caught) payload)))
            (nelisp-test-eln-assert
             (eq (nelisp-test-eln-assigned #'nelisp-test-eln-signal nil payload) payload))))
	 ((equal mode "catch")
          (nelisp-test-eln-assert
           (eq payload (nelisp-test-eln-catch
			tag (lambda (value) (garbage-collect) (throw tag value)) payload))))
	 ((equal mode "cleanup")
          (let ((cleanup (lambda (value)
                           (garbage-collect)
                           (nelisp-test-eln-assert (eq value payload))
                           (setq count (1+ count)))))
            (nelisp-test-eln-assert (eq payload (nelisp-test-eln-cleanup #'identity cleanup payload)))
            (nelisp-test-eln-assert
             (eq payload (catch tag
                           (nelisp-test-eln-cleanup
                            (lambda (value) (throw tag value)) cleanup payload))))
            (nelisp-test-eln-assert (= count 2))
            (let ((caught
                   (catch tag
                     (nelisp-test-eln-condition
                      (lambda (value)
			(nelisp-test-eln-cleanup
			 (lambda (object) (throw tag object))
			 #'nelisp-test-eln-signal value))
                      payload))))
              (nelisp-test-eln-assert
               (and (eq (car caught) payload) (eq (nth 3 caught) payload))))))
	 ((equal mode "nested")
          (let* ((bytecode (byte-compile (lambda (value) (nelisp-test-eln-signal value))))
		 (caught (nelisp-test-eln-condition
                          (lambda (value) (nelisp-test-eln-pass bytecode value)) payload)))
            (nelisp-test-eln-assert
             (and (eq (car caught) payload) (eq (nth 3 caught) payload)))))
	 ((equal mode "fork")
          (let ((caught (nelisp-test-eln-condition #'nelisp-test-eln-fork payload)))
            (nelisp-test-eln-assert
             (and (eq (car caught) payload) (eq (nth 3 caught) payload)))))
	 ((equal mode "owned")
          (let ((weak (make-hash-table :test 'eq :weakness 'value)))
            (nelisp--debug-switch 28)
            (nelisp-test-eln-assert
             (nelisp-test-eln-owned
              (lambda ()
		(let ((object (vector (list 'live-through-handler))))
                  (puthash 'key object weak)
                  object))
              (lambda (value)
		(and (eq value (gethash 'key weak))
                     (equal (aref value 0) '(live-through-handler))))
              (lambda ()
		(garbage-collect)
		(garbage-collect)
		(signal 'wrong-type-argument nil))))))
	 (t (error "Unknown handler test %S" mode)))))))
(princ "ELN-HANDLER-ELF-PASS\n")
