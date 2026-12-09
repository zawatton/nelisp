;;; ir-asd-row.el --- Repeat the startup walk on the GNU install tree -*- lexical-binding: t; -*-

(defvar normal-top-level-add-subdirs-inode-list)
(defvar selfgate-sink)

(defun selfgate-addsubdirs-workload (n root &optional expected-visited)
  "Measure N startup walk calls with the inode set carried across calls."
  (unless (byte-code-function-p
           (symbol-function 'normal-top-level-add-subdirs-to-load-path))
    (error "Expected byte-compiled startup walk"))
  (let ((normal-top-level-add-subdirs-inode-list nil)
        (step (byte-compile
               '(lambda (root)
                  (let ((load-path nil)
                        (default-directory root))
                    (normal-top-level-add-subdirs-to-load-path)
                    (length load-path))))))
    ;; Both the N=0 and N>0 runs pay for the initial traversal once.
    (unless (= (funcall step root) 0) (error "Unexpected load-path after initial walk"))
    (let ((visited (length normal-top-level-add-subdirs-inode-list)))
      (unless (if expected-visited (= visited expected-visited) (> visited 1))
        (error "Unexpected initial startup walk: %s visited %d" root visited)))
    (let ((visited normal-top-level-add-subdirs-inode-list))
      (dotimes (_ n)
        (setq selfgate-sink (funcall step root)))
      (unless (and (eq visited normal-top-level-add-subdirs-inode-list)
                   (or (= n 0) (eq selfgate-sink 0)))
        (error "Unexpected repeated startup walk: %s" root)))
    (princ "IR-ROW-COMPLETE\n")))

(defun selfgate-asd (n)
  "Measure N repeated walks of the GNU 31.1 version directory."
  (let ((root (getenv "SELFGATE_ASDROOT")))
    (unless root (error "Set SELFGATE_ASDROOT to the GNU installation directory"))
    (selfgate-addsubdirs-workload n (file-name-as-directory root))))
