;;; par-cxnet1-wait.el --- process wait timing and selection -*- lexical-binding: t; -*-

(defun par-cxnet1--cpu-ticks ()
  (with-temp-buffer
    (insert-file-contents "/proc/self/stat")
    (goto-char (point-max))
    (search-backward ")")
    (forward-char)
    (let ((fields (split-string (buffer-substring-no-properties
                                 (point) (point-max)) nil t)))
      (+ (string-to-number (nth 11 fields))
         (string-to-number (nth 12 fields))))))

(let* ((before (par-cxnet1--cpu-ticks))
       (start (float-time))
       (_ (accept-process-output nil 3))
       (elapsed (- (float-time) start))
       (used (- (par-cxnet1--cpu-ticks) before)))
  (prin1 (list 'idle (>= elapsed 2.9) (<= used 5)))
  (terpri))

(let ((one nil) (two nil) (p1 nil) (p2 nil))
  (unwind-protect
      (progn
        (setq p1 (make-process :name "cxnet1-one" :buffer nil :noquery t
                               :connection-type 'pipe
                               :command '("/bin/sh" "-c" "sleep 0.05; printf one")
                               :filter (lambda (_p s) (setq one (concat one s))))
              p2 (make-process :name "cxnet1-two" :buffer nil :noquery t
                               :connection-type 'pipe
                               :command '("/bin/sh" "-c" "sleep 0.2; printf two")
                               :filter (lambda (_p s) (setq two (concat two s)))))
        (accept-process-output p1 1 nil t)
        (prin1 (list 'just-this-one (equal one "one") (null two)))
        (terpri)
        (while (or (process-live-p p1) (process-live-p p2))
          (accept-process-output nil 0.1))
        (prin1 (list 'drained (equal two "two")))
        (terpri))
    (when (and p1 (process-live-p p1)) (delete-process p1))
    (when (and p2 (process-live-p p2)) (delete-process p2))))
