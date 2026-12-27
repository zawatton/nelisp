;;; emacs-cc-process-1.el --- process.c primitives -*- lexical-binding: t; -*-

;;; Code:

(defun emacs-cc-process-1--process (process)
  "Resolve PROCESS like the process.c entry points in batch mode."
  (let ((p (or process (and (fboundp 'get-buffer-process)
                            (get-buffer-process (current-buffer))))))
    (cond ((and (fboundp 'processp) (processp p)) p)
          ((and (bufferp p) (fboundp 'get-buffer-process)
                (get-buffer-process p)) (get-buffer-process p))
          ((stringp p)
           (let ((b (get-buffer p)))
             (or (and b (get-buffer-process b))
                 (and (fboundp 'get-process) (get-process p)))))
          (t nil))))

(defun emacs-cc-process-1--signal-process-error (process)
  (cond ((null process) (error "Buffer %s has no process" (buffer-name)))
        ((stringp process) (error "Process %s does not exist" process))
        (t (signal 'wrong-type-argument (list 'processp process)))))

(unless (fboundp 'continue-process)
  (defun continue-process (&optional process current-group)
    "Continue process PROCESS.  May be process or name of one.
See function `interrupt-process' for more details on usage.
If PROCESS is a network or serial process, resume handling of incoming
traffic."
    (let ((p (emacs-cc-process-1--process process)))
      (if p (if (fboundp 'emacs-process-continue-process)
                (progn (emacs-process-continue-process p current-group) process)
              (error "Process %s cannot be continued" (process-name p)))
        (emacs-cc-process-1--signal-process-error process)))))

(unless (fboundp 'internal-default-interrupt-process)
  (defun internal-default-interrupt-process (&optional process current-group)
    "Default function to interrupt process PROCESS.
It shall be the last element in list `interrupt-process-functions'.
See function `interrupt-process' for more details on usage."
    (let ((p (emacs-cc-process-1--process process)))
      (if p (if (fboundp 'emacs-process-send-control-signal)
                (progn (emacs-process-send-control-signal p 'INT current-group) process)
              (error "Process %s cannot be signaled" (process-name p)))
        (emacs-cc-process-1--signal-process-error process)))))

(unless (fboundp 'internal-default-process-filter)
  (defun internal-default-process-filter (proc text)
    "Function used as default process filter.
This inserts the process's output into its buffer, if there is one.
Otherwise it discards the output."
    (unless (and (fboundp 'processp) (processp proc))
      (signal 'wrong-type-argument (list 'processp proc)))
    (unless (stringp text) (signal 'wrong-type-argument (list 'stringp text)))
    (let ((buffer (process-buffer proc)))
      (when (buffer-live-p buffer)
        (with-current-buffer buffer
          (goto-char (point-max))
          (insert text))))))

(unless (fboundp 'internal-default-process-sentinel)
  (defun internal-default-process-sentinel (proc msg)
    "Function used as default sentinel for processes.
This inserts a status message into the process's buffer, if there is one."
    (unless (and (fboundp 'processp) (processp proc))
      (signal 'wrong-type-argument (list 'processp proc)))
    (unless (stringp msg) (signal 'wrong-type-argument (list 'stringp msg)))
    (let ((buffer (process-buffer proc)))
      (when (buffer-live-p buffer)
        (with-current-buffer buffer
          (let* ((inhibit-read-only t)
                 (opoint (point-marker))
                 (mark (and (fboundp 'process-mark) (process-mark proc))))
            (goto-char (or (and mark (marker-position mark)) (point-max)))
            (insert-before-markers "\nProcess " (process-name proc) " " msg)
            (when mark (set-marker mark (point)))
            (goto-char opoint)))))))

(unless (fboundp 'internal-default-signal-process)
  (defun internal-default-signal-process (process sigcode &optional remote)
    "Default function to send PROCESS the signal with code SIGCODE.
It shall be the last element in list `signal-process-functions'.
See function `signal-process' for more details on usage."
    (let ((p (emacs-cc-process-1--process process)))
      (cond (p (if (fboundp 'signal-process)
                   (signal-process p sigcode remote)
                 (error "Process cannot be signaled")))
            ;; The default hook quietly declines unknown process names.
            ((stringp process) nil)
            (t (emacs-cc-process-1--signal-process-error process))))))

(unless (fboundp 'interrupt-process)
  (defun interrupt-process (&optional process current-group)
    "Interrupt process PROCESS.
PROCESS may be a process, a buffer, or the name of a process or buffer.
No arg or nil means current buffer's process.  Second arg CURRENT-GROUP
non-nil means send signal to the current process-group of the process's
controlling terminal rather than to the process's own process group.
If CURRENT-GROUP is `lambda', and if the shell owns the terminal, don't
send the signal.

This function calls the functions of `interrupt-process-functions' in
the order of the list, until one of them returns non-nil."
    (let ((p (emacs-cc-process-1--process process)))
      (if p (if (fboundp 'emacs-process-send-control-signal)
                (progn (emacs-process-send-control-signal p 'INT current-group) process)
              (error "Process cannot be interrupted"))
        (emacs-cc-process-1--signal-process-error process)))))

(unless (fboundp 'stop-process)
  (defun stop-process (&optional process current-group)
    "Stop PROCESS without deleting its object or closing its output stream."
    (let ((p (emacs-cc-process-1--process process)))
      (if p (progn (emacs-process-send-control-signal p 'TSTP current-group) process)
        (emacs-cc-process-1--signal-process-error process)))))

(unless (fboundp 'list-system-processes)
  (defun list-system-processes ()
    "Return a list of numerical process IDs of all running processes.
If this functionality is unsupported, return nil."
    (condition-case nil
        (delq nil (mapcar #'process-id (process-list)))
      (error nil))))

(unless (fboundp 'make-serial-process)
  (defun make-serial-process (&rest args)
    "Create and return a serial port process.

Arguments are specified as keyword/argument pairs.  See the GNU Emacs
manual for the supported :port, :speed, :name, :buffer and other options."
    (let ((port (plist-get args :port)) (speed (plist-get args :speed)))
      (unless port (error "Missing :port argument"))
      (unless (plist-member args :speed) (error "Missing :speed argument"))
      (if (fboundp 'emacs-process-make-serial-process)
          (apply #'emacs-process-make-serial-process args)
        (signal 'file-missing (list "Opening serial port"
                                    "No such file or directory" port))
        speed))))

(unless (fboundp 'network-interface-info)
  (defun network-interface-info (ifname)
    "Return information about network interface named IFNAME."
    (unless (stringp ifname) (signal 'wrong-type-argument (list 'stringp ifname)))
    nil))

(unless (fboundp 'network-interface-list)
  (defun network-interface-list (&optional full family)
    "Return an alist of network interfaces and their addresses.
FULL requests address, broadcast and mask information; FAMILY selects
nil, `ipv4' or `ipv6'."
    (when (and family (not (memq family '(ipv4 ipv6))))
      (error "Invalid address family: %s" family))
    (ignore full)
    nil))

(defun network-lookup-address-info (name &optional family hint)
    "Look up Internet Protocol address info of NAME.
FAMILY is nil, `ipv4' or `ipv6'; HINT supports `numeric'."
    (unless (stringp name) (signal 'wrong-type-argument (list 'stringp name)))
    (when (and family (not (memq family '(ipv4 ipv6))))
      (error "Unsupported family"))
    (when (and hint (not (eq hint 'numeric)))
      (error "Unsupported hints value"))
    (when (eq hint 'numeric)
      (let ((address
             (if (eq family 'ipv6)
		 (condition-case nil
                     (let ((groups (nelisp--ipv6-parse name)))
                       (when (= (length groups) 8) (vconcat groups '(0))))
                   (error nil))
               (if (and (not (eq family 'ipv4)) (string-match-p ":" name))
                   (condition-case nil
                       (let ((groups (nelisp--ipv6-parse name)))
			 (when (= (length groups) 8) (vconcat groups '(0))))
                     (error nil))
		 (when (string-match-p "^[0-9.]+$" name)
                   (let* ((parts (split-string name "\\." nil))
                          (values (mapcar #'string-to-number parts))
                          (count (length values))
                          (valid t))
                     (dolist (part parts)
                       (unless (string-match-p "^[0-9]+$" part)
			 (setq valid nil)))
                     (when valid
                       (cond
			((= count 1)
			 (let ((n (car values)))
                           (when (<= n 4294967295)
                             (vector (logand (lsh n -24) 255)
                                     (logand (lsh n -16) 255)
                                     (logand (lsh n -8) 255) (logand n 255) 0))))
			((= count 2)
			 (let ((n (nth 1 values)))
                           (when (and (<= (car values) 255) (<= n 16777215))
                             (vector (car values) (logand (lsh n -16) 255)
                                     (logand (lsh n -8) 255) (logand n 255) 0))))
			((= count 3)
			 (let ((n (nth 2 values)))
                           (when (and (<= (nth 0 values) 255) (<= (nth 1 values) 255)
                                      (<= n 65535))
                             (vector (nth 0 values) (nth 1 values)
                                     (logand (lsh n -8) 255) (logand n 255) 0))))
			((= count 4)
			 (when (and (<= (nth 0 values) 255) (<= (nth 1 values) 255)
                                    (<= (nth 2 values) 255) (<= (nth 3 values) 255))
                           (vector (nth 0 values) (nth 1 values) (nth 2 values)
                                   (nth 3 values) 0)))))))))))
	    (when address (list address)))))

(defun process-datagram-address (process)
  "Get the current datagram address associated with PROCESS."
  (unless (and (fboundp 'processp) (processp process))
    (signal 'wrong-type-argument (list 'processp process)))
  nil)

(unless (fboundp 'process-query-on-exit-flag)
  (defun process-query-on-exit-flag (process)
    "Return the current value of query-on-exit flag for PROCESS."
    (unless (processp process)
      (signal 'wrong-type-argument (list 'processp process)))
    (let ((flag (process-get process :noquery)))
      (not flag))))

(provide 'emacs-cc-process-1)
