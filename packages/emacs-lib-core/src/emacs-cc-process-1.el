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
    (if (eq system-type 'darwin)
        (condition-case nil
            (progn (require 'emacs-darwin-info)
                   (emacs-darwin-info-processes))
          (error nil))
      ;; sysdep.c list_system_processes: the numeric entries of /proc.
      (and (file-directory-p "/proc")
           (mapcar #'string-to-number
                   (directory-files "/proc" nil "\\`[0-9]+\\'"))))))

(unless (fboundp 'make-serial-process)
  (defun make-serial-process (&rest args)
    "Create and return a serial port process.

Arguments are specified as keyword/argument pairs.  See the GNU Emacs
manual for the supported :port, :speed, :name, :buffer and other options."
    (let ((port (plist-get args :port)) (speed (plist-get args :speed)))
      (when (= 1 (% (length args) 2)) (signal 'malformed-keyword-arg-list nil))
      (when args
        (unless port (error "No port specified"))
        (unless (plist-member args :speed) (error ":speed not specified")))
      (if (and args (fboundp 'emacs-process-make-serial-process))
          (apply #'emacs-process-make-serial-process args)
        (when args
          (signal 'file-missing (list "Opening serial port"
                                      "No such file or directory" port)))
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

(defun emacs-cc-process-1--inet-number (string)
  "STRING as one part of an inet_aton address (decimal, 0x hex or 0 octal)."
  (let ((case-fold-search nil))
    (cond ((string-match-p "\\`0[xX][0-9a-fA-F]+\\'" string)
           (string-to-number (substring string 2) 16))
          ((string-match-p "\\`0[0-7]*\\'" string) (string-to-number string 8))
          ((string-match-p "\\`[1-9][0-9]*\\'" string) (string-to-number string)))))

(defun emacs-cc-process-1--ipv4 (string)
  "The four bytes of the numeric IPv4 address STRING, or nil."
  (let ((parts (mapcar #'emacs-cc-process-1--inet-number
                       (split-string string "\\."))))
    (when (and (<= (length parts) 4) (not (memq nil parts)))
      (let* ((head (butlast parts))
             (last (car (last parts)))
             (rest (- 4 (length head))))
        (unless (or (< (ash 1 (* 8 rest)) (1+ last))
                    (delq nil (mapcar (lambda (n) (and (> n 255) n)) head)))
          (let (tail)
            (dotimes (_ rest)
              (push (logand last 255) tail)
              (setq last (ash last -8)))
            (append head tail)))))))

(defun emacs-cc-process-1--ipv6-groups (string)
  "The 16-bit groups of STRING, part of an IPv6 address, or `bad'."
  (if (equal string "") nil
    (let ((groups nil) (bad nil) (parts (split-string string ":")))
      (while parts
        (let ((part (pop parts)))
          (cond ((string-match-p "\\`[0-9a-fA-F]\\{1,4\\}\\'" part)
                 (push (string-to-number part 16) groups))
                ;; A dotted IPv4 address ends the text.
                ((and (null parts)
                      (string-match-p "\\`\\([0-9]+\\.\\)\\{3\\}[0-9]+\\'" part)
                      (emacs-cc-process-1--ipv4 part))
                 (let ((b (emacs-cc-process-1--ipv4 part)))
                   (push (+ (* 256 (nth 0 b)) (nth 1 b)) groups)
                   (push (+ (* 256 (nth 2 b)) (nth 3 b)) groups)))
                (t (setq bad t)))))
      (if bad 'bad (nreverse groups)))))

(defun emacs-cc-process-1--ipv6 (string)
  "The eight groups of the numeric IPv6 address STRING, or nil."
  (let* ((gap (string-search "::" string))
         (left (emacs-cc-process-1--ipv6-groups
                (if gap (substring string 0 gap) string)))
         (right (and gap (emacs-cc-process-1--ipv6-groups
                          (substring string (+ gap 2))))))
    (unless (or (eq left 'bad) (eq right 'bad))
      (let ((fill (- 8 (length left) (length right))))
        (if gap
            (and (> fill 0) (append left (make-list fill 0) right))
          (and (= fill 0) left))))))

(unless (fboundp 'network-lookup-address-info)
  (defun network-lookup-address-info (name &optional family hint)
    "Look up Internet Protocol address info of NAME.
FAMILY is nil, `ipv4' or `ipv6'; HINT supports `numeric'.  Only numeric
addresses are looked up: there is no resolver."
    (unless (stringp name) (signal 'wrong-type-argument (list 'stringp name)))
    (when (and family (not (memq family '(ipv4 ipv6))))
      (error "Unsupported family"))
    (when (and hint (not (eq hint 'numeric)))
      (error "Unsupported hints value"))
    (let ((v4 (and (not (string-search ":" name)) (emacs-cc-process-1--ipv4 name)))
          (v6 (and (string-search ":" name) (emacs-cc-process-1--ipv6 name))))
      ;; getaddrinfo answers an IPv4-mapped address for AF_INET too.
      (when (and v6 (eq family 'ipv4)
                 (equal (butlast v6 2) '(0 0 0 0 0 65535)))
        (setq v4 (list (ash (nth 6 v6) -8) (logand (nth 6 v6) 255)
                       (ash (nth 7 v6) -8) (logand (nth 7 v6) 255))))
      (cond ((and v4 (not (eq family 'ipv6))) (list (vconcat v4 [0])))
            ((and v6 (not (eq family 'ipv4))) (list (vconcat v6 [0])))))))

(unless (fboundp 'process-datagram-address)
  (defun process-datagram-address (process)
    "Get the current datagram address associated with PROCESS.
Only a datagram connection has one; the network adapter answers for those."
    (unless (and (fboundp 'processp) (processp process))
      (signal 'wrong-type-argument (list 'processp process)))
    nil))

(unless (fboundp 'process-query-on-exit-flag)
  (defun process-query-on-exit-flag (process)
    "Return the current value of query-on-exit flag for PROCESS."
    (unless (processp process)
      (signal 'wrong-type-argument (list 'processp process)))
    (let ((flag (process-get process :noquery)))
      (not flag))))

(provide 'emacs-cc-process-1)
