;;; par-net3-websocket.el --- the WebSocket upgrade by hand -*- lexical-binding: t; -*-

;; Loopback only, over ws and wss; fixtures/par-net3-https-server.py echoes.

(load (expand-file-name "fixtures/par-net3-client.el"
                        (file-name-directory load-file-name))
      nil t)

(defvar par-n3--in "")

(defun par-n3--open (tls)
  (let ((process
         (make-network-process
          :name "ws" :host "localhost"
          :service (cdr (assoc (if tls "https" "http") par-n3--ports))
          :coding 'binary :nowait t
          :tls-parameters
          (and tls (cons 'gnutls-x509pki
                         (gnutls-boot-parameters :type 'gnutls-x509pki
                                                 :hostname "localhost"))))))
    (setq par-n3--in "")
    (set-process-filter process
                        (lambda (_ text) (setq par-n3--in (concat par-n3--in text))))
    (set-process-sentinel process #'ignore)
    (let ((end (+ (float-time) 10)))
      (while (and (eq (process-status process) 'connect) (< (float-time) end))
        (accept-process-output nil 0.02)))
    process))

(defun par-n3--take (process count)
  "Return the next COUNT bytes from PROCESS, or signal."
  (let ((end (+ (float-time) 10)))
    (while (and (< (length par-n3--in) count) (< (float-time) end))
      (accept-process-output process 0.05)))
  (when (< (length par-n3--in) count)
    (error "Short: %d of %d" (length par-n3--in) count))
  (prog1 (substring par-n3--in 0 count)
    (setq par-n3--in (substring par-n3--in count))))

(defun par-n3--upgrade (process)
  (process-send-string
   process (concat "GET /ws HTTP/1.1\r\nHost: localhost\r\nUpgrade: websocket\r\n"
                   "Connection: Upgrade\r\nSec-WebSocket-Version: 13\r\n"
                   "Sec-WebSocket-Key: dGhlIHNhbXBsZSBub25jZQ==\r\n\r\n"))
  (let ((end (+ (float-time) 10)))
    (while (and (not (string-search "\r\n\r\n" par-n3--in)) (< (float-time) end))
      (accept-process-output process 0.05)))
  (let ((head (par-n3--take process (+ 4 (string-search "\r\n\r\n" par-n3--in)))))
    (list (car (split-string head "\r\n"))
          (and (string-search "Sec-WebSocket-Accept: s3pPLMBiTxaQ9kYGzzhZRbK+xOo="
                              head)
               t))))

(defun par-n3--send (process opcode payload)
  "Send PAYLOAD, a unibyte string, in one masked frame."
  (let* ((n (length payload))
         (mask (unibyte-string 17 34 51 68))
         (masked (copy-sequence payload)))
    (dotimes (i n)
      (aset masked i (logxor (aref masked i) (aref mask (% i 4)))))
    (process-send-string
     process
     (concat
      (cond ((< n 126) (unibyte-string (logior 128 opcode) (logior 128 n)))
            ((< n 65536) (unibyte-string (logior 128 opcode) (logior 128 126)
                                         (ash n -8) (logand n 255)))
            (t (apply #'unibyte-string (logior 128 opcode) (logior 128 127)
                      (mapcar (lambda (s) (logand (ash n (- s)) 255))
                              '(56 48 40 32 24 16 8 0)))))
      mask masked))))

(defun par-n3--frame (process)
  "Read one unmasked frame: (FIN OPCODE PAYLOAD)."
  (let* ((head (par-n3--take process 2))
         (n (logand (aref head 1) 127)))
    (when (>= n 126)
      (let ((bytes (par-n3--take process (if (= n 126) 2 8))))
        (setq n 0)
        (dotimes (i (length bytes))
          (setq n (+ (* n 256) (aref bytes i))))))
    (list (/= (logand (aref head 0) 128) 0) (logand (aref head 0) 15)
          (par-n3--take process n))))

(defun par-n3--short (frame)
  (let ((body (nth 2 frame)))
    (if (> (length body) 40)
        (list (car frame) (nth 1 frame) (length body) (secure-hash 'sha1 body))
      frame)))

(unwind-protect
    (progn
      (par-n3--start)
      (dolist (tls '(nil t))
        (let ((process nil))
          (par-n3--row (list 'upgrade tls)
            (setq process (par-n3--open tls))
            (list (process-status process) (par-n3--upgrade process)))
          (dolist (n '(0 5 125 126 65535 65536 300000))
            (par-n3--row (list 'echo tls n)
              (par-n3--send process 2 (make-string n ?w))
              (par-n3--short (par-n3--frame process))))
          (par-n3--row (list 'text tls)
            (par-n3--send process 1 (encode-coding-string "h\u00e9 \u65e5\u672c" 'utf-8))
            (decode-coding-string (nth 2 (par-n3--frame process)) 'utf-8))
          (par-n3--row (list 'ping tls)
            (par-n3--send process 9 "are you there")
            (par-n3--frame process))
          (par-n3--row (list 'fragments tls)
            (par-n3--send process 1 "fragments")
            (let (frames)
              (dotimes (_ 4) (push (par-n3--frame process) frames))
              (nreverse frames)))
          (par-n3--row (list 'many tls)
            (dotimes (i 200)
              (par-n3--send process 1 (format "message %d" i)))
            (let (last)
              (dotimes (_ 200) (setq last (par-n3--frame process)))
              last))
          (par-n3--row (list 'close tls)
            (par-n3--send process 8 (unibyte-string 3 232))
            (let ((reply (par-n3--frame process))
                  (end (+ (float-time) 10)))
              (while (and (eq (process-status process) 'open) (< (float-time) end))
                (accept-process-output process 0.05))
              (list reply (process-status process))))
          (delete-process process))))
  (par-n3--stop))

;;; par-net3-websocket.el ends here
