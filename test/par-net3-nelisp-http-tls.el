;;; par-net3-nelisp-http-tls.el --- nelisp-http over https -*- lexical-binding: t; -*-

;; Loopback only; the server is fixtures/par-net3-https-server.py.

(load (expand-file-name "fixtures/par-net3-client.el"
                        (file-name-directory load-file-name))
      nil t)
(let ((package-root
       (expand-file-name "../packages" (file-name-directory load-file-name))))
  (dolist (directory (directory-files package-root t))
    (let ((source (expand-file-name "src" directory)))
      (when (file-directory-p source) (add-to-list 'load-path source)))))
(require 'nelisp-http)
(dolist (name '("http_proxy" "https_proxy" "all_proxy" "no_proxy"))
  (setenv name nil)
  (setenv (upcase name) nil))
(setq url-proxy-services nil)

(unwind-protect
    (progn
      (par-n3--start)
      (let (done response error)
        (nelisp-http-request-async
         "GET" (par-n3--url "/hello") nil 20 nil
         (lambda (value err) (setq done t response value error err)))
        (par-n3--wait (lambda () done) 25)
        (prin1 (list (and done t) (and error t)
                     (plist-get response :status)
                     (plist-get response :body)))
        (terpri)))
  (par-n3--stop))

;;; par-net3-nelisp-http-tls.el ends here
