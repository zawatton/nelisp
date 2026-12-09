;;; nelisp-eln-handler-stage4-driver.el --- Exercise the stage 4 ELN ABI -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

(require 'nelisp-eln-handler-port)
(require 'nelisp-eln-native-roots)

(define-error 'nc4-signal "Stage 4 test signal")
(defvar nc4--handle nil)
(defvar nc4--body nil)
(defvar nc4--cleanup nil)
(defvar nc4--token nil)
(defvar nc4--data nil)
(defvar nc4--tag nil)
(defvar nc4--events nil)

(defun nc4--check (condition description)
  (unless condition (error "Stage 4: %s" description)))

(defun nc4--port (index convention implementation)
  (cons (nelisp-eln-callable-import-port-tag index)
        (append convention (list :implementation implementation))))

(defun nc4--port0 (index return implementation)
  (nc4--port index (list :convention 'fixed :arity 0 :arguments nil :return return)
             (lambda () (garbage-collect) (funcall implementation))))

(defun nc4--ports ()
  (let ((root-port (nelisp-eln-native-roots-port-spec))
        (push-port (nelisp-eln-handler-port-push-port-spec)))
    (list
     (cons (nelisp-eln-callable-import-port-tag 0)
           (plist-put push-port :implementation
                      (lambda (tag type)
                        (garbage-collect)
                        (nelisp-eln-handler-port-push tag type))))
     (nc4--port0 1 'lisp
                 (lambda ()
                   (let* ((frame (nelisp-eln-callable-import-current-frame))
                          (record (car (plist-get frame :native-handlers))))
                     (let ((suspended (plist-get record :roots)))
                       (nc4--check (and (equal (plist-get frame :safepoint-roots) [])
                                       (vectorp suspended) (= (length suspended) 2)
                                       (eq (aref suspended 1) nc4--token))
                                   "suspended roots survived a replacement map")))
                   (funcall nc4--body)))
     (cons (nelisp-eln-callable-import-port-tag 2)
           (plist-put root-port :implementation
                      (lambda (map-id address)
                        (nelisp-eln-native-roots-publish
                         (nelisp-eln-callable-import-current-frame) map-id address)
                        (garbage-collect))))
     (nc4--port0 3 'void (lambda ()
                           (nelisp-eln-runtime-services-helper-unwind-protect nc4--cleanup)))
     (nc4--port0 4 'void (lambda () (nelisp-eln-runtime-services-helper-unbind-n 1)))
     (nc4--port0 5 'void
                 (lambda ()
                   (let ((roots (plist-get (nelisp-eln-callable-import-current-frame)
                                           :safepoint-roots)))
                     (nc4--check (eq (aref roots 0) nc4--token) "restored continuation word")
                     (nc4--check (or (eq (aref roots 1) nc4--data)
                                     (eq (cdr-safe (aref roots 1)) nc4--data))
                                 "fetched exit value kept its identity"))
                   (push 'land nc4--events))))))

(defun nc4--call (type tag body cleanup)
  (let ((nc4--token (list "native spill"))
        (nc4--body body)
        (nc4--cleanup cleanup))
    (nelisp-eln-objects-call-with-artifact-symbols
     nil (lambda ()
           (nelisp-eln-callable-import--call-unary
            (nelisp-eln-system-loader-function-capability nc4--handle type)
            nil tag nil nil nil (nc4--ports) (list nc4--token)
            (list :handle nc4--handle) [[0 1] [] [2] [1 2]]))
     t)))

(defun nc4--signal ()
  (signal 'nc4-signal nc4--data))

(defun nc4--run (scenario)
  (let ((nc4--tag (list "dynamic catch tag"))
        (nc4--data (list (list "payload")))
        (nc4--events nil))
    (let ((cleanup (lambda () (garbage-collect) (push 'cleanup nc4--events))))
      (cond
       ((equal scenario "condition")
        (let ((value (nc4--call "nc4_condition" '(nc4-signal)
                                #'nc4--signal cleanup)))
          (nc4--check (and (eq (car value) 'nc4-signal) (eq (cdr value) nc4--data))
                      "condition-case value")))
       ((equal scenario "catch")
        (nc4--check
         (eq (nc4--call "nc4_catch" nc4--tag
                        (lambda ()
                          (let ((other (copy-sequence nc4--tag)))
                            (nc4--check (eq (catch other (throw other 'nearer)) 'nearer)
                                        "inner Lisp catcher"))
                          (throw nc4--tag nc4--data))
                        cleanup)
             nc4--data)
         "throw kept payload identity"))
       ((equal scenario "normal")
        (nc4--check (eq (nc4--call "nc4_condition" '(nc4-signal)
                                   (lambda () nc4--data) cleanup)
                        nc4--data)
                    "ordinary result"))
       ((equal scenario "replace")
        (nc4--check (eq (nc4--call "nc4_catch" nc4--tag
                                   (lambda () (throw nc4--tag 'discarded))
                                   (lambda ()
                                     (funcall cleanup)
                                     (throw nc4--tag nc4--data)))
                        nc4--data)
                    "cleanup throw replaced original exit"))
       ((equal scenario "nested")
        (let ((value
               (nc4--call "nc4_condition" '(nc4-signal)
                          (lambda ()
                            (nc4--call "nc4_condition" '(quit)
                                       (lambda ()
                                         (nc4--call "nc4_condition" '(quit)
                                                    (symbol-function 'nc4--bytecode-signal)
                                                    (lambda () (push 'inner nc4--events))))
                                       (lambda () (push 'middle nc4--events))))
                          cleanup)))
          (nc4--check (eq (cdr value) nc4--data) "signal crossed two native frames")))
       (t (error "Unknown scenario %s" scenario))))
    (nc4--check
     (equal (reverse nc4--events)
            (cond ((equal scenario "normal") '(cleanup))
                  ((equal scenario "nested") '(inner middle cleanup land))
                  (t '(cleanup land))))
     "cleanup and landing order")))

(defun nc4--registration ()
  (require 'emacs-parity-core-vars)
  (nelisp--initialize-eln-abi)
  (let ((nelisp-eln-metadata-expected-abi-hash nelisp--eln-abi-hash)
        (nelisp-eln-registration-isolated-namespace
         (nelisp-eln-registration-make-isolated-namespace))
        (register (symbol-function 'nelisp-eln-registration--register-callback))
        (seen nil))
    (unwind-protect
        (progn
          (fset 'nelisp-eln-registration--register-callback
                (lambda (descriptor ordinal)
                  (garbage-collect)
                  (let* ((owner nelisp-eln-registration--active-owner)
                         (metadata (aref owner 7))
                         (docs (plist-get metadata :function-docs))
                         (data (plist-get metadata :data-relocations))
                         (ephemeral (plist-get metadata :ephemeral-data-relocations)))
                    (garbage-collect)
                    (nc4--check
                     (and (vectorp docs)
                          (equal (aref docs 0) "Registration metadata under GC.")
                          (vectorp data) (vectorp ephemeral)
                          (eq docs (plist-get (aref owner 7) :function-docs))
                          (eq data (plist-get (aref owner 7) :data-relocations))
                          (eq ephemeral (plist-get (aref owner 7) :ephemeral-data-relocations)))
                     "unit-owned vectors during registration")
                    (setq seen t))
                  (funcall register descriptor ordinal)))
          (let ((result (nelisp-eln-registration-load (getenv "NC4_REGISTER"))))
            (garbage-collect)
            (nc4--check (and seen (plist-get result :success)
                             (= (funcall (plist-get result :callable)) 41))
                        "registered function after GC")))
      (fset 'nelisp-eln-registration--register-callback register))))

(defun nc4--main ()
  (setq user-emacs-directory (file-name-as-directory (getenv "NC4_USER_DIR"))
        native-comp-eln-load-path (list (getenv "NC4_ELN_DIR")))
  (let ((scenario (getenv "NC4_SCENARIO")))
    (if (equal scenario "registration")
        (nc4--registration)
      (load (getenv "NC4_BYTECODE") nil t t)
      (nc4--check (byte-code-function-p (symbol-function 'nc4--bytecode-signal))
                  "bytecode raiser was loaded")
      (let* ((path (getenv "NC4_PROBE"))
             (memory (nl-ffi-memory-allocate 48))
             (base (nelisp-eln-handler-substrate-live-block-count))
             (landings (nelisp-eln-handler-port-landing-count)))
        (setq nelisp-eln-registration--setjmp-declared-body-sha256s
              (split-string (getenv "NC4_BODY_HASHES") " " t))
        ;; This harness owns and built the entire no-CRT ELF.  Validate its
        ;; bytes and jump surface before using the normal system loader.
        (let ((nelisp-eln-system-loader-preopen-validator
               (lambda (bytes)
                 (nc4--check
                  (and (equal (secure-hash 'sha256 bytes) (getenv "NC4_ELF_HASH"))
                       (nelisp-eln-registration-setjmp-surface-admitted-p bytes))
                  "probe hash and _setjmp surface"))))
          (setq nc4--handle (nelisp-eln-system-loader-open path)))
        (unwind-protect
            (progn
              (nelisp-eln-handler-substrate-bind-chain nc4--handle)
              (nelisp-eln-handler-substrate-bind-setjmp nc4--handle)
              (let ((table (nl-ffi-memory-address memory)))
                (dotimes (i 6)
                  (ptr-write-u64 table (* 8 i)
                                 (nelisp-eln-callable-import-port-entry-address i)))
                (ptr-write-u64 (plist-get (nelisp-eln-system-loader-symbol-info
                                           nc4--handle "freloc_link_table") :address)
                               0 table))
              (let ((red (getenv "NC4_RED")))
                (cond
                 ((equal red "divert")
                  (fset 'nelisp-eln-handler-port-try-divert (lambda (_frame _failure) nil))
                  (condition-case nil
                      (nc4--run scenario)
                    (nc4-signal (princ "NC4-EXPECTED-RED divert\n") (kill-emacs 1))))
                 ((equal red "roots")
                  (fset 'nelisp-eln-native-roots-publish
                        (lambda (frame _id _address)
                          (nelisp-eln-callable-import-frame-put frame :safepoint-roots [])))
                  (condition-case e
                      (nc4--run scenario)
                    (error
                     (when (string-match-p "suspended roots" (error-message-string e))
                       (princ "NC4-EXPECTED-RED roots\n")
                       (kill-emacs 1))
                     (signal (car e) (cdr e)))))
                 (t (nc4--run scenario))))
              (nc4--check
               (and (= base (nelisp-eln-handler-substrate-live-block-count))
                    (= (nelisp-eln-handler-substrate-handlerlist)
                       (nelisp-eln-handler-substrate-sentinel-address))
                    (zerop (nelisp-eln-runtime-services-specpdl-depth))
                    (null nelisp-eln-callable-import--frames)
                    (= (- (nelisp-eln-handler-port-landing-count) landings)
                       (if (equal scenario "normal") 0 1)))
               "native state is quiescent"))
          (nelisp-eln-system-loader-close nc4--handle)
          (nl-ffi-memory-release memory))))
    (princ (concat "NC4-PASS " scenario "\n"))))

(when (equal (getenv "NC4_SCENARIO") "prepare")
  (require 'emacs-parity-core-vars)
  (nelisp--initialize-eln-abi)
  (with-temp-file (getenv "NC4_PROFILE")
    (prin1 (list :producer-version emacs-version
                 :target nelisp--eln-abi-target
                 :abi-hash nelisp--eln-abi-hash
                 :register-subr-slot (caar nelisp--eln-abi-imports))
           (current-buffer)))
  (nelisp--arena-dump-image-stream (getenv "NC4_IMAGE"))
  (princ "NC4-PREPARED\n"))
