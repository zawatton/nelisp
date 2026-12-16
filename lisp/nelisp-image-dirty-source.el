;;; nelisp-image-dirty-source.el --- Nonallocating image GC workers -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later
;; General native-compiler input; no C shim or reader builtin.
(require 'cl-lib)
(require 'nelisp-pagemap-uapi)

(defun nelisp-image-dirty-source--expand-uapi (form)
  "Expand shared UAPI macros while preserving the native defun/seq DSL."
  (cond ((atom form) form)
        ((eq (car form) 'quote) (copy-tree form))
        ((memq (car form) '(nelisp-pagemap-uapi-field
                           nelisp-pagemap-uapi-walk-valid-p
                           nelisp-pagemap-uapi-region-valid-p))
         (nelisp-image-dirty-source--expand-uapi (macroexpand-1 form)))
        (t (mapcar #'nelisp-image-dirty-source--expand-uapi form))))

;; PM is unmanaged, zeroed caller-owned storage, at least 128 bytes.
;; +0 base, +8 bytes, +16 pid, +24 tid, +32 uffd (-1 closed), +40 pagemap,
;; +48 ioctl work mapping, +56 raw dirty bits, +64 bitmap mapping bytes,
;; +72 all-dirty, +80 initialized, +88 last negative errno, +96 page count,
;; +104 kernel-reported page count, +112 active epoch, +120 scan calls.
;; PM and its mappings are never
;; Lisp roots, serialized image data, or independently finalized resources.
(defconst nelisp-image-dirty-source-provider
  (nelisp-image-dirty-source--expand-uapi
   `(seq
     (defun id_pm_release_fds (pm)
       (if (>= (ptr-read-u64 pm 32) 0)
           (syscall-direct 3 (ptr-read-u64 pm 32) 0 0 0 0 0) 0)
       (if (>= (ptr-read-u64 pm 40) 0)
           (syscall-direct 3 (ptr-read-u64 pm 40) 0 0 0 0 0) 0)
       (ptr-write-u64 pm 32 -1) (ptr-write-u64 pm 40 -1) 0)
     (defun id_pm_fail (pm err)
       (ptr-write-u64 pm 72 1) (ptr-write-u64 pm 88 err)
       (id_pm_release_fds pm) err)
     (defun id_pm_owner (pm)
       (if (= (ptr-read-u64 pm 80) 0) -9
         (if (/= (ptr-read-u64 pm 16) (syscall-direct 39 0 0 0 0 0 0))
             (seq (id_pm_fail pm -10)
                  (ptr-write-u64 pm 16 (syscall-direct 39 0 0 0 0 0 0))
                  (ptr-write-u64 pm 24 (syscall-direct 186 0 0 0 0 0 0)) 0)
           (if (/= (ptr-read-u64 pm 24) (syscall-direct 186 0 0 0 0 0 0))
               -18 0))))
     (defun id_pm_scan (pm initial)
       (let* ((arg (ptr-read-u64 pm 48)) (vec (+ arg 4096))
              (base (ptr-read-u64 pm 0)) (end (+ base (ptr-read-u64 pm 8)))
              (walk base) (bits (ptr-read-u64 pm 56))
              (rc 0) (i 0) (count 0) (next 0) (lo 0) (hi 0) (page 0))
         (while (< i 12)
           (ptr-write-u64 arg (* i 8) 0) (setq i (+ i 1)))
         (ptr-write-u64 arg (nelisp-pagemap-uapi-field size)
                        ,nelisp-pagemap-uapi-arg-bytes)
         (ptr-write-u64 arg (nelisp-pagemap-uapi-field flags) 3)
         (ptr-write-u64 arg (nelisp-pagemap-uapi-field end) end)
         (if (= initial 1) 0
           (seq (ptr-write-u64 arg (nelisp-pagemap-uapi-field vector) vec)
                (ptr-write-u64 arg (nelisp-pagemap-uapi-field vector-length)
                               ,nelisp-pagemap-uapi-region-capacity)
                (ptr-write-u64 arg (nelisp-pagemap-uapi-field category-mask) 2)
                (ptr-write-u64 arg (nelisp-pagemap-uapi-field return-mask) 2)))
         (while (and (= rc 0) (< walk end))
           (ptr-write-u64 arg (nelisp-pagemap-uapi-field start) walk)
           (ptr-write-u64 pm 120 (+ (ptr-read-u64 pm 120) 1))
           (setq count (syscall-direct 16 (ptr-read-u64 pm 40)
                                       ,nelisp-pagemap-uapi-scan arg 0 0 0))
           (setq next (ptr-read-u64 arg (nelisp-pagemap-uapi-field walk-end)))
           (if (< count 0) (setq rc count)
             (if (nelisp-pagemap-uapi-walk-valid-p walk next end count (= initial 1))
                 (seq
                  (setq i 0)
                  (while (and (= rc 0) (< i count))
                    (setq lo (ptr-read-u64 vec (* i 24)))
                    (setq hi (ptr-read-u64 vec (+ (* i 24) 8)))
                    (if (nelisp-pagemap-uapi-region-valid-p walk lo hi next)
                        (while (< lo hi)
                          (setq page (sar (- lo base) 12))
                          (ptr-write-u8 bits (sar page 3)
                                        (logior (ptr-read-u8 bits (sar page 3))
                                                (shl 1 (logand page 7))))
                          (ptr-write-u64 pm 104 (+ (ptr-read-u64 pm 104) 1))
                          (setq lo (+ lo 4096)))
                      (setq rc -22))
                    (setq i (+ i 1)))
                  (setq walk next))
               (setq rc -22))))
         (if (= rc 0) 0 (id_pm_fail pm rc))))
     (defun id_pm_begin (pm)
       (let ((rc (id_pm_owner pm)) (i 0))
         (if (/= rc 0) rc
           (if (= (ptr-read-u64 pm 112) 1) -16
             (seq (while (< i (ptr-read-u64 pm 64))
                    (ptr-write-u64 (ptr-read-u64 pm 56) i 0)
                    (setq i (+ i 8)))
                  (ptr-write-u64 pm 104 0) (ptr-write-u64 pm 112 1)
                  (ptr-read-u64 pm 72))))))
     (defun id_pm_end (pm)
       (let ((rc (id_pm_owner pm)))
         (if (/= rc 0) rc
           (if (= (ptr-read-u64 pm 112) 0) -22
             (seq (ptr-write-u64 pm 112 0)
                  (if (= (ptr-read-u64 pm 72) 1) 1 (id_pm_scan pm 0)))))))
     (defun id_pm_close (pm)
       (let ((rc (id_pm_owner pm)))
         (if (or (= rc -18) (= rc -9)) rc
           (seq (id_pm_release_fds pm)
                (if (> (ptr-read-u64 pm 48) 0)
                    (syscall-direct 11 (ptr-read-u64 pm 48)
                                    ,nelisp-pagemap-uapi-work-bytes 0 0 0 0) 0)
                (if (> (ptr-read-u64 pm 56) 0)
                    (syscall-direct 11 (ptr-read-u64 pm 56)
                                    (ptr-read-u64 pm 64) 0 0 0 0) 0)
                (ptr-write-u64 pm 48 0) (ptr-write-u64 pm 56 0)
                (ptr-write-u64 pm 80 0) (ptr-write-u64 pm 112 0) 0))))
     (defun id_pm_next (pm from)
       (let ((rc (id_pm_owner pm)) (page from))
         (if (/= rc 0) rc
           (if (< page 0) -22
             (seq
              (while (and (< page (ptr-read-u64 pm 96))
                          (= (ptr-read-u64 pm 72) 0)
                          (= (logand (ptr-read-u8 (ptr-read-u64 pm 56) (sar page 3))
                                     (shl 1 (logand page 7))) 0))
                (setq page (+ page 1)))
              (if (< page (ptr-read-u64 pm 96)) page -1))))))
     (defun id_pm_mark (pm start bytes)
       (let* ((rc (id_pm_owner pm)) (base (ptr-read-u64 pm 0))
              (end (+ start bytes)) (page (sar (- start base) 12))
              (limit (sar (+ (- end base) 4095) 12)))
         (if (/= rc 0) rc
           (if (or (< bytes 0) (< start base) (< end start)
                   (> end (+ base (ptr-read-u64 pm 8)))) -22
             (seq
              (if (= bytes 0) 0
                (while (< page limit)
                  (ptr-write-u8 (ptr-read-u64 pm 56) (sar page 3)
                                (logior (ptr-read-u8 (ptr-read-u64 pm 56) (sar page 3))
                                        (shl 1 (logand page 7))))
                  (setq page (+ page 1))))
              0)))))
     ;; Copy the completed epoch before clearing/restarting the work bitmap.
     ;; The caller must park every writer and supply independent unmanaged
     ;; snapshot storage; a negative answer requires full tracing.
     (defun id_pm_rotate (pm snapshot capacity)
       (let ((rc (id_pm_owner pm)) (i 0)
             (bytes (ptr-read-u64 pm 64))
             (base (ptr-read-u64 pm 0))
             (end (+ (ptr-read-u64 pm 0) (ptr-read-u64 pm 8))))
         (if (/= rc 0) rc
           (if (or (< snapshot 4096) (< capacity bytes)
                   (< (+ snapshot bytes) snapshot)
                   (and (< snapshot end) (> (+ snapshot bytes) base))
                   (and (< snapshot (+ pm 128)) (> (+ snapshot bytes) pm))
                   (and (< snapshot (+ (ptr-read-u64 pm 56) bytes))
                        (> (+ snapshot bytes) (ptr-read-u64 pm 56)))
                   (and (< snapshot (+ (ptr-read-u64 pm 48) ,nelisp-pagemap-uapi-work-bytes))
                        (> (+ snapshot bytes) (ptr-read-u64 pm 48)))) -22
             (seq
              (setq rc (id_pm_end pm))
              (if (< rc 0) rc
                (seq
                 (while (< i bytes)
                   (ptr-write-u64 snapshot i
                                  (if (= (ptr-read-u64 pm 72) 1) -1
                                    (ptr-read-u64 (ptr-read-u64 pm 56) i)))
                   (setq i (+ i 8)))
                 (id_pm_begin pm))))))))
     (defun id_pm_setup_buffers (pm)
       (let ((rc (syscall-direct 9 0 ,nelisp-pagemap-uapi-work-bytes 3 34 -1 0)))
         (if (< rc 0) rc
           (seq (ptr-write-u64 pm 48 rc)
                (setq rc (syscall-direct 9 0 (ptr-read-u64 pm 64) 3 34 -1 0))
                (if (< rc 0) rc
                  (seq (ptr-write-u64 pm 56 rc) 0))))))
     (defun id_pm_setup_fds (pm)
       (let ((arg (ptr-read-u64 pm 48))
             (rc (syscall-direct 323 #x80801 0 0 0 0 0)))
         (if (< rc 0) rc
           (seq
            (ptr-write-u64 pm 32 rc)
            (ptr-write-u64 arg 0 170)
            (ptr-write-u64 arg 8 ,nelisp-pagemap-uapi-features)
            (ptr-write-u64 arg 16 0)
            (setq rc (syscall-direct 16 (ptr-read-u64 pm 32)
                                    ,nelisp-pagemap-uapi-api arg 0 0 0))
            (if (< rc 0) rc
              (if (/= (logand (ptr-read-u64 arg 8) ,nelisp-pagemap-uapi-features)
                      ,nelisp-pagemap-uapi-features) -95
                (seq
                 (ptr-write-u64 arg 0 (ptr-read-u64 pm 0))
                 (ptr-write-u64 arg 8 (ptr-read-u64 pm 8))
                 (ptr-write-u64 arg 16 2) (ptr-write-u64 arg 24 0)
                 (setq rc (syscall-direct 16 (ptr-read-u64 pm 32)
                                         ,nelisp-pagemap-uapi-register arg 0 0 0))
                 (if (< rc 0) rc
                   (seq
                    ,@(let ((name (concat "/proc/self/pagemap" (make-string 6 0)))
                            (forms nil))
                        (dotimes (word 3)
                          (let ((value 0))
                            (dotimes (byte 8)
                              (setq value (logior value (ash (aref name (+ (* word 8) byte)) (* byte 8)))))
                            (push `(ptr-write-u64 arg ,(* word 8) ,value) forms)))
                        (nreverse forms))
                    (setq rc (syscall-direct 2 arg #x80000 0 0 0 0))
                    (if (< rc 0) rc
                      (seq (ptr-write-u64 pm 40 rc) (id_pm_scan pm 1))))))))))))
     (defun id_pm_open (pm base bytes)
       (if (or (< pm 4096) (/= (logand pm 7) 0)
               (< base 4096) (<= bytes 0) (/= (logand base 4095) 0)
               (/= (logand bytes 4095) 0) (< (+ base bytes) base)
               (and (< pm (+ base bytes)) (> (+ pm 128) base))
               (>= (+ base bytes) 140737488355328)) -22
         (if (/= (ptr-read-u64 pm 80) 0) -16
           (let ((rc 0))
             (ptr-write-u64 pm 0 base) (ptr-write-u64 pm 8 bytes)
             (ptr-write-u64 pm 16 (syscall-direct 39 0 0 0 0 0 0))
             (ptr-write-u64 pm 24 (syscall-direct 186 0 0 0 0 0 0))
             (ptr-write-u64 pm 32 -1) (ptr-write-u64 pm 40 -1)
             (ptr-write-u64 pm 48 0) (ptr-write-u64 pm 56 0)
             (ptr-write-u64 pm 64 (logand (+ (sar (+ (sar bytes 12) 7) 3) 4095) -4096))
             (ptr-write-u64 pm 72 1) (ptr-write-u64 pm 80 1)
             (ptr-write-u64 pm 88 0) (ptr-write-u64 pm 96 (sar bytes 12))
             (ptr-write-u64 pm 104 0) (ptr-write-u64 pm 112 0)
             (ptr-write-u64 pm 120 0)
             (setq rc (id_pm_setup_buffers pm))
             (if (= rc 0) (setq rc (id_pm_setup_fds pm)) 0)
             (if (< rc 0)
                 (seq (ptr-write-u64 pm 88 rc) (id_pm_close pm) rc)
               (seq (ptr-write-u64 pm 72 0) 0)))))))))

(provide 'nelisp-image-dirty-source)
;;; nelisp-image-dirty-source.el ends here
