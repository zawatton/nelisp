;;; nelisp-eln-native-roots.el --- Traced roots for ELN safepoints -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

(require 'nelisp-eln-callable-import)

(defun nelisp-eln-native-roots-publish (frame map-id address)
  "Publish FRAME's live words for MAP-ID from its native spill area ADDRESS.
The emitter packs the mapped slots in order into a contiguous area.  The
sealed map fixes the length and admission must verify the area lies within
the caller's frame.  Decode via existing argument, constant and result
leases so the resulting Lisp vector contains the original objects."
  (let* ((maps (plist-get frame :root-maps))
         (slots (and (vectorp maps) (natnump map-id) (< map-id (length maps))
                     (aref maps map-id)))
         (sp (plist-get frame :entry-sp)))
    (unless (and (vectorp slots)
                 (or (zerop (length slots))
                     (and (integerp address) (integerp sp)
                          (= 0 (logand address 7)) (> address sp)
                          (<= (+ address (* 8 (length slots))) (+ sp 4096)))))
      (signal 'nelisp-eln-callable-import-error (list 'invalid-safepoint map-id)))
    (let ((roots (make-vector (length slots) nil)))
      (dotimes (i (length roots))
        (aset roots i (nelisp-eln-callable-import-decode-word
                       frame (nelisp-eln-abi-read-word address (* i 8)))))
      ;; The old vector stays live until the successor map is fully populated.
      (nelisp-eln-callable-import-frame-put frame :safepoint-roots roots)
      roots)))

(defun nelisp-eln-native-roots-port-spec ()
  "Return the private root publication port for an admitted NeLisp body."
  (list :convention 'fixed :arity 2 :arguments '(raw raw) :return 'void
        :implementation (lambda (map-id address)
                          (nelisp-eln-native-roots-publish
                           (nelisp-eln-callable-import-current-frame)
                           map-id address))))

(provide 'nelisp-eln-native-roots)
;;; nelisp-eln-native-roots.el ends here
