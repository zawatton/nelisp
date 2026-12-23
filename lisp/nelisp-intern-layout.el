;;; nelisp-intern-layout.el --- Standalone intern region layout -*- lexical-binding: t; -*-

(defconst nelisp-intern--layout
  (let* ((slot-bits 20)
         (slots (ash 1 slot-bits))
         (slot-shift 4)
         (table-bytes (ash slots slot-shift))
         (name-limit (ash 1 26))
         (page 4096)
         (walk-cache (+ name-limit slots))
         (command-cache (+ walk-cache (* slots 4) page))
         (control-base 832)
         (arena-origin #x10000000))
    (list :slots slots :mask (1- slots) :slot-bits slot-bits
          :slot-shift slot-shift :slot-bytes (ash 1 slot-shift)
          :table-bytes table-bytes :first-name (+ table-bytes 8)
          :name-cache (- name-limit page) :occupancy name-limit
          :walk-cache walk-cache :command-cache command-cache
          :intern-bytes (+ command-cache (* slots 8) page)
          :scratch (ash name-limit -1)
          :control-base control-base :control-cursor (+ control-base 8)
          :base-address (+ arena-origin control-base)
          :cursor-address (+ arena-origin control-base 8))))

(defun nelisp-intern-layout (field)
  "Return intern region FIELD for embedding in standalone AOT forms."
  (or (plist-get nelisp-intern--layout field)
      (error "Unknown intern layout field %S" field)))

(provide 'nelisp-intern-layout)
;;; nelisp-intern-layout.el ends here
