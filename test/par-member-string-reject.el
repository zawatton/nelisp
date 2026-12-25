;;; par-member-string-reject.el --- String candidates in member -*- lexical-binding: t; -*-

(let* ((match (propertize (copy-sequence "zzz") 'face 'bold))
       (keys (list "longer-key" "azZ" "zza" match 'trailing))
       (empty (list "longer-key" "" 'trailing))
       (unicode (list "abc" "èz" "éa" "éz" 'trailing))
       (binary (list (unibyte-string 128) (unibyte-string 129) 'trailing))
       (long (list "12345678A" "22345678A" "22345678B" 'trailing)))
  (prin1 (list (member "absent" keys)
               (eq (member "zzz" keys) (nthcdr 3 keys))
               (eq (member "" empty) (cdr empty))
               (eq (member "éz" unicode) (nthcdr 3 unicode))
               (eq (member (unibyte-string 129) binary) (cdr binary))
               (eq (member "22345678B" long) (nthcdr 2 long))))
  (terpri))

(let ((dotted (cons "other" 'tail))
      (cycle (list "a" "b" "c")))
  (setcdr (last cycle) cycle)
  (dolist (keys (list dotted cycle))
    (condition-case err
        (prin1 (member "zzz" keys))
      (error (prin1 (car err))))
    (terpri)))
