;;; nelisp-eln-limple-handlers.el --- Handler frames in the rooted ELN ABI -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

(require 'nelisp-eln-limple-code)
(require 'nelisp-native-jump-x86_64)

(defvar nelisp-eln-limple-handlers--sites)
(defvar nelisp-eln-limple-handlers--stack)
(defvar nelisp-eln-limple-handlers--landing)
(defvar nelisp-eln-limple-handlers--setjmp)
(defvar nelisp-eln-limple-handlers--longjmp)
(defvar nelisp-eln-limple-handlers--resolve)
(defvar nelisp-eln-limple-handlers--exit)

(cl-defstruct (nelisp-eln-limple-handlers--site
               (:constructor nelisp-eln-limple-handlers--make-site))
  kind tag node saves offset matcher)

(defun nelisp-eln-limple-handlers--pushes (plan)
  (let (pushes)
    (dolist (block (plist-get plan :blocks))
      (dolist (instruction (cdr block))
        (when (memq (car instruction) '(handler-push handler-cleanup))
          (push instruction pushes))))
    (nreverse pushes)))

(defun nelisp-eln-limple-handlers-catcher-p (plan)
  (cl-some (lambda (push) (eq (nth 1 push) 'catcher))
           (nelisp-eln-limple-handlers--pushes plan)))

(defun nelisp-eln-limple-handlers--slots (pushes)
  (+ 3 (apply #'+ (mapcar (lambda (push) (+ 2 (length (nth 6 push)))) pushes))))

(defun nelisp-eln-limple-handlers-layout (plan)
  "Reserve the traced exit and continuation slots for PLAN's handler sites."
  (let ((pushes (nelisp-eln-limple-handlers--pushes plan)))
    (when pushes
      (let ((start (plist-get plan :call))
            (extra (nelisp-eln-limple-handlers--slots pushes)))
        (when (or (> (length pushes) 64) (>= (+ (plist-get plan :count) extra) 256))
          (signal 'native-ice (list "Native handler frame exceeds root capacity"
                                   (plist-get plan :export))))
        (setq plan (plist-put plan :handler-start start))
        (dolist (key '(:call :result :count))
          (setq plan (plist-put plan key (+ extra (plist-get plan key))))))
      ;; The quiet check enters the same checked exit path when due.
      (dolist (block (plist-get plan :blocks))
        (dolist (instruction (cdr block))
          (when (eq (car instruction) 'poll)
            (setcar instruction 'poll-quiet)))))
    plan))

(defun nelisp-eln-limple-handlers--validate-push (plan instruction slot edge)
  (pcase instruction
    (`(handler-push ,kind ,tag ,matcher ,landing ,guarded ,saves)
     (and (plist-get plan :handler-start)
          (memq kind '(condition-case catcher))
          (funcall slot tag) (funcall edge landing) (funcall edge guarded)
          (not (eq landing guarded))
          (if (eq kind 'catcher)
              (null matcher)
            (and (funcall slot matcher)
                 (equal (cdr (assq matcher (plist-get plan :relocations))) '(handler-match))
                 (>= (- (plist-get plan :result) (plist-get plan :call)) 4)))
          (proper-list-p saves)
          (cl-every (lambda (save)
                      (and (funcall slot save)
                           (< (plist-get plan :arity) save)
                           (not (assq save (plist-get plan :relocations)))))
                    saves)
          (= (length saves) (length (delete-dups (copy-sequence saves))))))
    (_ nil)))

(defun nelisp-eln-limple-handlers--validate-pop (plan instruction slot _edge)
  (and (plist-get plan :handler-start)
       (pcase instruction
         ('(handler-pop) t)
         (`(handler-fetch ,destination)
          (and (funcall slot destination)
               (not (assq destination (plist-get plan :relocations)))))
         (_ nil))))

(defun nelisp-eln-limple-handlers--sites (plan pushes)
  (let ((slot (+ (plist-get plan :handler-start) 3))
        (offset 16)
        (sites (make-hash-table :test 'eq)))
    (dolist (push pushes)
      (let ((tag slot) (node (1+ slot)) saves)
        (setq slot (+ slot 2))
        (dolist (source (nth 6 push))
          (push (cons source slot) saves)
          (setq slot (1+ slot)))
        (puthash push (nelisp-eln-limple-handlers--make-site
                       :kind (cond
                              ((eq (car push) 'handler-push) (nth 1 push))
                              ((and (= (length (nth 2 push)) 3)
                                    (equal (cdr (assq (car (nth 2 push))
                                                      (plist-get plan :relocations)))
                                           '(literal . specbind)))
                               'binding)
                              (t 'cleanup))
                       :tag tag :node node :saves (nreverse saves)
                       :offset offset :matcher (nth 3 push))
                 sites))
      (setq offset (+ offset nelisp-native-jump-x86_64-buffer-size)))
    sites))

(defun nelisp-eln-limple-handlers--edges (instruction)
  (pcase instruction
    (`(jump ,target) (list target))
    (`(,(or 'branch-nil 'branch-nargs) ,_ ,yes ,no) (list yes no))
    (`(branch-eq ,_ ,_ ,_ ,yes ,no) (list yes no))))

(defun nelisp-eln-limple-handlers--walk (plan sites walk)
  ;; Verify one exact stack at each reachable block. Only a push can enter
  ;; a landing, and its first instruction consumes the selected handler.
  (let ((todo (list (list 'entry nil nil)))
        (seen (make-hash-table :test 'eq))
        (blocks (plist-get plan :blocks)))
    (while todo
      (pcase-let* ((`(,label ,stack ,landing) (pop todo))
                   (state (list stack landing))
                   (previous (gethash label seen)))
        (when (and previous (not (equal previous state)))
          (error "ELN LIMPLE: inconsistent handler stack at %s" label))
        (unless previous
          (puthash label state seen)
          (let ((insns (cdr (assq label blocks))))
            (when (and landing (not (memq (caar insns) '(handler-pop handler-fetch))))
              (error "ELN LIMPLE: landing does not consume its handler"))
            (dolist (instruction insns)
              (funcall walk label instruction stack landing)
              (pcase (car instruction)
                ('handler-push
                 (let ((next (cons (gethash instruction sites) stack)))
                   (push (list (nth 4 instruction) next t) todo)
                   (push (list (nth 5 instruction) next nil) todo)))
                ('handler-cleanup (push (gethash instruction sites) stack))
                ('handler-unbind
                 (dotimes (_ (cadr instruction))
                   (unless (and stack (memq (nelisp-eln-limple-handlers--site-kind (car stack))
                                            '(cleanup binding)))
                     (error "ELN LIMPLE: unbind crosses a handler or leaves its activation"))
                   (pop stack)))
                ((or 'handler-pop 'handler-fetch)
                 (unless (and stack
                              (memq (nelisp-eln-limple-handlers--site-kind (car stack))
                                    '(catcher condition-case))
                              (or landing (eq (car instruction) 'handler-pop)))
                   (error "ELN LIMPLE: unmatched handler pop/fetch"))
                 (setq stack (cdr stack) landing nil))
                (_ (dolist (edge (nelisp-eln-limple-handlers--edges instruction))
                     (push (list edge stack nil) todo)))))))))
    ;; No unverified bytes or entry into a disconnected handler block.
    (unless (= (hash-table-count seen) (length blocks))
      (error "ELN LIMPLE: unreachable block in handler function"))))

(defun nelisp-eln-limple-handlers--address (buffer register slot)
  (nelisp-asm-x86_64-mov-reg-reg buffer register 'rbx)
  (nelisp-asm-x86_64-add-imm32 buffer register (* slot 32)))

(defun nelisp-eln-limple-handlers--jump-address (buffer site)
  (nelisp-asm-x86_64-mov-reg-reg buffer 'rdi 'rsp)
  (nelisp-asm-x86_64-add-imm32 buffer 'rdi (nelisp-eln-limple-handlers--site-offset site)))

(defun nelisp-eln-limple-handlers--catch-p (site)
  (eq (nelisp-eln-limple-handlers--site-kind site) 'catcher))

(defun nelisp-eln-limple-handlers--spill (buffer site)
  (dolist (save (nelisp-eln-limple-handlers--site-saves site))
    (nelisp-eln-limple-code--move buffer (cdr save) (car save))))

(defun nelisp-eln-limple-handlers--push (buffer _plan instruction _exit _fault)
  (let ((site (gethash instruction nelisp-eln-limple-handlers--sites)))
    (nelisp-eln-limple-code--move buffer (nelisp-eln-limple-handlers--site-tag site)
                                 (nth 2 instruction))
    (nelisp-eln-limple-handlers--spill buffer site)
    (when (nelisp-eln-limple-handlers--catch-p site)
      (nelisp-asm-x86_64-mov-reg-reg buffer 'rdi 'r12)
      (nelisp-eln-limple-handlers--address buffer 'rsi (nelisp-eln-limple-handlers--site-tag site))
      (nelisp-eln-limple-handlers--address buffer 'rdx (nelisp-eln-limple-handlers--site-node site))
      (nelisp-eln-limple-code--import buffer 9))
    (nelisp-eln-limple-handlers--jump-address buffer site)
    (nelisp-asm-x86_64-call-rel32 buffer nelisp-eln-limple-handlers--setjmp)
    (nelisp-asm-x86_64-emit-bytes buffer (unibyte-string #x85 #xc0))
    (nelisp-asm-x86_64-jnz-rel32 buffer (nth 4 instruction))
    (nelisp-asm-x86_64-jmp-rel32 buffer (nth 5 instruction))))

(defun nelisp-eln-limple-handlers--unlink (buffer site)
  (when (nelisp-eln-limple-handlers--catch-p site)
    (nelisp-asm-x86_64-mov-reg-reg buffer 'rdi 'r12)
    (nelisp-eln-limple-handlers--address buffer 'rsi (nelisp-eln-limple-handlers--site-node site))
    (nelisp-eln-limple-code--import buffer 10)
    (nelisp-asm-x86_64-xor-reg-reg buffer 'rax 'rax)
    (nelisp-eln-limple-code--slot-rax buffer (nelisp-eln-limple-handlers--site-node site) 0 t)))

(defun nelisp-eln-limple-handlers--clear (buffer site)
  ;; A zero tag is nil. The collector ignores all the remaining words.
  (nelisp-asm-x86_64-xor-reg-reg buffer 'rax 'rax)
  (nelisp-eln-limple-code--slot-rax buffer (nelisp-eln-limple-handlers--site-tag site) 0 t)
  (dolist (save (nelisp-eln-limple-handlers--site-saves site))
    (nelisp-eln-limple-code--slot-rax buffer (cdr save) 0 t)))

(defun nelisp-eln-limple-handlers--pop (buffer plan instruction _exit _fault)
  (let ((site (car nelisp-eln-limple-handlers--stack)))
    (if nelisp-eln-limple-handlers--landing
        (when (eq (car instruction) 'handler-fetch)
          (nelisp-eln-limple-code--move buffer (cadr instruction) (plist-get plan :result)))
      (nelisp-eln-limple-handlers--unlink buffer site)
      (nelisp-eln-limple-handlers--clear buffer site))))

(defun nelisp-eln-limple-handlers--resume (buffer site)
  ;; Locals have permanent traced homes. A guarded setq can change a
  ;; local that is read at the landing. Spill its current value before
  ;; retiring the handler and reloading the continuation.
  (nelisp-eln-limple-handlers--spill buffer site)
  (nelisp-eln-limple-handlers--unlink buffer site)
  (dolist (save (nelisp-eln-limple-handlers--site-saves site))
    (nelisp-eln-limple-code--move buffer (car save) (cdr save)))
  (nelisp-eln-limple-handlers--clear buffer site)
  (nelisp-eln-limple-handlers--jump-address buffer site)
  (nelisp-asm-x86_64-mov-imm32 buffer 'rsi 1)
  ;; All evaluator and VM calls have finished. The saved continuation
  ;; belongs to this exact machine frame, even across a fork.
  (nelisp-asm-x86_64-call-rel32 buffer nelisp-eln-limple-handlers--longjmp))

(defun nelisp-eln-limple-handlers--dispatch (buffer plan site outer exit)
  (let* ((result (plist-get plan :result))
         (pending (plist-get plan :handler-start))
         (nonlocal (+ 1025 result))
         (mismatch (make-symbol "unmatched-handler"))
         (normal (make-symbol "non-exit-status"))
         (replacement (make-symbol "handler-match-exited"))
         (catcher (nelisp-eln-limple-handlers--catch-p site)))
    (nelisp-asm-x86_64-cmp-imm32 buffer 'rax nonlocal)
    (nelisp-asm-x86_64-jnz-rel32 buffer normal)
    (nelisp-eln-limple-code--slot-rax buffer (+ result 1) 1 nil)
    (nelisp-asm-x86_64-cmp-imm32 buffer 'rax (if catcher 2 1))
    (nelisp-asm-x86_64-jnz-rel32 buffer mismatch)
    (if catcher
        (progn
          (nelisp-eln-limple-handlers--address buffer 'rdi (nelisp-eln-limple-handlers--site-tag site))
          (nelisp-eln-limple-handlers--address buffer 'rsi (+ result 2))
          (nelisp-eln-limple-code--import buffer 11)
          (nelisp-asm-x86_64-cmp-imm32 buffer 'rax 0)
          (nelisp-asm-x86_64-jz-rel32 buffer mismatch)
          (nelisp-eln-limple-code--move buffer result (+ result 3)))
      (dotimes (i 3) (nelisp-eln-limple-code--move buffer (+ pending i) (+ result 1 i)))
      (nelisp-eln-limple-code--invoke
       buffer plan nil (nelisp-eln-limple-handlers--site-matcher site)
       (list (nelisp-eln-limple-handlers--site-tag site) (+ pending 1) (+ pending 2))
       replacement)
      (let ((matched (make-symbol "matched-condition")))
        (nelisp-eln-limple-code--slot-rax buffer result 0 nil)
        (nelisp-asm-x86_64-cmp-imm32 buffer 'rax 0)
        (nelisp-asm-x86_64-jnz-rel32 buffer matched)
        (dotimes (i 3) (nelisp-eln-limple-code--move buffer (+ result 1 i) (+ pending i)))
        (nelisp-asm-x86_64-jmp-rel32 buffer mismatch)
        (nelisp-asm-x86_64-define-label buffer matched)))
    (nelisp-eln-limple-handlers--resume buffer site)
    (nelisp-asm-x86_64-define-label buffer mismatch)
    (nelisp-asm-x86_64-mov-imm32 buffer 'rax nonlocal)
    (nelisp-asm-x86_64-define-label buffer replacement)
    (nelisp-asm-x86_64-define-label buffer normal)
    (nelisp-asm-x86_64-mov-mem-rsp-disp-reg buffer 8 'rax)
    (nelisp-eln-limple-handlers--unlink buffer site)
    (nelisp-eln-limple-handlers--clear buffer site)
    (nelisp-asm-x86_64-mov-reg-mem-rsp-disp buffer 'rax 8)
    (nelisp-asm-x86_64-jmp-rel32 buffer (or outer exit))))

(defun nelisp-eln-limple-handlers--validate-cleanup (plan instruction slot _edge)
  (cl-labels ((destination (dst nil-slot)
                (if dst
                    (and (funcall slot dst)
                         (not (assq dst (plist-get plan :relocations)))
                         (funcall slot nil-slot))
                  (null nil-slot))))
    (and (plist-get plan :handler-start)
         (pcase instruction
           (`(handler-cleanup ,helper ,args ,dst ,nil-slot)
            (and (funcall slot helper)
                 (equal '(handler-cleanup) (cdr (assq helper (plist-get plan :relocations))))
                 (proper-list-p args) (<= 1 (length args) 3)
                 (< (length args) (- (plist-get plan :result) (plist-get plan :call)))
                 (cl-every slot args)
                 (destination dst nil-slot)))
           (`(handler-unbind ,n ,dst ,nil-slot)
            (and (natnump n) (<= n 64) (destination dst nil-slot)))))))

(defun nelisp-eln-limple-handlers--binding (buffer plan site name value)
  (nelisp-asm-x86_64-mov-reg-reg buffer 'rdi 'r12)
  (nelisp-asm-x86_64-mov-reg-reg buffer 'rsi 'rbx)
  (nelisp-asm-x86_64-mov-imm32 buffer 'rdx (nelisp-eln-limple-handlers--site-tag site))
  (nelisp-asm-x86_64-mov-imm32 buffer 'rcx name)
  (nelisp-asm-x86_64-mov-imm32 buffer 'r8 value)
  (nelisp-asm-x86_64-mov-imm32 buffer 'r9 (plist-get plan :result))
  (nelisp-eln-limple-code--import buffer 12))

(defun nelisp-eln-limple-handlers--cleanup-push (buffer plan instruction exit _fault)
  (let* ((site (gethash instruction nelisp-eln-limple-handlers--sites))
         (binding (eq (nelisp-eln-limple-handlers--site-kind site) 'binding))
         (slow (make-symbol "legacy-binding"))
         (done (make-symbol "binding-installed")))
    (when binding
      (nelisp-asm-x86_64-mov-reg-mem-disp8 buffer 'rax 'r15 96)
      (nelisp-asm-x86_64-cmp-imm32 buffer 'rax 0)
      (nelisp-asm-x86_64-jz-rel32 buffer slow)
      (nelisp-eln-limple-handlers--binding
       buffer plan site (nth 1 (nth 2 instruction)) (nth 2 (nth 2 instruction)))
      (nelisp-asm-x86_64-cmp-imm32 buffer 'rax 3)
      (nelisp-asm-x86_64-jz-rel32 buffer slow)
      (nelisp-asm-x86_64-cmp-imm32 buffer 'rax 0)
      (nelisp-asm-x86_64-jnz-rel32 buffer exit)
      (nelisp-asm-x86_64-jmp-rel32 buffer done)
      (nelisp-asm-x86_64-define-label buffer slow))
    (nelisp-eln-limple-code--invoke buffer plan (nelisp-eln-limple-handlers--site-tag site)
                                   (nth 1 instruction) (nth 2 instruction) exit)
    (when binding (nelisp-asm-x86_64-define-label buffer done))
    (when (nth 3 instruction)
      (nelisp-eln-limple-code--move buffer (nth 3 instruction) (nth 4 instruction)))))

(defun nelisp-eln-limple-handlers--run-cleanup (buffer plan site exit)
  (let* ((tag (nelisp-eln-limple-handlers--site-tag site))
         (binding (eq (nelisp-eln-limple-handlers--site-kind site) 'binding))
         (slow (make-symbol "legacy-unbind"))
         (clear (make-symbol "clear-cleanup-slot"))
         (failed (make-symbol "cleanup-exited"))
         (done (make-symbol "cleanup-returned")))
    (when binding
      ;; The direct entry leaves a depth token. The legacy path leaves a closure.
      (nelisp-eln-limple-code--slot-rax buffer tag 0 nil)
      (nelisp-asm-x86_64-cmp-imm32 buffer 'rax 2)
      (nelisp-asm-x86_64-jnz-rel32 buffer slow)
      (nelisp-eln-limple-handlers--binding buffer plan site 0 0)
      (nelisp-asm-x86_64-cmp-imm32 buffer 'rax 0)
      (nelisp-asm-x86_64-jnz-rel32 buffer failed)
      (nelisp-asm-x86_64-jmp-rel32 buffer clear)
      (nelisp-asm-x86_64-define-label buffer slow))
    (nelisp-eln-limple-code--invoke buffer plan nil tag nil failed)
    (when binding (nelisp-asm-x86_64-define-label buffer clear))
    (nelisp-eln-limple-handlers--clear buffer site)
    (nelisp-asm-x86_64-jmp-rel32 buffer done)
    (nelisp-asm-x86_64-define-label buffer failed)
    (nelisp-asm-x86_64-mov-reg-reg buffer 'rdx 'rax)
    (nelisp-eln-limple-handlers--clear buffer site)
    (nelisp-asm-x86_64-mov-reg-reg buffer 'rax 'rdx)
    (nelisp-asm-x86_64-jmp-rel32 buffer exit)
    (nelisp-asm-x86_64-define-label buffer done)))

(defun nelisp-eln-limple-handlers--unbind (buffer plan instruction _exit _fault)
  (let ((stack nelisp-eln-limple-handlers--stack))
    (dotimes (_ (nth 1 instruction))
      (let ((site (pop stack)))
        (nelisp-eln-limple-handlers--run-cleanup
         buffer plan site (or (car (funcall nelisp-eln-limple-handlers--resolve stack))
                              nelisp-eln-limple-handlers--exit))))
    (when (nth 2 instruction)
      (nelisp-eln-limple-code--move buffer (nth 2 instruction) (nth 3 instruction)))))

(defun nelisp-eln-limple-handlers--dispatch-cleanup (buffer plan site exit)
  (let ((result (plist-get plan :result))
        (pending (plist-get plan :handler-start)))
    (nelisp-asm-x86_64-mov-mem-rsp-disp-reg buffer 8 'rax)
    (dotimes (i 3) (nelisp-eln-limple-code--move buffer (+ pending i) (+ result 1 i)))
    (nelisp-eln-limple-handlers--run-cleanup buffer plan site exit)
    (dotimes (i 3) (nelisp-eln-limple-code--move buffer (+ result 1 i) (+ pending i)))
    (nelisp-asm-x86_64-mov-reg-mem-rsp-disp buffer 'rax 8)
    (nelisp-asm-x86_64-jmp-rel32 buffer exit)))

(defun nelisp-eln-limple-handlers-emit (buffer plan exit fault)
  (let* ((pushes (nelisp-eln-limple-handlers--pushes plan))
         (start (plist-get plan :handler-start))
         (nelisp-eln-limple-handlers--sites
          (nelisp-eln-limple-handlers--sites plan pushes))
         (nelisp-eln-limple-handlers--setjmp (make-symbol "handler-setjmp"))
         (nelisp-eln-limple-handlers--longjmp (make-symbol "handler-longjmp"))
         (exits (make-hash-table :test 'equal))
         (instructions (make-hash-table :test 'eq))
         dispatches)
    (unless (and pushes (<= (length pushes) 64) (natnump start)
                 (= (plist-get plan :call)
                    (+ start (nelisp-eln-limple-handlers--slots pushes))))
      (error "ELN LIMPLE: invalid handler frame layout"))
    (nelisp-eln-limple-handlers--walk
     plan nelisp-eln-limple-handlers--sites
     (lambda (_label instruction stack landing)
       (puthash instruction (cons stack landing) instructions)))
    (cl-labels ((resolve (stack)
                  (and stack
                       (or (gethash stack exits)
                           (let* ((outer (resolve (cdr stack)))
                                  (label (make-symbol "native-handler-exit"))
                                  (fault-label (make-symbol "native-handler-fault")))
                             (push (list label fault-label (car stack) (car outer))
                                   dispatches)
                             (puthash stack (cons label fault-label) exits))))))
      (let ((nelisp-eln-limple-handlers--resolve #'resolve)
            (nelisp-eln-limple-handlers--exit exit))
        (dolist (block (plist-get plan :blocks))
          (nelisp-asm-x86_64-define-label buffer (car block))
          (dolist (instruction (cdr block))
            (let* ((state (gethash instruction instructions))
                   (nelisp-eln-limple-handlers--stack (car state))
                   (nelisp-eln-limple-handlers--landing (cdr state))
                   (target (resolve nelisp-eln-limple-handlers--stack)))
              (nelisp-eln-limple-code--instruction
               buffer plan instruction (or (car target) exit) (or (cdr target) fault)))))))
    (dolist (entry dispatches)
      (pcase-let ((`(,label ,fault-label ,site ,outer) entry))
        (nelisp-asm-x86_64-define-label buffer fault-label)
        (nelisp-asm-x86_64-mov-imm32 buffer 'rax 2)
        (nelisp-asm-x86_64-define-label buffer label)
        (if (memq (nelisp-eln-limple-handlers--site-kind site) '(cleanup binding))
            (nelisp-eln-limple-handlers--dispatch-cleanup buffer plan site (or outer exit))
          (nelisp-eln-limple-handlers--dispatch buffer plan site outer exit))))
    (nelisp-native-jump-x86_64-emit-setjmp buffer nelisp-eln-limple-handlers--setjmp)
    (nelisp-native-jump-x86_64-emit-longjmp buffer nelisp-eln-limple-handlers--longjmp)))

(defun nelisp-eln-limple-handlers-stack-size (plan)
  "Return the aligned machine frame size including private jump buffers."
  (+ 16 (* nelisp-native-jump-x86_64-buffer-size
           (length (nelisp-eln-limple-handlers--pushes plan)))))

(dolist (entry
         '((handler-push :validate nelisp-eln-limple-handlers--validate-push
                         :emit nelisp-eln-limple-handlers--push :terminator t :quiet-safe t)
           (handler-pop :validate nelisp-eln-limple-handlers--validate-pop
                        :emit nelisp-eln-limple-handlers--pop :quiet-safe t)
           (handler-fetch :validate nelisp-eln-limple-handlers--validate-pop
                          :emit nelisp-eln-limple-handlers--pop :quiet-safe t)
           (handler-cleanup :validate nelisp-eln-limple-handlers--validate-cleanup
                            :emit nelisp-eln-limple-handlers--cleanup-push :quiet-safe t)
           (handler-unbind :validate nelisp-eln-limple-handlers--validate-cleanup
                           :emit nelisp-eln-limple-handlers--unbind :quiet-safe t)))
  (cl-pushnew entry nelisp-eln-limple-code--extensions :key #'car :test #'eq))


(declare-function nelisp-eln-handler-port-find-clause "nelisp-eln-handler-port"
                  (handlers conditions))

(defun nelisp-eln-limple-handlers-match (handlers symbol data)
  "Return a rooted condition value if HANDLERS catches SYMBOL."
  (require 'nelisp-eln-handler-port)
  (let ((conditions (and (symbolp symbol) (get symbol 'error-conditions))))
    (when (and conditions
               (nelisp-eln-handler-port-find-clause handlers conditions))
      (cons symbol data))))

(defvar nelisp-eln-runtime-services--specpdl)
(declare-function nelisp-eln-runtime-services-helper-unbind-n
  "nelisp-eln-runtime-services" (n))
(declare-function nelisp-eln-runtime-services-specbind
  "nelisp-eln-runtime-services" (symbol value))
(declare-function nelisp-eln-runtime-services-helper-unwind-protect
  "nelisp-eln-runtime-services" (handler))
(declare-function nelisp-eln-runtime-services-record-unwind-current-buffer
  "nelisp-eln-runtime-services" ())
(declare-function nelisp-eln-runtime-services-record-unwind-protect-excursion
  "nelisp-eln-runtime-services" ())

(defun nelisp-eln-limple-handlers-cleanup (kind &rest args)
  "Set up KIND and return a cleanup owned by the activation's root bank."
  (require 'nelisp-eln-runtime-services)
  (let ((nelisp-eln-runtime-services--specpdl nil))
    (pcase kind
      ('specbind (apply #'nelisp-eln-runtime-services-specbind args))
      ('helper_unwind_protect
       (apply #'nelisp-eln-runtime-services-helper-unwind-protect args))
      ('record_unwind_current_buffer
       (nelisp-eln-runtime-services-record-unwind-current-buffer))
      ('record_unwind_protect_excursion
       (nelisp-eln-runtime-services-record-unwind-protect-excursion))
      ('helper_save_restriction
       (let* ((buffer (current-buffer))
              (start (copy-marker (point-min)))
              (end (copy-marker (point-max) t))
              (narrowed (buffer-narrowed-p)))
         (nelisp-eln-runtime-services-helper-unwind-protect
          (lambda ()
            (unwind-protect
                (when (buffer-live-p buffer)
                  (with-current-buffer buffer
                    (widen)
                    (when narrowed (narrow-to-region start end))))
              (set-marker start nil)
              (set-marker end nil))))))
      (_ (error "ELN LIMPLE: unknown cleanup kind %S" kind)))
    (let ((record nelisp-eln-runtime-services--specpdl))
      (lambda ()
        (let ((nelisp-eln-runtime-services--specpdl record))
          (nelisp-eln-runtime-services-helper-unbind-n 1))))))

(provide 'nelisp-eln-limple-handlers)
