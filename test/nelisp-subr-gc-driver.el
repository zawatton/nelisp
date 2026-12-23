;;; nelisp-subr-gc-driver.el --- Heap Subr root and image probe -*- lexical-binding: t; -*-

(defvar subrobj1-holder nil)

(defun subrobj1-address (name)
  (string-to-number (or (getenv name) (error "Missing %s" name))))

(defconst subrobj1-header (+ 20 (ash #x010112 8)))
(defconst subrobj1-child-word (+ (ash 8371 2) 1))
(defconst subrobj1-entry 12345678)

(defun subrobj1-fixture (slot)
  (let ((box (alloc-bytes 24 8))
        (child (alloc-bytes 16 8)))
    (ptr-write-u64 child 0 (+ 8 (ash 1 8)))
    (ptr-write-u64 child 8 subrobj1-child-word)
    (ptr-write-u64 box 0 subrobj1-header)
    (ptr-write-u64 box 8 (+ child 6))
    (ptr-write-u64 box 16 subrobj1-entry)
    (ptr-write-u64 slot 8 box)
    (ptr-write-u64 slot 16 0)
    (ptr-write-u64 slot 24 0)
    (ptr-write-u64 slot 0 20)
    nil))

(defun subrobj1-check (slot)
  (unless (= (ptr-read-u64 slot 0) 20) (error "Subr view lost"))
  (let ((box (ptr-read-u64 slot 8)))
    (unless (and (= (ptr-read-u64 box 0) subrobj1-header)
                 (= (ptr-read-u64 box 16) subrobj1-entry))
      (error "Subr box lost"))
    (let ((child (- (ptr-read-u64 box 8) 6)))
      (unless (and (= (ptr-read-u64 child 0) (+ 8 (ash 1 8)))
                   (= (ptr-read-u64 child 8) subrobj1-child-word))
        (error "Subr child lost")))))

(defun subrobj1-native (name &optional a b c)
  (ptr-call (subrobj1-address name) (or a 0) (or b 0) (or c 0) 0 0 0))

(defun subrobj1-collect (slot)
  (let* ((stats (subrobj1-address "nl_gc_stats"))
         (collections (ptr-read-u64 stats 24)))
    ;; A freed extent can retain its former payload. Poison freed blocks
    ;; so an unmarked box cannot pass the value checks by leaving stale bytes.
    (nelisp--debug-switch 1)
    (unwind-protect
        (progn
          (subrobj1-native "nl_gc_collect_from_recorded_roots" 1)
          (unless (> (ptr-read-u64 stats 24) collections)
            (error "Precise collection did not run"))
          (subrobj1-check slot))
      (nelisp--debug-switch 2))))

(defun subrobj1-compact (slot)
  ;; Select the two live blocks for the native compactor's rewrite and move
  ;; phases. Global compaction is disabled once a typed symbol or cons exists.
  (let* ((box (ptr-read-u64 slot 8))
         (child (- (ptr-read-u64 box 8) 6))
         (box-mark (ptr-read-u64 (- box 8) 0))
         (child-mark (ptr-read-u64 (- child 8) 0))
         (new-box (alloc-bytes 24 8))
         (new-child (alloc-bytes 16 8))
         ;; See nl_compact_insert and nl_compact_fwd.
         (arena (ptr-read-u64 (subrobj1-address "nl_arena_base") 0))
         (generation (ptr-read-u64 arena 920))
         (base (ptr-read-u64 arena 928)))
    (unless (and (= box-mark (ptr-read-u64 (- new-box 8) 0))
                 (= child-mark (ptr-read-u64 (- new-child 8) 0)))
      (error "Compaction fixture allocation sizes differ"))
    (unwind-protect
        (progn
          (subrobj1-native "nl_compact_table_init")
          (ptr-write-u64 arena 920 (1+ generation))
          (ptr-write-u64 arena 928 0)
          (ptr-write-u64 (- box 8) 0 (logior box-mark 1))
          (ptr-write-u64 (- child 8) 0 (logior child-mark 1))
          (subrobj1-native "nl_compact_insert" box new-box)
          (subrobj1-native "nl_compact_insert" child new-child)
          (subrobj1-native "nl_compact_rw_legacy_slot" slot)
          (unless (and (= (ptr-read-u64 slot 8) new-box)
                       (= (ptr-read-u64 box 8) (+ new-child 6))
                       (= (logand (ptr-read-u64 (- box 8) 0) 7) 3)
                       (= (logand (ptr-read-u64 (- child 8) 0) 7) 3))
            (error "Subr view or child was not forwarded"))
          (subrobj1-native "nl_compact_move_step" (- box 8) (+ (- box 8) box-mark))
          (subrobj1-native "nl_compact_move_step" (- child 8) (+ (- child 8) child-mark))
          (subrobj1-check slot))
      (ptr-write-u64 arena 920 generation)
      (ptr-write-u64 arena 928 base)
      (ptr-write-u64 (- box 8) 0 box-mark)
      (ptr-write-u64 (- child 8) 0 child-mark))))

(defun subrobj1-pin (argument)
  (let* ((env (nelisp--native-env))
         (ticket (ptr-call (subrobj1-address "nl_root_pin_begin_v2") env 0 0 0 0 0))
         (slot (ptr-call (subrobj1-address "nl_root_pin_reserve_v2") env ticket 0 0 0 0)))
    (unless (and (> ticket 0) (> slot 0)) (error "Pin frame unavailable"))
    (unwind-protect
        (cond
         ((memq argument '(collect compact))
          (subrobj1-fixture slot)
          (when (eq argument 'compact) (subrobj1-compact slot))
          ;; Use precise-only marking while the view is the sole root.
          (subrobj1-collect slot))
         (t
          (unless (= (nelisp--native-pin-copy-v2 env ticket 0 argument) slot)
            (error "Could not pin the fixture's cons"))
          (ptr-read-u64 slot 8)))
      (ptr-call (subrobj1-address "nl_root_pin_end_v2") env ticket 0 0 0 0))))

(defun subrobj1-make-dump-fixture ()
  (let ((slot (alloc-bytes 32 8)))
    (setq subrobj1-holder (cons nil nil))
    (subrobj1-fixture slot)
    (ptr-write-u64 (subrobj1-pin subrobj1-holder) 0 slot)
    nil))

(pcase (getenv "SUBROBJ1_CASE")
  ("collect" (subrobj1-pin 'collect))
  ("compact" (subrobj1-pin 'compact))
  ("dump"
   (subrobj1-make-dump-fixture)
   (subrobj1-check (ptr-read-u64 (subrobj1-pin subrobj1-holder) 0))
   (nelisp--arena-dump-image-stream (getenv "SUBROBJ1_IMAGE")))
  ("restore"
   (subrobj1-check (ptr-read-u64 (subrobj1-pin subrobj1-holder) 0))
   (subrobj1-collect (ptr-read-u64 (subrobj1-pin subrobj1-holder) 0)))
  (_ (error "Unknown collector case")))
(princ "SUBROBJ1-COLLECTOR-PASS\n")
(kill-emacs 0)
