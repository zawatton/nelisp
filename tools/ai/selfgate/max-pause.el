;;; max-pause.el --- Org typing latency fixture -*- lexical-binding: t; -*-

(require 'org)

(defun selfgate-max-pause-post-command ()
  ;; Refresh the line touched by the command, including the previous line
  ;; after inserting a newline. Batch mode has no redisplay to do this.
  (font-lock-ensure (line-beginning-position 0)
                    (min (point-max) (1+ (line-end-position))))
  ;; Model a hook building a short-lived set of contextual display labels.
  (let ((context (buffer-substring-no-properties (line-beginning-position)
                                                 (point)))
        labels)
    (dotimes (i 48)
      (push (format "Org context %02d: %s (%s)" i context context) labels))
    (apply #'concat (nreverse labels))))

(defun selfgate-max-pause-run ()
  (let* ((commands 5000)
         (text "Typed text with /emphasis/ and an Org link [[file:notes.org]].\n")
         (times (make-vector (1+ commands) 0))
         (elapsed (make-vector (1+ commands) 0))
         (counts (make-vector (1+ commands) 0))
         (buffer (generate-new-buffer "*MAX-PAUSE Org*"))
         (amalgamating-undo-limit 0))
    (unwind-protect
        (with-current-buffer buffer
          (org-mode)
          (dotimes (i 24)
            (insert (format "* Entry %02d\nA short /note/ about [[file:notes.org]].\n" i)))
          (let ((noninteractive nil))
            (font-lock-mode 1))
          (font-lock-ensure)
          (unless (and font-lock-mode (get-text-property (point-min) 'face))
            (error "Org font-lock did not start"))
          (buffer-enable-undo)
          (setq buffer-undo-list nil)
          (add-hook 'post-command-hook #'selfgate-max-pause-post-command nil t)
          (let ((size-before (buffer-size))
                (this-command 'self-insert-command)
                (last-command 'self-insert-command))
            ;; Start from a collected heap. The timed commands use the
            ;; runtime's default threshold and automatic collections only.
            (garbage-collect)
            (garbage-collect)
            (dotimes (sample (1+ commands))
              (when (> sample 0)
                (let ((last-command-event (aref text (% (1- sample) (length text)))))
                  (undo-boundary)
                  (self-insert-command 1)
                  (run-hooks 'post-command-hook)))
              (let ((now (float-time)) (gc-time gc-elapsed) (gc-count gcs-done))
                (aset times sample now)
                (aset elapsed sample gc-time)
                (aset counts sample gc-count)))
            (unless (and (= (buffer-size) (+ size-before commands))
                         (memq nil buffer-undo-list))
              (error "Org typing did not produce the expected text and undo boundaries"))))
      (kill-buffer buffer))
    (let ((maximum 0.0) (multi 0) durations
          (collections (- (aref counts commands) (aref counts 0))))
      (dotimes (i commands)
        (let* ((j (1+ i))
               (pause (- (aref elapsed j) (aref elapsed i)))
               (duration (- (aref times j) (aref times i)))
               (count (- (aref counts j) (aref counts i))))
          (when (or (< pause 0) (< duration 0) (< count 0))
            (error "MAX-PAUSE encountered a decreasing clock or GC counter"))
          (setq maximum (max maximum pause))
          (when (> count 1) (setq multi (1+ multi)))
          (push duration durations)))
      (princ (format (concat "MAX-PAUSE commands=%d gc-threshold=%d gc-percentage=%g"
                             " gcs=%d max-gc-us=%d multi-gc-commands=%d command-p99-us=%d\n")
                     commands gc-cons-threshold gc-cons-percentage collections
                     (ceiling (* 1000000 maximum)) multi
                     (ceiling (* 1000000 (nth (1- (ceiling (* 99 commands) 100))
                                              (sort durations #'<)))))))))

(selfgate-max-pause-run)
