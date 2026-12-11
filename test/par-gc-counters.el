;;; -*- lexical-binding: t; -*-

(dotimes (_ 2)
  (let ((count gcs-done)
        (elapsed gc-elapsed))
    (garbage-collect)
    (let ((count-after (symbol-value 'gcs-done))
          (elapsed-after (symbol-value 'gc-elapsed)))
      (prin1 (list (and (integerp count) (integerp count-after)
                        (>= count-after (1+ count)))
                   (and (floatp elapsed) (floatp elapsed-after)
                        (>= elapsed-after 0.0)
                        (>= elapsed-after elapsed))))
      (terpri))))
