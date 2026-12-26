;;; par-color-spec-float.el --- rgbi color specifications -*- lexical-binding: t -*-

;;; Code:

(dolist (spec '("rgbi:0/0.5/0.1" "rgbi:1e-3/1.0e-2/1e0" "rgbi:0/0.5/10"
                "rgbi:0/0/ 0" "rgbi:0/0x0/0" "rgbi:0/+0x1/0" "rgbi:+.5/1./-0"
                "rgbi:0/-0.1/0" "rgbi:0//0" "rgb:0//0" "#abc"))
  (prin1 (list spec (color-values-from-color-spec spec)))
  (terpri))

;;; par-color-spec-float.el ends here
