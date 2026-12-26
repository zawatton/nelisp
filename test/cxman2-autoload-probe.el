;;; cxman2 autoload fixture -*- lexical-binding: t; -*-
(defun cxman2-autoload-fn () 'loaded)
(defmacro cxman2-autoload-macro () ''macro-loaded)
(provide 'cxman2-autoload-probe)
