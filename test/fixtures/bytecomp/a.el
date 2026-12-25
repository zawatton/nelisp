;;; a.el --- Byte compiler docstring fixture -*- lexical-binding: t; -*-

(defvar bc-doc-variable 42
  "An external variable docstring.
This second line makes it long enough to be stored by file offset.")

(defun bc-doc-function ()
  "An external function docstring.
This second line makes it long enough to be stored by file offset."
  bc-doc-variable)
