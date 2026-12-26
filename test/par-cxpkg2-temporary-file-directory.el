;;; par-cxpkg2-temporary-file-directory.el --- trailing separator -*- lexical-binding: t; -*-
(prin1 (eq (aref temporary-file-directory (1- (length temporary-file-directory))) ?/))
(terpri)
