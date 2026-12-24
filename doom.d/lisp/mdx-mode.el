;;; mdx-mode.el --- Description -*- lexical-binding: t; -*-
;;
;; Copyright (C) 2026 Keenan Sanchez Lokerson
;;
;; Author: Keenan Sanchez Lokerson <kesanchez@CRP-M-F4X9GYWXJ3.local>
;; Maintainer: Keenan Sanchez Lokerson <kesanchez@CRP-M-F4X9GYWXJ3.local>
;; Created: November 25, 2026
;; Modified: November 25, 2026
;; Version: 0.0.1
;; Keywords: abbrev bib c calendar comm convenience data docs emulations extensions faces files frames games hardware help hypermedia i18n internal languages lisp local maint mail matching mouse multimedia news outlines processes terminals tex text tools unix vc
;; Homepage: 
;; Package-Requires: ((emacs "24.3"))
;;
;; This file is not part of GNU Emacs.

(define-derived-mode mdx-mode markdown-mode "MDX"
  "Major mode for editing MDX files."
  (add-hook 'mdx-mode-local-vars-hook #'lsp! 'append))

;; (add-to-list 'auto-mode-alist '("\\.mdx\\'" . mdx-mode))

(provide 'mdx-mode)
