;;; doom.d/modules/editor/format.el -*- lexical-binding: t; -*-

(use-package! apheleia
  :config
  (setf (alist-get 'markdown-mode apheleia-mode-alist nil nil 'equal) 'prettier))

