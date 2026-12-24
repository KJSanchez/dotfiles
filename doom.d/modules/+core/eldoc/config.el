;;; doom.d/modules/+core/view/eldoc.el -*- lexical-binding: t; -*-

(use-package! eldoc
  :defer t
  :config
  (remove-hook 'eldoc-display-functions #'eldoc-display-in-echo-area))

