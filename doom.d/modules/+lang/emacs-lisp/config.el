;;; doom.d/modules/+lang/emacs-lisp/config.el -*- lexical-binding: t; -*-


(use-package! elisp-mode
  :config
  (map!
   :map emacs-lisp-mode-map
   :n "TAB" (cmd! (indent-rigidly (region-beginning) (region-end) 2))
   :n "RET" (cmd! (eval-defun nil))))


