;;; doom.d/modules/checkers/syntax.el -*- lexical-binding: t; -*-


(use-package! flycheck
  :defer t
  :custom
  (flycheck-disabled-checkers '(python-pylint)))

