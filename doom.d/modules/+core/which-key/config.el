;;; doom.d/modules/+core/which-key/config.el -*- lexical-binding: t; -*-


(use-package! which-key
  :defer t
  :config
  (map!
   :leader
   "h m" #'doom/describe-active-minor-mode)
  (map!
   :leader
   "h M" #'describe-mode))
