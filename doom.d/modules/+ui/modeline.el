;;; doom.d/modules/ui/modeline.el -*- lexical-binding: t; -*-

(use-package! doom-modeline
  :custom
  (doom-modeline-battery nil)
  (doom-modeline-icon nil)
  (doom-modeline-display-default-persp-name t)
  :config
  (doom-modeline-set-modeline 'minimal)
  ;; (doom-modeline-def-modeline 'main
  ;;   '(bar buffer-info)
  ;;   '(misc-info minor-modes check major-mode))
  (map! :leader
        :desc "toggle modeline"
        "t m" #'hide-mode-line-mode
        :desc "global hide toggle modeline"
        "t M" #'global-hide-mode-line-mode))
