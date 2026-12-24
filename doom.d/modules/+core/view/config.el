;;; doom.d/modules/+core/view/config.el -*- lexical-binding: t; -*-


(use-package! view
  :config
  (map! :map view-mode-map
        "ESC" nil
        "j" #'View-scroll-line-forward
        "k" #'View-scroll-line-backward
        "G" #'View-scroll-to-buffer-end
        "q" nil
        "e" nil))

