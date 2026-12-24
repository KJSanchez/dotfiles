;;; doom.d/modules/tools/direnv.el -*- lexical-binding: t; -*-


;; TODO: this shouldn't hook into direnv-mode.
(use-package! direnv
  :config
  (add-hook! 'direnv-mode-hook 
    (defun direnv-allow--onsave ()
      (add-hook! 'after-save-hook :local #'direnv-allow))))

