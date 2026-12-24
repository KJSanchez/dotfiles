;;; doom.d/modules/magit.el -*- lexical-binding: t; -*-


(use-package! magit
  :defer t
  :custom
  (git-commit-summary-max-length 100))


(use-package! magit-git-toolbelt
  :defer t
  :config
  (map! :leader
        :desc "magit-git-toolbelt"
        "g >" #'magit-git-toolbelt)
  :custom
  (magit-git-toolbelt-key "."))
