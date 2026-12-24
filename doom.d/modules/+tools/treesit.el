;;; doom.d/modules/tools/treesit.el -*- lexical-binding: t; -*-


(use-package! treesit-auto
  :custom
  (treesit-auto-langs '(bash c cmake cpp css dockerfile html javascript json make markdown python rust sql toml tsx typescript yaml))
  (treesit-auto-install t))

