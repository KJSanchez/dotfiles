;;; doom.d/modules/lang/shell.el -*- lexical-binding: t; -*-




(use-package! sh-script
  :defer t
  :mode ("zshrc\\'" . sh-mode))

(use-package! sh-shell
  :defer t
  :mode
  ((".env.local" . shell-script-mode)
   (".env.example" . shell-script-mode)))
