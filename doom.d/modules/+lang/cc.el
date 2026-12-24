;;; doom.d/modules/cc.el -*- lexical-binding: t; -*-


(use-package! cc-mode
  :defer t
  :mode (".clang-format" . conf-mode))


(use-package! csharp-mode
  :defer t
  :init
  (set-tree-sitter! 'csharp-mode 'csharp-ts-mode))

(use-package! nxml-mode
  :mode ("\\.csproj\\'" . nxml-mode))
