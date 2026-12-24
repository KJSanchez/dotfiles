;;; doom.d/modules/lang/toml.el -*- lexical-binding: t; -*-

(use-package! conf-toml-mode
  :defer t
  :mode (("\\.aws/credentials\\'" . conf-toml-mode)
         ("Cargo.lock" . conf-toml-mode)
         ("\\.aws/config\\'" . conf-toml-mode)))
