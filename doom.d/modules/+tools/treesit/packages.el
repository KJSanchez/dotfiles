;; -*- no-byte-compile: t; -*-
;;; doom.d/modules/+tools/treesit/packages.el


(package! treesit-auto
  :disable (unless (modulep! :tools tree-sitter)))

