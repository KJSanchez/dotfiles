;; -*- no-byte-compile: t; -*-
;;; $DOOMDIR/packages.el

(package! kubernetes :disable
  (unless (modulep! :tools docker)))

(package! eglot)
(package! jsonrpc)

(package! csv-mode :disable t)

(package! dash)

(package! ob-restclient)

(package! eldoc-box
  :disable (unless (modulep! :tools lsp +eglot)))

(package! f)

(package! ov :disable t)

(package! imenu-list)

(package! treesit-auto
  :disable (unless (modulep! :tools tree-sitter)))

(package! combobulate :disable t :recipe (:host github :repo "mickeynp/combobulate" :nonrecursive t))

(package! delight)

(package! direnv)

(package! pdf-tools)

(package! powershell)
