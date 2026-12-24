;; -*- no-byte-compile: t; -*-
;;; $DOOMDIR/packages.el

(package! kubernetes :disable
  (unless (modulep! :tools docker +kubernetes)))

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

(package! delight)

(package! direnv)

(package! pdf-tools)

(package! powershell)
