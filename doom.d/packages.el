;; -*- no-byte-compile: t; -*-
;;; $DOOMDIR/packages.el

(package! realgud-lldb :disable
  (unless (modulep! :lang cc)))

(when (modulep! :lang python)
  (package! conda)
  (package! jinja2-mode)
  (package! python-coverage))

(package! kubernetes :disable
  (unless (modulep! :tools docker)))

(package! aidermacs :disable t)
(package! gptel :recipe (:nonrecursive t) :disable t)
(package! mcp :disable t)
(package! copilot
  :recipe (:host github
           :repo "copilot-emacs/copilot.el"
           :files ("*.el")))

(package! magit-git-toolbelt :disable (unless (modulep! :tools magit))
  :recipe (:local-repo "/Users/kesanchez/codez/magit-git-toolbelt"))

(unpin! eglot)
;; (package! eglot
;;   :recipe (:host github :repo "joaotavora/eglot"))

(package! csv-mode :disable t)

(package! graphql-mode
  :recipe (:host github :repo "davazp/graphql-mode"))

(package! modern-tab-bar
  :recipe (:host github :repo "aaronjensen/emacs-modern-tab-bar"))

(package! dash)

(package! ob-restclient)

(package! eldoc-box
  :disable (unless (modulep! :tools lsp +eglot)))

(package! f)

(package! ov :disable t)

(package! imenu-list)

(package! feature-mode
  :recipe (:host github
           :repo "freesteph/cucumber.el"))

(package! rainbow-mode
  :disable
  (unless (modulep! :lang javascript)))

(package! treesit-auto
  :disable (unless (modulep! :tools tree-sitter)))

(package! combobulate :disable t :recipe (:host github :repo "mickeynp/combobulate" :nonrecursive t))

(package! delight)

(package! direnv)

(package! pdf-tools)

(package! visual-basic-mode
  :recipe (:host github
           :repo "emacsmirror/visual-basic-mode"))

(package! powershell)
