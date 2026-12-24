;;; doom.d/modules/checkers/syntax.el -*- lexical-binding: t; -*-


(use-package! flycheck
  :defer t
  :custom
  (flycheck-disabled-checkers '(python-pylint)))


(use-package! lsp-mode
  :defer t
  :custom
  (lsp-signature-auto-activate nil)
  :config
  (map! :leader :n "k" #'lsp-ui-doc-glance))

(use-package! lsp-tailwindcss
  :defer t
  :custom
  (lsp-eldoc-enable-hover nil)
  (lsp-tailwindcss-add-on-mode t))

(use-package! eglot
  :custom
  ;; pretty sure this is set to 0 for some reason.
  (eglot-events-buffer-config '(:size 2000000 :format full))
  :config

  (map! :leader :prefix ("r" . "refactor") "r" #'refactor-rename)
  (map! :leader :n "k" #'eldoc-box-help-at-point)

  (add-hook 'eglot-managed-mode-hook
            (defun disable-eglot-inlay-hints-mode ()
              (eglot-inlay-hints-mode -1)))

  (setf (alist-get '(csharp-mode csharp-ts-mode) eglot-server-programs nil nil 'equal) '("csharp-ls" "--solution" "apps/cms/KhovOptimizely.sln"))

  (setf
   (alist-get '(tsx-ts-mode typescript-ts-mode) eglot-server-programs nil nil 'equal)
   '("rass"
     "--" "typescript-language-server" "--stdio"
     "--" "eslint-lsp" "--stdio")))
