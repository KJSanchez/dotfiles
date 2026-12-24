;;; doom.d/modules/ai/agents.el -*- lexical-binding: t; -*-


(use-package! copilot
  :defer t
  :hook ((emacs-lisp-mode . copilot-mode)
         (json-mode . copilot-mode)
         (json-ts-mode . copilot-mode)
         (yaml-mode . copilot-mode)
         (yaml-ts-mode . copilot-mode)
         (conf-mode . copilot-mode)
         (python-mode . copilot-mode)
         (python-ts-mode . copilot-mode)
         (typescript-mode . copilot-mode)
         (typescript-ts-mode . copilot-mode)
         (markdown-mode . copilot-mode)
         (bash-ts-mode . copilot-mode)
         (sh-mode . copilot-mode)
         (c++-mode . copilot-mode))
  :bind (:map copilot-completion-map
              ("<tab>" . 'copilot-accept-completion)
              ("TAB" . 'copilot-accept-completion)
              ("C-TAB" . 'copilot-accept-completion-by-word)
              ("C-<tab>" . 'copilot-accept-completion-by-word))
  :custom
  (copilot-max-char -1)
  (copilot-indent-offset-warning-disable t)
  (copilot-node-executable "node"))

