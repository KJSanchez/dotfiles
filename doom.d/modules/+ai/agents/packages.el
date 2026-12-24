;; -*- no-byte-compile: t; -*-
;;; doom.d/modules/+ai/agents/packages.el

(package! aidermacs :disable t)
(package! gptel :recipe (:nonrecursive t) :disable t)
(package! mcp :disable t)
(package! copilot
  :recipe (:host github
           :repo "copilot-emacs/copilot.el"
           :files ("*.el")))

