;;; doom.d/modules/markdown.el -*- lexical-binding: t; -*-

;; (use-package mdx-mode
;;   :init (add-load-path! (file-name-concat doom-user-dir "lisp"))
;;   :mode ("\\.mdx\\'" . mdx-mode)
;;   :config
;;   (setf
;;    (alist-get 'mdx-mode eglot-server-programs nil nil 'equal)
;;    (lambda (&optional _interactive)
;;      (let* ((root (project-root (project-current)))
;;             (tsdk (expand-file-name "node_modules/typescript/lib" root)))
;;        `("mdx-language-server" "--stdio"
;;          :initializationOptions (:typescript (:enabled t :tsdk ,tsdk)))))))

;; ;; TODO: drop mdx-mode and instead use rass.
;; (use-package! markdown-mode
;;   :config
;;   (setf
;;    (alist-get 'markdown-mode eglot-server-programs nil nil 'equal)
;;    `("rass"
;;      "--" "mdx-language-server" "--stdio"
;;      "--" "eslint-lsp" "--stdio")))
;; ;; "--" "tailwindcss-language-server" "--stdio")))



