;;; doom.d/modules/typescript.el -*- lexical-binding: t; -*-


(use-package! typescript-ts-mode
  :defer t
  :hook
  (ts-tsx-mode . (lambda ()
                   (setq-local evil-shift-width 4)))
  :config
  (add-to-list 'auto-mode-alist '("\\.prettierrc\\'" . json-ts-mode))
  (map!
   :map tsx-ts-mode-map
   :desc "wrap in tag"
   :localleader
   "w" (defun ++tsx-change-tag (new-jsx-identifier)
         (interactive "s New JSX tag: ")
         (defun ++treesit-node-region (node)
           (cons (copy-marker (treesit-node-start node))
                 (copy-marker (treesit-node-end node))))

         (let ((node (treesit-node-at (point) 'tsx)))

           (while (not (member (treesit-node-type node)
                               '("jsx_self_closing_element" "jsx_element")))
             (setq node (treesit-node-parent node)))

           (let* ((jsx-region (++treesit-node-region node)))
             (cl-destructuring-bind (start . end) jsx-region
               (save-excursion
                 (goto-char start)
                 (insert "<" new-jsx-identifier ">")
                 (goto-char end)
                 (insert "</" new-jsx-identifier ">")))))))

  (map!
   :map tsx-ts-mode-map
   :desc "delete tag"
   :localleader
   "d" (cmd! 
        (defun ++treesit-node-region (node)
          (cons (copy-marker (treesit-node-start node))
                (copy-marker (treesit-node-end node))))

        (let ((node (treesit-node-at (point) 'tsx)))
          (while (not (member (treesit-node-type node)
                              '("jsx_self_closing_element" "jsx_element")))
            (setq node (treesit-node-parent node)))

          (let* ((jsx-region (++treesit-node-region node)))
            (cl-destructuring-bind (start . end) jsx-region
              (save-excursion
                (delete-region start end)))))))

  ;; TODO: this should handle fragments.
  (map!
   :map tsx-ts-mode-map
   :desc "change tag"
   :localleader
   "c" (defun ++tsx-change-tag (new-jsx-identifier)
         (interactive "s New JSX tag: ")
         (defun ++treesit-node-region (node)
           (cons (copy-marker (treesit-node-start node))
                 (copy-marker (treesit-node-end node))))

         (let ((node (treesit-node-at (point) 'tsx)))
           (while (not (member (treesit-node-type node)
                               '("jsx_self_closing_element" "jsx_element")))
             (setq node (treesit-node-parent node)))

           (pcase (treesit-node-type node)
             ("jsx_self_closing_element"
              (let* ((open-identifier-region (-> node
                                                 (treesit-node-child-by-field-name "name")
                                                 (++treesit-node-region))))

                (cl-destructuring-bind (start . end) open-identifier-region
                  (save-excursion
                    (delete-region start end)
                    (goto-char start)
                    (insert new-jsx-identifier)))

                (call-interactively #'+format/buffer)))

             ("jsx_element"
              (let* ((open-identifier-region (-> node
                                                 (treesit-node-child-by-field-name "open_tag")
                                                 (treesit-node-child-by-field-name "name")
                                                 (++treesit-node-region)))
                     (close-identifier-region (-> node
                                                  (treesit-node-child-by-field-name "close_tag")
                                                  (treesit-node-child-by-field-name "name")
                                                  (++treesit-node-region))))

                (cl-destructuring-bind (start . end) open-identifier-region
                  (save-excursion
                    (delete-region start end)
                    (goto-char start)
                    (insert new-jsx-identifier)))
                
                (cl-destructuring-bind (start . end) close-identifier-region
                  (save-excursion
                    (delete-region start end)
                    (goto-char start)
                    (insert new-jsx-identifier)))

                (call-interactively #'+format/buffer))))))))


