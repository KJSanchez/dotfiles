;;; doom.d/lisp/tab-bar.el -*- lexical-binding: t; -*-


(use-package! tab-bar
  :defer t
  :custom
  ;; (tab-bar-format '(tab-bar-format-history tab-bar-format-tabs tab-bar-separator tab-bar-format-add-tab))
  (tab-bar-format '(tab-bar-format-history tab-bar-format-tabs tab-bar-separator))
  (tab-bar-close-button-show nil)
  :config
  (defun ++tab-bar-tabs (&optional frame)
    (let* ((names (+workspace-list-names))
           (project (with-current-buffer
                        (window-buffer (frame-selected-window frame))
                      (projectile-project-name)))
           (active  (if (member project names)
                        project
                      (+workspace-current-name))))
      (mapcar (lambda (name)
                (if (equal name active)
                    `(current-tab (name . ,name))
                  `(tab (name . ,name))))
              names)))

  ;; (add-hook! 'tab-bar-mode-hook #'modern-tab-bar-mode)

  (setq tab-bar-tabs-function #'tab-bar-tabs)
  (setq tab-bar-tabs-function #'++tab-bar-tabs))




(use-package! tabspaces
  :defer t
  :config
  (map! :leader
        :n
        :desc "tab-bar-close-tab"
        "w g d" #'tab-bar-close-tab)
  (map! :leader
        :n
        :desc "tabspaces-mode"
        "t t" (cmd! (if tabspaces-mode
                        (progn
                          (tabspaces-save-session)
                          (tab-bar-mode -1)
                          (tabspaces-mode nil))
                      (tab-bar-mode)
                      (tabspaces-mode 1)
                      (tabspaces-restore-session)))))


