;;; doom.d/modules/ui/workspaces.el -*- lexical-binding: t; -*-


(map!
 :when (and (modulep! :ui workspaces)
            (modulep! :completion ivy))
 :leader
 :desc "Switch to workspace"
 "TAB TAB" (cmd!
            (ivy-read "Switch to workspace: "
                      (+workspace-list-names)
                      :action #'+workspace-switch
                      :caller #'+workspace-switch)
            (+workspace-list-names)))

;; This has been more annoying than not =(.
(use-package! persp-mode
  :defer t
  :custom
  (+workspaces-on-switch-project-behavior t)
  :config
  (map!
   :when (modulep! :term vterm)
   ;; :when (modulep! :ui workspaces)
   :map vterm-mode-map
   :e
   "<escape>" #'+workspace/other)
  (map!
   :leader
   "TAB 0" nil
   "TAB 1" nil
   "TAB 2" nil
   "TAB 3" nil
   "TAB 4" nil
   "TAB 5" nil
   "TAB 6" nil
   "TAB 7" nil
   "TAB 8" nil
   "TAB 9" nil)
  (map!
   :leader
   :desc "Display workspaces"
   "TAB f" #'+workspace/display)

  ;; (map!
  ;;  :leader
  ;;  :desc "Create workspace here"
  ;;  "TAB n" (defun ++workspace/new ()
  ;;            (condition-case _
  ;;                (progn
  ;;                  (+workspace/new (projectile-project-name) t)
  ;;                  (+workspace/display))
  ;;              (error
  ;;               (progn
  ;;                 (+workspace-switch (projectile-project-name) t)
  ;;                 (+workspace/display))))))

  (map!
   :leader
   :desc "Switch to last workspace"
   "TAB l" #'+workspace/other))

;; (use-package! projectile
;;   :config
;;   (defun project-tab-groups ()
;;     (interactive)
;;     (message "here"))
;;   (add-hook 'persp-frame-server-switch-hook #'project-tab-groups)
;;   ;; (remove-hook 'persp-frame-server-switch-hook #'project-tab-groups)
;;   (add-hook 'projectile-after-switch-project-hook #'project-tab-groups))
