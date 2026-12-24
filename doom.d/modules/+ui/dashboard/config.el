;;; doom.d/modules/+ui/dashboard/config.el -*- lexical-binding: t; -*-

;; TODO: figure out why this isn't working.
;; (setopt +dashboard-ascii-banner-fn #'++doom-dashboard-draw-ascii-banner-fn)

;; (setopt +dashboard-menu-sections
;;         '(("Browse project"
;;            :icon (nerd-icons-octicon "nf-oct-briefcase" :face
;;                                      'dashboard-menu-title)
;;            :action projectile-switch-project)
;;           ("Browse .doom.d"
;;            :icon (nerd-icons-octicon "nf-oct-tools" :face
;;                                      'dashboard-menu-title)
;;            :when (file-directory-p doom-user-dir)
;;            :action doom/open-private-config)
;;           ("Recently opened files"
;;            :icon (nerd-icons-faicon "nf-fa-file_text" :face
;;                                     'dashboard-menu-title)
;;            :action recentf-open-files)
;;           ("Reload last session"
;;            :icon (nerd-icons-octicon "nf-oct-history" :face
;;                                      'dashboard-menu-title)
;;            :when
;;            (cond ((modulep! :ui workspaces))
;;                  (file-exists-p (expand-file-name persp-auto-save-fname
;;                                                   persp-save-dir))
;;                  ((require 'desktop nil t)
;;                   (file-exists-p (desktop-full-file-name))))
;;            :action doom/quickload-session)))

;; (setopt +dashboard-functions
;;         '(dashboard-widget-banner
;;           dashboard-widget-shortmenu
;;           dashboard-widget-loaded))

