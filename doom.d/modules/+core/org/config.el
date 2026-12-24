;;; doom.d/modules/+core/org/config.el -*- lexical-binding: t; -*-


(use-package! org
  :hook (org-mode-hook . org-indent-mode)
  :custom
  (org-startup-folded 'showall)
  (org-directory "~/Library/Mobile Documents/iCloud~md~obsidian/Documents/org/")
  (org-default-notes-file "~/Library/Mobile Documents/iCloud~md~obsidian/Documents/org/worklog.org")
  :config

  (map!
   :leader
   :desc "Open notes"
   "n f" (cmd!
          (find-file org-default-notes-file)))
  
  (map!
   :map org-mode-map
   :localleader
   "r" #'org-refile)
  (map!
   :map org-mode-map
   :localleader
   "a" #'org-fold-show-all)

  (map! :map org-mode-map :i "M-RET" #'evil-ret)
  (map! :map org-mode-map :i "RET" #'org-meta-return)
  (map! :map org-mode-map :localleader "r" #'org-refile)
  (map! :map org-mode-map :localleader "a" #'org-fold-show-all))


;; (map!
;;  :map org-mode-map
;;  :n
;;  "<" (defun ++org-shift-left ()
;;        (interactive)
;;        (cond ((org-at-heading-p) (org-do-promote)
;;               nil))))

;; (map!
;;  :map org-mode-map
;;  :n
;;  ">" (defun ++org-shift-right ()
;;        (interactive)
;;        (cond ((org-at-heading-p) (org-do-demote)
;;               (org-at-item-p) (org-indent-item)
;;               nil))))

