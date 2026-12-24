;;; doom.d/modules/editor/evil.el -*- lexical-binding: t; -*-


(use-package! evil-snipe
  :config
  (add-to-list 'evil-snipe-disabled-modes 'magit-status-mode))

(use-package! evil
  :custom
  (evil-shift-width 4)
  (evil-escape-key-sequence "kj")
  :config
  ;; TODO: figure out how to use emacs as a pager and disable evil in it.
  ;; view-mode might be what I want.
  ;; (add-to-list 'evil-emacs-state-modes 'view-mode) 
  (add-hook 'emacs-lisp-mode-hook
            (defun set-evil-shift-width ()
              (setq-local evil-shift-width 2))))

;; (map! :after evil
;;       :leader
;;       :n
;;       :desc "++window-vsplit"
;;       "w v" (cmd!
;;              (split-window-right)
;;              (other-window 1)
;;              (switch-to-buffer (other-buffer))
;;              (other-window 1)))
