;;; doom.d/modules/config/default.el -*- lexical-binding: t; -*-


(when (modulep! :config default)
  (map!
   :leader
   "f y" #'+default/yank-buffer-path-relative-to-project
   "f Y" #'+default/yank-buffer-path))

(map! :leader
      :desc "imenu"
      "t i" #'imenu-list-minor-mode)

(map! :leader
      :desc "transparency"
      "t t" (cmd!
             (let ((alpha (frame-parameter nil 'alpha)))
               (if (eq
                    (if (numberp alpha)
                        alpha
                      (cdr alpha))      ; may also be nil
                    100)
                   (set-frame-parameter nil 'alpha '(60 . 50))
                 (set-frame-parameter nil 'alpha '(100 . 100))))))


(use-package! elisp-mode
  :config
  (map!
   :map emacs-lisp-mode-map
   :n "TAB" (cmd! (indent-rigidly (region-beginning) (region-end) 2))
   :n "RET" (cmd! (eval-defun nil))))


(use-package! pixel-scroll
  :custom
  (pixel-scroll-precision-use-momentum t))



;; (map! :when (modulep! :ui popup)
;;       :n
;;       :map +popup-mode-map
;;       "Q" (cmd! (+popup-mode -q)))


(after! files
  (setopt confirm-kill-emacs nil))


(use-package! which-key
  :defer t
  :config
  (map!
   :leader
   :desc "doom/describe-active-minor-mode"
   "h m" #'doom/describe-active-minor-mode)
  (map!
   :leader
   :desc "doom/describe-active-minor-mode"
   "h M" #'describe-mode))


(add-hook! 'dired-mode-hook #'dired-hide-details-mode)
