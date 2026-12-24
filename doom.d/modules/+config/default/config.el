;;; +config/default/config.el -*- lexical-binding: t; -*-


(map!
 :leader
 "f y" #'+default/yank-buffer-path-relative-to-project
 "f Y" #'+default/yank-buffer-path)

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
   "h m" #'doom/describe-active-minor-mode)
  (map!
   :leader
   "h M" #'describe-mode))


(add-hook! 'dired-mode-hook #'dired-hide-details-mode)

(set-popup-rule! '(major-mode . helpful-mode) :height .5 :select t)
(set-popup-rule! '(major-mode . help-mode) :height .5 :select t)
(set-popup-rule! '(major-mode . imenu-list-major-mode) :side 'right :width 50 :select t)
(set-popup-rule! '(major-mode . compilation-mode) :select nil :width .5 :side 'right)

(add-to-list 'auto-mode-alist '("\\.ignore\\'" . gitignore-mode))

(map!
 :leader
 "h h" #'+popup/restore)

(map!
 :leader
 "q f" #'delete-frame)

(map!
 :leader
 "f F" #'find-function-on-key)


(map!
 :leader
 "c x"
 #'+default/diagnostics)

(map! :leader "w o" #'delete-other-windows)


(map!
 :map compilation-mode-map
 :n "q" #'quit-window)


(map!
 :leader
 "s m" #'+default/search-project-for-symbol-at-point)

(map! :leader
      :desc "recompile"
      "c c" #'recompile)

(map!
 :leader
 "t F" #'toggle-frame-maximized)

(map! :leader
      "t w" #'global-visual-line-mode)

