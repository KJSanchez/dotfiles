;;; $DOOMDIR/config.el -*- lexical-binding: t; -*-

;; Whenever you reconfigure a package, make sure to wrap your config in an
;; `after!' block, otherwise Doom's defaults may override your settings. E.g.
;;
;;   (after! PACKAGE
;;     (setopt x y))
;;
;; The exceptions to this rule:
;;
;;   - Setting file/directory variables (like `org-directory')
;;   - Setting variables which explicitly tell you to set them before their
;;     package is loaded (see 'C-h v VARIABLE' to look up their documentation).
;;   - Setting doom variables (which start with 'doom-' or '+').
;;
;; Here are some additional functions/macros that will help you configure Doom.
;;
;; - `load!' for loading external *.el files relative to this one
;; - `use-package!' for configuring packages
;; - `after!' for running code after a package has loaded
;; - `add-load-path!' for adding directories to the `load-path', relative to
;;   this file. Emacs searches the `load-path' when you load packages with
;;   `require' or `use-package'.
;; - `map!' for binding new keys


(setopt global-visual-line-mode t)
(setopt initial-major-mode 'emacs-lisp-mode)
;; TODO: figure out how to get these to fire after the ui has loaded.
(setopt doom-font (font-spec :family "Fira Code" :weight 'medium :size 13))
(setopt doom-theme 'doom-spacegrey)

(add-load-path! (expand-file-name "lisp" doom-user-dir))

(set-frame-parameter nil 'fullscreen 'maximized)

(load! "lisp/lib.el" doom-user-dir t)

(map!
 :leader
 :n
 :desc "Browse .local"
 "s E" (cmd!
        (let
            ((default-directory (f-join doom-emacs-dir ".local/straight/repos")))
          (call-interactively #'+ivy/project-search-from-cwd)))
 :desc "Browse dotfiles"
 "f p" (cmd! (doom-project-find-file "~/codez/dotfiles")))

(map!
 :when (modulep! :editor evil)
 :leader
 "l" #'evil-switch-to-windows-last-buffer)

;; (map!
;;  :leader
;;  "c X"
;;  (defun ++default/diagnostics-other-frame ()
;;    (interactive)
;;    (let ((frame (make-frame)))
;;      (select-frame-set-input-focus frame)
;;      (+default/diagnostics))))

(map!
 :when (modulep! :checkers syntax)
 :leader
 "t z" #'global-flycheck-mode)

(map!
 :when (modulep! :completion ivy)
 :leader
 :desc "compile"
 "c C" #'+ivy/compile)

(map!
 :when (modulep! :tools make)
 :leader
 :desc "+make/run"
 "c r" #'+make/run
 "c l" #'+make/run-last)

(use-package! projectile
  :defer t
  :custom
  (projectile-project-search-path '("~/codez/" "~/open-source/")))

;; TODO set a smaller font in the imenu buffer.
;; Key mapping to
;; accept keystroke
;; take thing it's bound to
;; then switch to config.el in popup buffer
;; then populate a map! snippet with the keybinding
;; key switch to

(use-package! rainbow-mode
  :hook (typescript-ts-mode . rainbow-mode))

;; Pretty sure this did nothing to begin with.
;; (use-package! typescript-mode
;;   :mode ("tailwind.config.ts" . typescript-mode))

(map!
 :map wgrep-mode-map
 "M-n" (cmd!
        (evil-ex (format "%%s/%s" (ivy-state-text ivy-last)))))

;; TODO: need a way to show all active workspaces. Maybe using tab-bar, centaur,
;; or in the minibuffer.
;;
;; Relevant functions
;; (+workspace/display)

