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

(set-frame-parameter nil 'fullscreen 'maximized)
(load! "lib.el" doom-user-dir t)

(load! "lisp/tab-bar.el" doom-user-dir t)

(load! "modules/config/default.el" doom-user-dir t)
(load! "modules/ai/agents.el" doom-user-dir t)
(load! "modules/checkers/syntax.el" doom-user-dir t)
(load! "modules/completion/orderless.el" doom-user-dir t)
(load! "modules/editor/evil.el" doom-user-dir t)
(load! "modules/editor/format.el" doom-user-dir t)
(load! "modules/lang/cc.el" doom-user-dir t)
(load! "modules/lang/markdown.el" doom-user-dir t)
(load! "modules/lang/python.el" doom-user-dir t)
(load! "modules/lang/shell.el" doom-user-dir t)
(load! "modules/lang/toml.el" doom-user-dir t)
(load! "modules/lang/typescript.el" doom-user-dir t)
(load! "modules/lang/yaml.el" doom-user-dir t)
(load! "modules/tools/magit.el" doom-user-dir t)
(load! "modules/tools/treesit.el" doom-user-dir t)
(load! "modules/ui/modeline.el" doom-user-dir t)
(load! "modules/ui/tabs.el" doom-user-dir t)
(load! "modules/ui/workspaces.el" doom-user-dir t)


(set-popup-rule! '(major-mode . helpful-mode) :height .5 :select t)
(set-popup-rule! '(major-mode . help-mode) :height .5 :select t)
(set-popup-rule! '(major-mode . imenu-list-major-mode) :side 'right :width 50 :select t)
(set-popup-rule! '(major-mode . compilation-mode) :select nil :width .5 :side 'right)

(add-to-list 'auto-mode-alist '("\\.ignore\\'" . gitignore-mode))

(map!
 :leader
 :desc "find-function-on-key"
 "f F" #'find-function-on-key)

;; TODO: SPC p F should get or create a workspace for the file.


;; (use-package doom-lib
;;   :config
;;   (map!
;;    :leader
;;    "p F" (defun +doom/find-file-in-other-project ()
;;            (call-interactively #'doom/find-file-in-other-project)
;;            (++workspace/new))))

(map!
 :leader
 "h h" #'+popup/restore)

(map!
 :leader
 :desc "delete frame"
 "q f" #'delete-frame)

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
 :after ivy
 :map ivy-minibuffer-map
 "M-n" #'+ivy/woccur
 "," #'ivy-next-line
 "<" #'ivy-previous-line)

(use-package pdf-tools
  :defer t
  :mode ("\\.pdf\\'" . pdf-tools-mode)
  :custom
  (pdf-view-display-size 'fit-height))

;; TODO: this shouldn't hook into direnv-mode.
(use-package! direnv
  :config
  (add-hook! 'direnv-mode-hook 
    (defun direnv-allow--onsave ()
      (add-hook! 'after-save-hook :local #'direnv-allow))))

(use-package! view
  :config
  (map! :map view-mode-map
        "ESC" nil
        "j" #'View-scroll-line-forward
        "k" #'View-scroll-line-backward
        "G" #'View-scroll-to-buffer-end
        "q" nil
        "e" nil))

(load! "modules/completion/orderless.el" doom-user-dir t)

(use-package! restclient
  :defer t
  :config
  (map! :map restclient-mode-map
        :localleader
        :desc "restclient-http-send-current-stay-in-window"
        "e" #'restclient-http-send-current-stay-in-window))

;; (use-package refactor
;;   :config
;;   refactor)

(use-package! eldoc
  :defer t
  :config
  (remove-hook 'eldoc-display-functions #'eldoc-display-in-echo-area))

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



(map!
 :when (modulep! :editor evil)
 :leader
 :desc "Switch to last buffer"
 "l" #'evil-switch-to-windows-last-buffer)


(map!
 :leader
 "c x"
 #'+default/diagnostics)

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
 :desc "global flycheck mode"
 "t z" #'global-flycheck-mode)

(map!
 :when (modulep! :completion ivy)
 :leader
 :desc "compile"
 "c C" #'+ivy/compile)

(map!
 :leader
 "s m" #'+default/search-project-for-symbol-at-point)

(map! :leader
      :desc "recompile"
      "c c" #'recompile)

(map!
 :when (modulep! :tools make)
 :leader
 :desc "+make/run"
 "c r" #'+make/run
 :desc "+make/run-last"
 "c l" #'+make/run-last)

(map! :leader "w o" #'delete-other-windows)

(map!
 :map compilation-mode-map
 :n "q" #'quit-window)

(map! :leader
      :desc "global visual line mode"
      "t w" #'global-visual-line-mode)

;; (add-hook! 'doom-init-ui-hook
;;   (defun ++doom-init-ui ()
;;     (setopt doom-font (font-spec :family "Fira Code" :weight 'medium :size 13))
;;     (setopt doom-theme 'doom-spacegrey)
;;     (call-interactively #'doom/reload-theme)))

;; TODO: figure out how to get these to fire after the ui has loaded.
(setopt doom-font (font-spec :family "Fira Code" :weight 'medium :size 13))
(setopt doom-theme 'doom-spacegrey)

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

(use-package! jinja2-mode
  :defer t
  :mode ("\\.html" . jinja2-mode))

(use-package! projectile
  :defer t
  :custom
  (projectile-project-search-path '("~/codez/" "~/open-source/")))

(use-package! neotree
  :defer t
  :custom
  (neo-show-hidden-files nil))

;; TODO set a smaller font in the imenu buffer.
;; Key mapping to
;; accept keystroke
;; take thing it's bound to
;; then switch to config.el in popup buffer
;; then populate a map! snippet with the keybinding
;; key switch to

(use-package! kubernetes
  :defer t
  :config nil)

(use-package! rainbow-mode
  :hook (typescript-ts-mode . rainbow-mode))

;; Pretty sure this did nothing to begin with.
;; (use-package! typescript-mode
;;   :mode ("tailwind.config.ts" . typescript-mode))

(map!
 :map wgrep-mode-map
 "M-n" (cmd!
        (evil-ex (format "%%s/%s" (ivy-state-text ivy-last)))))

(map!
 :leader
 "t F" #'toggle-frame-maximized)

;; TODO: add stuff for flycheck.
;; TODO: figure out how to have project-wide *problems* buffer, akin to vscode.
;; Create a work flow where I can have a dedicated frame for problems.
;; Have SPC-c-x switch the frame with the *problems* buffer if it exists,
;; otherwise use the standard popup.
;;
;; (after! flycheck
;;   (map! :mode flycheck-error-list-mode-map))

;; TODO: need a way to show all active workspaces. Maybe using tab-bar, centaur,
;; or in the minibuffer.
;;
;; Relevant functions
;; (+workspace/display)

