;;; +lang/python/config.el -*- lexical-binding: t; -*-

(use-package! python-coverage
  :defer t
  :config
  (map!
   :map python-mode-map
   :localleader "c" nil)
  (map!
   :map python-mode-map
   :localleader
   :prefix ("t" . "test")
   :desc "toggle coverage overlay"
   "c" #'python-coverage-overlay-mode
   :desc "refresh coverage overlay"
   "r" #'python-coverage-overlay-refresh))

(use-package! python
  :defer t
  :mode ("poetry.lock" . conf-toml-mode))

(use-package! conda
  :disabled t
  :defer t
  :config
  (map!
   :map python-mode-map
   :localleader
   :prefix ("c" . "conda")
   :desc "activate environment"
   "a" #'conda-env-activate
   :desc "deactivate environment"
   "d" #'conda-env-deactivate
   :desc "list environments"
   "l" #'conda-env-list))
