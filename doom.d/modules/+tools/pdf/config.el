;;; -*- lexical-binding: t; -*-


(use-package pdf-tools
  :defer t
  :mode ("\\.pdf\\'" . pdf-tools-mode)
  :custom
  (pdf-view-display-size 'fit-height))


