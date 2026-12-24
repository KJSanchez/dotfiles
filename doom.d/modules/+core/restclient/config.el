;;; doom.d/modules/+core/view/restclient.el -*- lexical-binding: t; -*-


(use-package! restclient
  :defer t
  :config
  (map! :map restclient-mode-map
        :localleader
        :desc "restclient-http-send-current-stay-in-window"
        "e" #'restclient-http-send-current-stay-in-window))

