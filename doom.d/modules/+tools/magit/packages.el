;; -*- no-byte-compile: t; -*-
;;; doom.d/modules/+tools/magit/packages.el


(when (modulep! :+tools magit +toolbelt)
  (package! magit-git-toolbelt :disable (unless (modulep! :tools magit))
    :recipe (:local-repo "/Users/kesanchez/codez/magit-git-toolbelt")))

