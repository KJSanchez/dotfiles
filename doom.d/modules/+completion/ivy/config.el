;;; +completion/ivy/config.el -*- lexical-binding: t; -*-

(map!
 :after ivy
 :map ivy-minibuffer-map
 "M-n" #'+ivy/woccur
 "," #'ivy-next-line
 "<" #'ivy-previous-line)

