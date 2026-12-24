;;; init.el -*- lexical-binding: t; -*-

(doom! :completion
       vertico
       corfu
       :ui
       doom        
       dashboard    
       hl-todo       
       indent-guides  
       modeline
       neotree         
       ophints          
       (popup +all)   
       treemacs         
       vc-gutter         
       vi-tilde-fringe   
       workspaces       

       :editor
       parinfer
       (evil +everywhere)
       file-templates  
       fold           
       (format +onsave)
       word-wrap     

       :emacs
       (dired +dirvish)
       electric     
       vc          

       :checkers
       (syntax +childframe +flymake)

       :tools
       tree-sitter
       direnv        
       (docker +kubernetes)
       (eval +overlay)
       lookup        
       (lsp +eglot +eldoc-box)
       (magit +toolbelt)

       :os
       (:if IS-MAC macos)  

       :lang
       emacs-lisp
       (json +tree-sitter)
       (javascript +lsp +tree-sitter)
       (python +pyenv +lsp +pyright +poetry)
       sh
       (web +lsp +tree-sitter)
       (yaml +lsp +tree-sitter)
       (markdown +grip)

       (rust +lsp)
       (cc +lsp +tree-sitter)
       :config
       (default +bindings +smartparens)

       :+ai
       agents

       :+checkers
       syntax

       :+completion
       ivy
       vertico

       :+config
       default

       :+core
       view
       org
       whick-key

       :+editor
       evil
       format
       ;; combobulate

       :+lang
       cc
       cucumber
       emacs-lisp
       markdown
       visual-basic
       python
       shell
       toml
       typescript
       yaml
       web

       :+tools
       direnv
       magit 
       treesit
       ;; pdf

       :+ui
       modeline
       dashboard
       tabs
       workspaces)
