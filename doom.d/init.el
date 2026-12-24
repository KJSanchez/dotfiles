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
       docker
       (eval +overlay)
       lookup        
       (lsp +eglot)
       magit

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

       ;; Local modules ($DOOMDIR/modules). Kept last so they load after
       ;; Doom's built-in modules and can override their settings.
       :+ai
       agents

       :+checkers
       syntax

       :+completion
       ivy
       vertico

       :+config
       default

       :+editor
       evil
       format
       combobulate

       :+lang
       cc
       cucumber
       markdown
       visual-basic
       python
       shell
       toml
       typescript
       yaml

       :+tools
       direnv
       (magit +toolbelt)
       treesit

       :+ui
       modeline
       tabs
       workspaces)
