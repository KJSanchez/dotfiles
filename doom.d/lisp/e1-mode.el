;;; doom.d/lisp/e1-mode.el -*- lexical-binding: t; -*-


(defconst e1-mode--keywords
  `((,(rx word-start "foo" word-end)
     (0 (progn
          (compose-region (match-beginning 0) (match-end 0) "bar")
          nil)))))

(define-minor-mode e1-mode
  "A minor mode for working with JDE's insane naming convention."
  :init-value nil
  (cond
   (e1-mode
    (font-lock-add-keywords nil e1-mode--keywords 'append)
    (message "e1-mode enabled"))
   (t
    (font-lock-remove-keywords nil e1-mode--keywords)
    (decompose-region (point-min) (point-max))
    (message "e1-mode disabled")))
  (font-lock-flush))
