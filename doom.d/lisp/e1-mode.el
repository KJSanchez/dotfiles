;;; doom.d/lisp/e1-mode.el -*- lexical-binding: t; -*-

(defvar e1-name-map (make-hash-table :test 'equal))
"Map from JDE identifiers to human-readable names."

;; Example entry; add more with (puthash ID NAME e1-name-map).
(puthash "F4101" "Item Master" e1-name-map)

(defface e1-annotation-face
  '((t :inherit font-lock-builtin-face :underline t))
  "Face marking text that e1-mode has annotated.")

(defvar-local e1-mode--active-keywords nil)

(defun e1-mode--annotate (beg end)
  "Show the readable name for the JDE id between BEG and END."
  (let* ((id (buffer-substring-no-properties beg end))
         (name (gethash id e1-name-map)))
    (when name
      (remove-overlays beg end 'e1-mode t)
      (let ((ov (make-overlay beg end)))
        (overlay-put ov 'e1-mode t)
        (overlay-put ov 'display (propertize name 'face 'e1-annotation-face))
        (overlay-put ov 'help-echo (format "JDE id: %s" id))))))

(defun e1-mode--build-keywords ()
  "Return font-lock keywords matching every id in `e1-name-map'."
  (let (ids)
    (maphash (lambda (k _v) (push k ids)) e1-name-map)
    `((,(regexp-opt ids 'words)
       (0 (progn (e1-mode--annotate (match-beginning 0) (match-end 0))
                 nil))))))

(define-minor-mode e1-mode
  "Show readable names for JDE identifiers."
  :init-value nil
  (cond
   (e1-mode
    (setq e1-mode--active-keywords (e1-mode--build-keywords))
    (font-lock-add-keywords nil e1-mode--active-keywords 'append)
    (message "e1-mode enabled"))
   (t
    (font-lock-remove-keywords nil e1-mode--active-keywords)
    (setq e1-mode--active-keywords nil)
    (remove-overlays (point-min) (point-max) 'e1-mode t)
    (message "e1-mode disabled")))
  (font-lock-flush))
