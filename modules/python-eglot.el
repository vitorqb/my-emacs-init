;; -*- lexical-binding: t; -*-
(require 'eldoc)
(require 'my-mise)
(emacs-init-load-module-eglot)

;; For jinaj2 template engine
(use-package jinja2-mode :ensure)

;; Use python-treesit mode
(if (treesit-language-available-p 'python)
    (add-to-list 'major-mode-remap-alist '(python-mode . python-ts-mode))
  (warn "No treesit grammar found for Python!"))

;; Try to find and use `mise tlsp` if available
(defun my-eglot-python-run-lsp (interactive project)
  (let ((default-directory (or (project-root project) default-directory)))
    (if (my/mise/has-task? "tlsp")
        '("mise" "run" "tlsp")
      '("mise" "exec" "node@latest" "npm:pyright@latest" "--" "pyright-langserver" "--stdio"))))

;; Snippets S2
(dolist (mode '(python-mode-hook python-ts-mode-hook))
  (add-hook mode #'yas-minor-mode-on))

(add-to-list 'eglot-server-programs
             (cons '(python-mode python-ts-mode) #'my-eglot-python-run-lsp))
