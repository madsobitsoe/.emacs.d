;; Keybindings active in typescript-ts-mode/tsx-ts-mode (via eglot/xref):
;;   C-c C-r  eglot-rename          Rename symbol at point
;;   M-.      xref-find-definitions Go to definition
;;   M-,      xref-go-back          Jump back after M-.
;;   M-?      xref-find-references  Find all references
;;   C-h .    eldoc-doc-buffer      Show documentation
;;
;; External requirements (install once):
;;   npm i -g typescript typescript-language-server

(defvar mads/ts-treesit-sources
  '((typescript "https://github.com/tree-sitter/tree-sitter-typescript" "master" "typescript/src")
    (tsx        "https://github.com/tree-sitter/tree-sitter-typescript" "master" "tsx/src"))
  "Tree-sitter grammar sources for TypeScript and TSX.")

(defun mads/ensure-ts-grammars ()
  "Install typescript and tsx tree-sitter grammars if missing."
  (dolist (entry mads/ts-treesit-sources)
    (add-to-list 'treesit-language-source-alist entry))
  (dolist (lang '(typescript tsx))
    (unless (treesit-language-available-p lang)
      (treesit-install-language-grammar lang))))

(defun mads/typescript-mode-setup ()
  "Configure TS/TSX buffer: tab-width and format on save."
  (setq tab-width 2)
  (add-hook 'before-save-hook #'eglot-format-buffer nil t))

(use-package typescript-ts-mode
  :ensure nil ;; built-in since Emacs 29
  :mode (("\\.ts\\'"  . typescript-ts-mode)
         ("\\.tsx\\'" . tsx-ts-mode))
  :bind (:map typescript-ts-mode-map
              ("C-c C-r" . eglot-rename)
              :map tsx-ts-mode-map
              ("C-c C-r" . eglot-rename))
  :init
  (mads/ensure-ts-grammars)
  :hook
  ((typescript-ts-mode tsx-ts-mode) . eglot-ensure)
  ((typescript-ts-mode tsx-ts-mode) . mads/typescript-mode-setup))

(with-eval-after-load 'eglot
  (add-to-list 'eglot-server-programs
               '((typescript-ts-mode tsx-ts-mode)
                 . ("typescript-language-server" "--stdio"))))
