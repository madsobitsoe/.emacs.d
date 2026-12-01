;; Keybindings active in rust-ts-mode (via eglot/xref):
;;   C-c C-r  eglot-rename          Rename symbol at point
;;   M-.      xref-find-definitions Go to definition
;;   M-,      xref-go-back          Jump back after M-.
;;   M-?      xref-find-references  Find all references
;;   C-h .    eldoc-doc-buffer      Show documentation
;;
;; External requirements (install once):
;;   rustup component add rust-analyzer rustfmt clippy

(defun mads/rust-mode-setup ()
  ;; apheleia calls bare rustfmt, which ignores the edition in Cargo.toml;
  ;; rust-analyzer's formatter passes it through.
  (setq-local apheleia-inhibit t)
  (add-hook 'before-save-hook #'eglot-format-buffer nil t)
  ;; Same checks as `cargo clippy --all-targets --all-features'.
  (setq-local eglot-workspace-configuration
              '(:rust-analyzer (:check (:command "clippy" :allTargets t)
                                :cargo (:features "all"))))
  (eglot-ensure))

(use-package rust-ts-mode
  :ensure nil ;; built-in since Emacs 29
  :mode "\\.rs\\'"
  :bind (:map rust-ts-mode-map
              ("C-c C-r" . eglot-rename))
  :config
  (unless (treesit-language-available-p 'rust)
    (treesit-install-language-grammar 'rust))
  :hook
  (rust-ts-mode . mads/rust-mode-setup))
