;; Requires `roc' on PATH (nightly, for experimental-lsp).
;; M-. definitions, M-? references, C-h . docs — all via eglot/xref.

(define-derived-mode roc-mode prog-mode "Roc"
  "Bare major mode for Roc; the LSP does the real work."
  (setq-local comment-start "# " comment-end ""))

(add-to-list 'auto-mode-alist '("\\.roc\\'" . roc-mode))
(add-hook 'roc-mode-hook #'eglot-ensure)

(with-eval-after-load 'eglot
  (add-to-list 'eglot-server-programs
               '(roc-mode . ("roc" "experimental-lsp"))))
