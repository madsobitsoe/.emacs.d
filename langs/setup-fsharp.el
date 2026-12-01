;; Keybindings active in fsharp-mode (via eglot/xref):
;;   C-c C-r  eglot-rename          Rename symbol at point
;;   M-.      xref-find-definitions Go to definition
;;   M-,      xref-go-back          Jump back after M-.
;;   M-?      xref-find-references  Find all references
;;   C-h .    eldoc-doc-buffer      Show documentation
;;   C-c C-z  fsharp-show-subshell  Open F# Interactive (dotnet fsi)
;;   C-c C-r is rebound from fsharp-eval-region; use C-c C-e for phrase eval.
;;
;; External requirements (install once):
;;   brew install dotnet
;; fsautocomplete is installed automatically by eglot-fsharp on first use.

;; Homebrew's dotnet lives outside the default location, so the
;; fsautocomplete apphost can't find the runtime without DOTNET_ROOT.
(let ((root "/opt/homebrew/opt/dotnet/libexec"))
  (when (and (not (getenv "DOTNET_ROOT")) (file-directory-p root))
    (setenv "DOTNET_ROOT" root)))

(use-package fsharp-mode
  :mode "\\.fs[iylx]?\\'"
  :bind (:map fsharp-mode-map
              ("C-c C-r" . eglot-rename))
  :hook (fsharp-mode . eglot-ensure))

(use-package eglot-fsharp
  :after fsharp-mode)
