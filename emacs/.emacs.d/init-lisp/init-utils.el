(use-package s
  :defer t
  :straight t)

(use-package f
  :defer t
  :straight t)

(use-package dash
  :defer t
  :straight t)

(use-package hydra
  :defer t
  :straight t)

(use-package compat
  :straight t
  :defer t)

(use-package flycheck
  :straight t
  :defer t)

(use-package unfill
  :straight t
  :defer t)

(use-package wgrep
  :straight t
  :defer t)

(use-package kkp
  :straight t
  :defer t
  :custom
  (kkp-restore-legacy-keys-around-subprocesses t)
  :hook (tty-setup . global-kkp-mode))
