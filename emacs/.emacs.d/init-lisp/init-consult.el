(use-package vertico
  :straight t
  :demand t
  :config
  (vertico-mode))

(use-package orderless
  :straight t
  :demand t
  :custom
  (completion-styles '(orderless basic))
  (completion-category-overrides '((file (styles partial-completion)))))

(use-package consult
  :straight t
  :defer t
  :bind
  (("C-c f g" . consult-ripgrep)
   ("C-c f f" . consult-find)
   :map isearch-mode-map
   ("C-l" . consult-line)))

(use-package embark
  :straight t
  :defer t)

(use-package marginalia
  :straight t
  :defer t)
