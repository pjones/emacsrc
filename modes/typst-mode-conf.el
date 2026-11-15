;;; typst-mode-conf.el -- Settings for `typst-mode' -*- lexical-binding: t -*-
;;
;;; Commentary:
;;
;;; Code:

(require 'eglot)
(require 'typst-ts-mode)

(declare-function pjones:eglot-format-on-save "./eglot-conf.el")

(defun pjones:typst-mode-hook ()
  "Set up `typst-ts-mode'."
  (auto-fill-mode -1)
  (visual-line-mode)
  (eglot-ensure)
  (if (fboundp 'pjones:prog-mode-hook) (pjones:prog-mode-hook))
  (add-hook 'before-save-hook #'pjones:eglot-format-on-save nil t))

(custom-set-variables
 '(typst-ts-indent-offset 2)
 '(typst-ts-lsp-download-path "/dev/null")
 '(typst-ts-electric-return nil))

;; Ensure eglot can find the LSP server:
(add-to-list
 'eglot-server-programs
 '(((typst-ts-mode :language-id "typst")) . ("tinymist")))

(add-hook 'typst-ts-mode-hook #'pjones:typst-mode-hook)

;;; typst-mode-conf.el ends here
