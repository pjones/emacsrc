;;; elisp-mode-conf.el -- Settings for `elisp-mode' -*- lexical-binding: t -*-
;;
;;; Commentary:
;;
;;; Code:

(require 'elisp-mode)

(defun pjones:elisp-mode-hook ()
  "Mode hook for `elisp-mode'."
  (remove-hook 'eldoc-documentation-functions 'elisp-eldoc-funcall t)
  (add-hook 'eldoc-documentation-functions 'elisp-eldoc-funcall-with-docstring t))

(custom-set-variables
 '(elisp-fontify-semantically t)
 '(elisp-flymake-byte-compile-load-path load-path)) ; Stupid default

(add-hook 'emacs-lisp-mode-hook #'pjones:elisp-mode-hook)

;;; elisp-mode-conf.el ends here
