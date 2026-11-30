;;; automode.el -- Set up the auto-mode-alist variable -*- lexical-binding: t -*-
;;
;;; Commentary:
;;
;;; Code:

(require 'treesit)

(declare-function pjones:sqlite-mode-open-file "../modes/sqlite-mode-conf")

;; Some modes that need a bit of help bootstrapping:
(autoload 'typst-ts-mode "typst-ts-mode")
(autoload 'nextflow-ts-mode "nextflow-mode")

(defun pjones:sqlite-mode-magic ()
  "File handler for SQLite files."
  (require 'sqlite-mode)
  (pjones:sqlite-mode-open-file))

(add-to-list 'auto-mode-alist '("\\.css\\.scss" . css-mode))
(add-to-list 'auto-mode-alist '("\\.epub\\'" . nov-mode))
(add-to-list 'auto-mode-alist '("\\.gemspec$" . ruby-mode))
(add-to-list 'auto-mode-alist '("\\.h$" . c++-ts-mode))
(add-to-list 'auto-mode-alist '("\\.irbrc$" . ruby-mode))
(add-to-list 'auto-mode-alist '("\\.jq$" . jq-mode))
(add-to-list 'auto-mode-alist '("\\.js$" . js2-mode))
(add-to-list 'auto-mode-alist '("\\.js\\.erb$" . js2-mode))
(add-to-list 'auto-mode-alist '("\\.lua$" . lua-ts-mode))
(add-to-list 'auto-mode-alist '("\\.markdown$" . markdown-mode))
(add-to-list 'auto-mode-alist '("\\.md$" . markdown-mode))
(add-to-list 'auto-mode-alist '("\\.mjs$" . js2-mode))
(add-to-list 'auto-mode-alist '("\\.nf" . nextflow-ts-mode))
(add-to-list 'auto-mode-alist '("\\.nix" . nix-ts-mode))
(add-to-list 'auto-mode-alist '("\\.org$" . org-mode))
(add-to-list 'auto-mode-alist '("\\.out$" . compilation-mode))
(add-to-list 'auto-mode-alist '("\\.rake$" . ruby-mode))
(add-to-list 'auto-mode-alist '("\\.ru$" . ruby-mode))
(add-to-list 'auto-mode-alist '("\\.svg$" . image-mode))
(add-to-list 'auto-mode-alist '("\\.typ" . typst-ts-mode))
(add-to-list 'auto-mode-alist '("\\.yaml$" . yaml-mode))
(add-to-list 'auto-mode-alist '("\\.yml$" . yaml-mode))
(add-to-list 'auto-mode-alist '("\\.zsh$" . sh-mode))
(add-to-list 'auto-mode-alist '("Capfile$" . ruby-mode))
(add-to-list 'auto-mode-alist '("Gemfile$" . ruby-mode))
(add-to-list 'auto-mode-alist '("Rakefile$" . ruby-mode))
(add-to-list 'auto-mode-alist '("tmp_.*\\.txt$" . markdown-mode))
(add-to-list 'magic-mode-alist '("SQLite format 3\x00" . pjones:sqlite-mode-magic))

;;; automode.el ends here
