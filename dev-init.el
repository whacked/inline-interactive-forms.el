(setq user-emacs-directory (file-truename "~/.emacs.d/"))
(setq-default inhibit-splash-screen t)

(require 'package)
(add-to-list 'package-archives '("melpa" . "https://melpa.org/packages/") t)
(package-initialize)

(require 'use-package)
(setq use-package-always-ensure t)

(message "Dev environment loaded")

;; Load local library components
(load-file (expand-file-name "json-schema-form.el" default-directory))

