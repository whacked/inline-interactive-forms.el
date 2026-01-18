(setq user-emacs-directory (file-truename "~/.emacs.d/"))
(setq-default inhibit-splash-screen t)

(require 'package)
(add-to-list 'package-archives '("melpa" . "https://melpa.org/packages/") t)
(package-initialize)

(require 'use-package)
(setq use-package-always-ensure t)

(message "Dev environment loaded")

;; Load local library components
(add-to-list 'load-path default-directory)
(require 'json-schema-utils)
(require 'json-schema-form)

;; Load vui.el from GitHub
(use-package vui
  :vc (:url "https://github.com/d12frosted/vui.el")
  :config
  (message "vui.el loaded successfully"))
