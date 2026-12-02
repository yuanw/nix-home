;;; nael-x.el --- Extensions for Nael (#eval overlays, REPL, Eglot)  -*- lexical-binding: t; -*-

;; Copyright (C) 2026

;; Author: Yuan Wang
;; Keywords: languages, lean
;; Package-Requires: ((emacs "29.1") (nael "0.8.3"))
;; Version: 0.1.0

;;; Commentary:

;; Modular extension package for `nael-mode' (Lean 4 + Eglot):
;; - Inline `#eval' / `#check' / `#print' / `#reduce' overlays and ElDoc
;;   message display (`nael-x-eval').
;; - Interactive LSP-backed Lean 4 REPL and scratch buffer (`nael-x-repl').
;; - Extended Eglot server class with diagnostics/progress hooks and
;;   `nael-x-restart-file' (`nael-x-eglot').
;;
;; Quick start:
;;   (add-to-list 'load-path "/path/to/nael-x")
;;   (require 'nael-x)
;;   (nael-x-setup)

;;; Code:

(require 'nael)
(require 'nael-eglot)
(require 'nael-x-eglot)
(require 'nael-x-eval)
(require 'nael-x-repl)

(defgroup nael-x nil
  "Extensions for `nael-mode'."
  :group 'nael
  :prefix "nael-x-")

(defcustom nael-x-enable-eval-overlays t
  "Whether `nael-x-mode' enables `nael-x-eval-overlay-mode' automatically."
  :type 'boolean
  :group 'nael-x)

(defvar-keymap nael-x-mode-map
  "C-c C-v" #'nael-x-eval-show-at-point
  "C-c C-w" #'nael-x-eval-copy-at-point
  "C-c C-o" #'nael-x-eval-overlay-mode
  "C-c C-z" #'nael-x-repl
  "C-c C-s" #'nael-x-scratch
  "C-c C-x" #'nael-x-eval-region
  "C-M-x"   #'nael-x-repl-send-defun
  "C-c C-r" #'nael-x-restart-file)

(defun nael-x--configure-eglot-managed ()
  "Hook for `eglot-managed-mode-hook' in `nael-mode' buffers."
  (when (derived-mode-p 'nael-mode)
    (add-hook 'eldoc-documentation-functions
              #'nael-x-eval-eldoc-messages -70 'local)))

;;;###autoload
(define-minor-mode nael-x-mode
  "Extended Lean 4 IDE features for `nael-mode'."
  :lighter " NaelX"
  :keymap nael-x-mode-map
  :group 'nael-x
  (if nael-x-mode
      (progn
        (when nael-x-enable-eval-overlays
          (nael-x-eval-overlay-mode 1))
        (add-hook 'eglot-managed-mode-hook
                  #'nael-x--configure-eglot-managed nil t)
        (when (eglot-managed-p)
          (nael-x--configure-eglot-managed)))
    (nael-x-eval-overlay-mode -1)
    (remove-hook 'eglot-managed-mode-hook
                 #'nael-x--configure-eglot-managed t)
    (remove-hook 'eldoc-documentation-functions
                 #'nael-x-eval-eldoc-messages t)))

;;;###autoload
(defun nael-x-setup ()
  "Install `nael-x' Eglot server class and enable `nael-x-mode' in `nael-mode'."
  (interactive)
  (nael-x-eglot-install)
  (add-hook 'nael-mode-hook #'nael-x-mode)
  ;; Enable in any already-open `nael-mode' buffers.
  (dolist (buf (buffer-list))
    (with-current-buffer buf
      (when (derived-mode-p 'nael-mode)
        (nael-x-mode 1)))))

(provide 'nael-x)

;;; nael-x.el ends here
