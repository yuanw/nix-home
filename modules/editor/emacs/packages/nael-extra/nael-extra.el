;;; nael-extra.el --- Extensions for Nael (#eval overlays, REPL, Eglot)  -*- lexical-binding: t; -*-

;; Copyright (C) 2026

;; Author: Yuan Wang
;; Keywords: languages, lean
;; Package-Requires: ((emacs "29.1") (nael "0.8.3"))
;; Version: 0.1.0

;;; Commentary:

;; Modular extension package for `nael-mode' (Lean 4 + Eglot):
;; - VS Code-style Lean InfoView with tactic state, goal diffs, expected
;;   type, and clickable messages (`nael-extra-infoview').
;; - Inline `#eval' / `#check' / `#print' / `#reduce' overlays and ElDoc
;;   message display (`nael-extra-eval').
;; - Interactive LSP-backed Lean 4 REPL and scratch buffer (`nael-extra-repl').
;; - Extended Eglot server class with diagnostics/progress hooks and
;;   `nael-extra-restart-file' (`nael-extra-eglot').
;;
;; Quick start:
;;   (add-to-list 'load-path "/path/to/nael-extra")
;;   (require 'nael-extra)
;;   (nael-extra-setup)

;;; Code:

(require 'nael)
(require 'nael-eglot)
(require 'nael-extra-eglot)
(require 'nael-extra-eval)
(require 'nael-extra-infoview)
(require 'nael-extra-repl)

(defgroup nael-extra nil
  "Extensions for `nael-mode'."
  :group 'nael
  :prefix "nael-extra-")

(defcustom nael-extra-enable-eval-overlays t
  "Whether `nael-extra-mode' enables `nael-extra-eval-overlay-mode' automatically."
  :type 'boolean
  :group 'nael-extra)

(defvar-keymap nael-extra-mode-map
  "C-c C-i" #'nael-extra-infoview-toggle
  "C-c C-p" #'nael-extra-infoview-toggle-pin
  "C-c C-v" #'nael-extra-eval-show-at-point
  "C-c C-w" #'nael-extra-eval-copy-at-point
  "C-c C-o" #'nael-extra-eval-overlay-mode
  "C-c C-z" #'nael-extra-repl
  "C-c C-s" #'nael-extra-scratch
  "C-c C-x" #'nael-extra-eval-region
  "C-M-x"   #'nael-extra-repl-send-defun
  "C-c C-r" #'nael-extra-restart-file)

(defun nael-extra--configure-eglot-managed ()
  "Hook for `eglot-managed-mode-hook' in `nael-mode' buffers."
  (when (derived-mode-p 'nael-mode)
    (add-hook 'eldoc-documentation-functions
              #'nael-extra-eval-eldoc-messages -70 'local)
    (nael-extra-infoview-refresh)))

;;;###autoload
(define-minor-mode nael-extra-mode
  "Extended Lean 4 IDE features for `nael-mode'."
  :lighter " NaelExtra"
  :keymap nael-extra-mode-map
  :group 'nael-extra
  (if nael-extra-mode
      (progn
        (when nael-extra-enable-eval-overlays
          (nael-extra-eval-overlay-mode 1))
        (nael-extra-infoview-enable-hooks)
        (add-hook 'eglot-managed-mode-hook
                  #'nael-extra--configure-eglot-managed nil t)
        (when (eglot-managed-p)
          (nael-extra--configure-eglot-managed)))
    (nael-extra-eval-overlay-mode -1)
    (nael-extra-infoview-disable-hooks)
    (remove-hook 'eglot-managed-mode-hook
                 #'nael-extra--configure-eglot-managed t)
    (remove-hook 'eldoc-documentation-functions
                 #'nael-extra-eval-eldoc-messages t)))

;;;###autoload
(defun nael-extra-setup ()
  "Install `nael-extra' Eglot support and enable `nael-extra-mode'."
  (interactive)
  (nael-extra-eglot-install)
  (add-hook 'nael-mode-hook #'nael-extra-mode)
  ;; Enable in any already-open `nael-mode' buffers.
  (dolist (buf (buffer-list))
    (with-current-buffer buf
      (when (derived-mode-p 'nael-mode)
        (nael-extra-mode 1)))))

(provide 'nael-extra)

;;; nael-extra.el ends here
