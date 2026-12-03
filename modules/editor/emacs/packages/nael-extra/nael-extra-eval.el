;;; nael-extra-eval.el --- Inline #eval overlays and ElDoc messages for Nael  -*- lexical-binding: t; -*-

;; Copyright (C) 2026

;; Author: Yuan Wang
;; Keywords: languages, lean
;; Package-Requires: ((emacs "29.1") (nael "0.8.3"))

;;; Commentary:

;; Displays Lean `#eval', `#check', `#print', `#reduce', and `#synth' output
;; directly in `nael-mode' buffers:
;; - `nael-extra-eval-overlay-mode': renders end-of-line overlays (` ⇒ ...') from
;;   LSP diagnostics published by `lake serve'.
;; - `nael-extra-eldoc-messages': adds Lean messages at point to ElDoc (`C-h .').
;; - Commands to inspect (`nael-extra-eval-show-at-point'), copy
;;   (`nael-extra-eval-copy-at-point'), or insert (`nael-extra-eval-insert-comment')
;;   evaluated output.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'nael)
(require 'nael-eglot)
(require 'nael-extra-eglot)

(defgroup nael-extra-eval nil
  "Display of `#eval' and Lean command output in `nael-mode'."
  :group 'nael-extra
  :prefix "nael-extra-eval-")

(defcustom nael-extra-eval-overlay-commands
  '("#eval" "#check" "#print" "#reduce" "#synth" "#check_failure" "#guard_msgs")
  "Lean command prefixes that receive inline result overlays.
Set to `all' to show overlays for every informational diagnostic."
  :type '(choice (const :tag "All info diagnostics" all)
                 (repeat :tag "Command prefixes" string))
  :group 'nael-extra-eval)

(defcustom nael-extra-eval-overlay-prefix "  ⇒ "
  "Prefix string shown before inline `#eval' results."
  :type 'string
  :group 'nael-extra-eval)

(defcustom nael-extra-eval-overlay-max-width 80
  "Maximum character width of the first line shown in an inline overlay."
  :type 'integer
  :group 'nael-extra-eval)

(defcustom nael-extra-eval-eldoc-echo t
  "When non-nil, echo single-line `#eval' / info messages via ElDoc."
  :type 'boolean
  :group 'nael-extra-eval)

(defface nael-extra-eval-result-face
  '((t :inherit font-lock-comment-face :slant normal))
  "Face for inline `#eval' / `#check' result overlays."
  :group 'nael-extra-eval)

(defface nael-extra-eval-error-face
  '((t :inherit error))
  "Face for inline error overlays on `#eval' lines."
  :group 'nael-extra-eval)

(defface nael-extra-eval-badge-face
  '((t :inherit shadow :weight bold))
  "Face for multiline truncation badges like `[+3 lines]'."
  :group 'nael-extra-eval)

;;;; Overlay rendering:

(defvar nael-extra-eval-overlay-mode)

(defvar-local nael-extra-eval--overlays nil
  "List of inline result overlays currently active in this buffer.")

(defun nael-extra-eval--clear-overlays ()
  "Remove all `nael-extra-eval' overlays from the current buffer."
  (mapc #'delete-overlay nael-extra-eval--overlays)
  (setq nael-extra-eval--overlays nil))

(defun nael-extra-eval--line-command-p (line)
  "Return non-nil if 0-based LINE starts with a configured Lean command."
  (if (eq nael-extra-eval-overlay-commands 'all)
      t
    (save-excursion
      (save-restriction
        (widen)
        (goto-char (point-min))
        (when (zerop (forward-line line))
          (skip-chars-forward " \t")
          (seq-some (lambda (cmd) (looking-at-p (regexp-quote cmd)))
                    nael-extra-eval-overlay-commands))))))

(defun nael-extra-eval--format-overlay-text (message severity)
  "Format diagnostic MESSAGE with LSP SEVERITY for an inline overlay."
  (let* ((trimmed (string-trim (or message "")))
         (lines (split-string trimmed "\n"))
         (first (car lines))
         (extra (1- (length lines)))
         (face (if (eql severity 1)
                   'nael-extra-eval-error-face
                 'nael-extra-eval-result-face))
         (truncated (if (> (length first) nael-extra-eval-overlay-max-width)
                        (concat (substring first 0
                                           (max 1 (- nael-extra-eval-overlay-max-width 1)))
                                "…")
                      first))
         (badge (when (> extra 0)
                  (propertize (format " [+%d line%s]" extra (if (= extra 1) "" "s"))
                              'face 'nael-extra-eval-badge-face))))
    (propertize (concat nael-extra-eval-overlay-prefix truncated (or badge ""))
                'face face
                'help-echo trimmed
                'mouse-face 'highlight)))

(defun nael-extra-eval--line-end-pos (line)
  "Return the end-of-line buffer position for 0-based LINE, or nil."
  (save-excursion
    (save-restriction
      (widen)
      (goto-char (point-min))
      (when (zerop (forward-line line))
        (line-end-position)))))

(defun nael-extra-eval--update-overlays (diagnostics)
  "Redraw inline `#eval' overlays in the current buffer from DIAGNOSTICS."
  (nael-extra-eval--clear-overlays)
  (when nael-extra-eval-overlay-mode
    ;; Group matching diagnostics by start line (0-based).
    (let ((by-line (make-hash-table :test #'eql)))
      (seq-doseq (diag diagnostics)
        (when (nael-extra-eglot-diagnostic-visible-p diag)
          (let* ((severity (plist-get diag :severity))
                 (lines (nael-extra-eglot-diagnostic-lines diag))
                 (start-line (car lines)))
            (when (and start-line
                       (or (eql severity 3) ; Information (#eval, #check, ...)
                           (and (eql severity 1)
                                (not (eq nael-extra-eval-overlay-commands 'all))
                                (nael-extra-eval--line-command-p start-line)))
                       (nael-extra-eval--line-command-p start-line))
              (puthash start-line
                       (append (gethash start-line by-line) (list diag))
                       by-line)))))
      (maphash
       (lambda (line diags)
         (when-let* ((eol (nael-extra-eval--line-end-pos line)))
           (let* ((combined-msg (mapconcat (lambda (d)
                                             (string-trim (or (plist-get d :message) "")))
                                           diags "\n"))
                  (severity (if (seq-some (lambda (d) (eql (plist-get d :severity) 1)) diags)
                                1 3))
                  (ov (make-overlay eol eol nil t nil)))
             (overlay-put ov 'nael-extra-eval t)
             (overlay-put ov 'after-string
                          (nael-extra-eval--format-overlay-text combined-msg severity))
             (overlay-put ov 'nael-extra-eval-message combined-msg)
             (push ov nael-extra-eval--overlays))))
       by-line))))

;;;###autoload
(define-minor-mode nael-extra-eval-overlay-mode
  "Display inline overlays for Lean `#eval', `#check', `#print' output."
  :lighter " ⇒"
  :group 'nael-extra-eval
  (if nael-extra-eval-overlay-mode
      (progn
        (add-hook 'nael-extra-eglot-diagnostics-functions
                  #'nael-extra-eval--update-overlays nil t)
        (when nael-extra-eglot-diagnostics
          (nael-extra-eval--update-overlays nael-extra-eglot-diagnostics)))
    (remove-hook 'nael-extra-eglot-diagnostics-functions
                 #'nael-extra-eval--update-overlays t)
    (nael-extra-eval--clear-overlays)))

;;;; ElDoc integration:

(defun nael-extra-eval--severity-label (severity)
  "Return a short label for LSP diagnostic SEVERITY."
  (pcase severity
    (1 "error")
    (2 "warning")
    (3 "info")
    (4 "hint")
    (_ "message")))

(defun nael-extra-eval-eldoc-messages (cb &rest _)
  "ElDoc documentation function showing Lean messages/eval results at point.
Calls CB with formatted diagnostics overlapping the current line."
  (when-let* ((diags (nael-extra-eglot-diagnostics-at-line)))
    (let* ((formatted
            (mapconcat
             (lambda (d)
               (let* ((msg (string-trim (or (plist-get d :message) "")))
                      (sev (plist-get d :severity))
                      (body (if (eql sev 3)
                                (nael-eglot-eldoc-fontify msg)
                              msg)))
                 (replace-regexp-in-string "^" "  " body)))
             diags "\n\n"))
           (first-msg (string-trim (or (plist-get (car diags) :message) "")))
           (first-sev (plist-get (car diags) :severity))
           (echo-str (if (and nael-extra-eval-eldoc-echo
                              (eql first-sev 3)
                              (not (string-match-p "\n" first-msg)))
                         (concat "⇒ " first-msg)
                       'skip)))
      (funcall cb
               (concat (propertize "Messages:\n" 'face 'nael-eglot-eldoc-header)
                       "\n" formatted)
               :echo echo-str)))
  nil)

;;;; Interactive inspection commands:

(defvar nael-extra-eval-buffer-name "*nael-eval*"
  "Buffer name used by `nael-extra-eval-show-at-point'.")

(defun nael-extra-eval--messages-at-point ()
  "Return combined visible diagnostic message string at point, or nil."
  (when-let* ((diags (nael-extra-eglot-diagnostics-at-line)))
    (mapconcat (lambda (d)
                 (string-trim (or (plist-get d :message) "")))
               diags "\n\n")))

;;;###autoload
(defun nael-extra-eval-show-at-point ()
  "Display the full Lean `#eval' / diagnostic output at point in a buffer."
  (interactive)
  (let ((msg (nael-extra-eval--messages-at-point)))
    (unless msg
      (user-error "No Lean message or #eval output on this line"))
    (let ((buf (get-buffer-create nael-extra-eval-buffer-name)))
      (with-current-buffer buf
        (let ((inhibit-read-only t))
          (erase-buffer)
          (insert (nael-eglot-eldoc-fontify msg))
          (insert "\n")
          (goto-char (point-min)))
        (special-mode))
      (display-buffer buf))))

;;;###autoload
(defun nael-extra-eval-copy-at-point ()
  "Copy the Lean `#eval' / diagnostic output at point to the kill ring."
  (interactive)
  (let ((msg (nael-extra-eval--messages-at-point)))
    (unless msg
      (user-error "No Lean message or #eval output on this line"))
    (kill-new msg)
    (message "Copied Lean output (%d chars)" (length msg))))

;;;###autoload
(defun nael-extra-eval-insert-comment ()
  "Insert the Lean `#eval' / diagnostic output at point as a comment below."
  (interactive)
  (let ((msg (nael-extra-eval--messages-at-point)))
    (unless msg
      (user-error "No Lean message or #eval output on this line"))
    (save-excursion
      (end-of-line)
      (insert "\n")
      (if (string-match-p "\n" msg)
          (insert "/-\n" msg "\n-/")
        (insert "-- => " msg)))))

(provide 'nael-extra-eval)

;;; nael-extra-eval.el ends here
