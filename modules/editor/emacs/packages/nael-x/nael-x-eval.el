;;; nael-x-eval.el --- Inline #eval overlays and ElDoc messages for Nael  -*- lexical-binding: t; -*-

;; Copyright (C) 2026

;; Author: Yuan Wang
;; Keywords: languages, lean
;; Package-Requires: ((emacs "29.1") (nael "0.8.3"))

;;; Commentary:

;; Displays Lean `#eval', `#check', `#print', `#reduce', and `#synth' output
;; directly in `nael-mode' buffers:
;; - `nael-x-eval-overlay-mode': renders end-of-line overlays (` ⇒ ...') from
;;   LSP diagnostics published by `lake serve'.
;; - `nael-x-eldoc-messages': adds Lean messages at point to ElDoc (`C-h .').
;; - Commands to inspect (`nael-x-eval-show-at-point'), copy
;;   (`nael-x-eval-copy-at-point'), or insert (`nael-x-eval-insert-comment')
;;   evaluated output.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'nael)
(require 'nael-eglot)
(require 'nael-x-eglot)

(defgroup nael-x-eval nil
  "Display of `#eval' and Lean command output in `nael-mode'."
  :group 'nael-x
  :prefix "nael-x-eval-")

(defcustom nael-x-eval-overlay-commands
  '("#eval" "#check" "#print" "#reduce" "#synth" "#check_failure" "#guard_msgs")
  "Lean command prefixes that receive inline result overlays.
Set to `all' to show overlays for every informational diagnostic."
  :type '(choice (const :tag "All info diagnostics" all)
                 (repeat :tag "Command prefixes" string))
  :group 'nael-x-eval)

(defcustom nael-x-eval-overlay-prefix "  ⇒ "
  "Prefix string shown before inline `#eval' results."
  :type 'string
  :group 'nael-x-eval)

(defcustom nael-x-eval-overlay-max-width 80
  "Maximum character width of the first line shown in an inline overlay."
  :type 'integer
  :group 'nael-x-eval)

(defcustom nael-x-eval-eldoc-echo t
  "When non-nil, echo single-line `#eval' / info messages via ElDoc."
  :type 'boolean
  :group 'nael-x-eval)

(defface nael-x-eval-result-face
  '((t :inherit font-lock-comment-face :slant normal))
  "Face for inline `#eval' / `#check' result overlays."
  :group 'nael-x-eval)

(defface nael-x-eval-error-face
  '((t :inherit error))
  "Face for inline error overlays on `#eval' lines."
  :group 'nael-x-eval)

(defface nael-x-eval-badge-face
  '((t :inherit shadow :weight bold))
  "Face for multiline truncation badges like `[+3 lines]'."
  :group 'nael-x-eval)

;;;; Overlay rendering:

(defvar nael-x-eval-overlay-mode)

(defvar-local nael-x-eval--overlays nil
  "List of inline result overlays currently active in this buffer.")

(defun nael-x-eval--clear-overlays ()
  "Remove all `nael-x-eval' overlays from the current buffer."
  (mapc #'delete-overlay nael-x-eval--overlays)
  (setq nael-x-eval--overlays nil))

(defun nael-x-eval--line-command-p (line)
  "Return non-nil if 0-based LINE starts with a configured Lean command."
  (if (eq nael-x-eval-overlay-commands 'all)
      t
    (save-excursion
      (save-restriction
        (widen)
        (goto-char (point-min))
        (when (zerop (forward-line line))
          (skip-chars-forward " \t")
          (seq-some (lambda (cmd) (looking-at-p (regexp-quote cmd)))
                    nael-x-eval-overlay-commands))))))

(defun nael-x-eval--format-overlay-text (message severity)
  "Format diagnostic MESSAGE with LSP SEVERITY for an inline overlay."
  (let* ((trimmed (string-trim (or message "")))
         (lines (split-string trimmed "\n"))
         (first (car lines))
         (extra (1- (length lines)))
         (face (if (eql severity 1)
                   'nael-x-eval-error-face
                 'nael-x-eval-result-face))
         (truncated (if (> (length first) nael-x-eval-overlay-max-width)
                        (concat (substring first 0
                                           (max 1 (- nael-x-eval-overlay-max-width 1)))
                                "…")
                      first))
         (badge (when (> extra 0)
                  (propertize (format " [+%d line%s]" extra (if (= extra 1) "" "s"))
                              'face 'nael-x-eval-badge-face))))
    (propertize (concat nael-x-eval-overlay-prefix truncated (or badge ""))
                'face face
                'help-echo trimmed
                'mouse-face 'highlight)))

(defun nael-x-eval--line-end-pos (line)
  "Return the end-of-line buffer position for 0-based LINE, or nil."
  (save-excursion
    (save-restriction
      (widen)
      (goto-char (point-min))
      (when (zerop (forward-line line))
        (line-end-position)))))

(defun nael-x-eval--update-overlays (diagnostics)
  "Redraw inline `#eval' overlays in the current buffer from DIAGNOSTICS."
  (nael-x-eval--clear-overlays)
  (when nael-x-eval-overlay-mode
    ;; Group matching diagnostics by start line (0-based).
    (let ((by-line (make-hash-table :test #'eql)))
      (seq-doseq (diag diagnostics)
        (when (nael-x-eglot-diagnostic-visible-p diag)
          (let* ((severity (plist-get diag :severity))
                 (lines (nael-x-eglot-diagnostic-lines diag))
                 (start-line (car lines)))
            (when (and start-line
                       (or (eql severity 3) ; Information (#eval, #check, ...)
                           (and (eql severity 1)
                                (not (eq nael-x-eval-overlay-commands 'all))
                                (nael-x-eval--line-command-p start-line)))
                       (nael-x-eval--line-command-p start-line))
              (puthash start-line
                       (append (gethash start-line by-line) (list diag))
                       by-line)))))
      (maphash
       (lambda (line diags)
         (when-let* ((eol (nael-x-eval--line-end-pos line)))
           (let* ((combined-msg (mapconcat (lambda (d)
                                             (string-trim (or (plist-get d :message) "")))
                                           diags "\n"))
                  (severity (if (seq-some (lambda (d) (eql (plist-get d :severity) 1)) diags)
                                1 3))
                  (ov (make-overlay eol eol nil t nil)))
             (overlay-put ov 'nael-x-eval t)
             (overlay-put ov 'after-string
                          (nael-x-eval--format-overlay-text combined-msg severity))
             (overlay-put ov 'nael-x-eval-message combined-msg)
             (push ov nael-x-eval--overlays))))
       by-line))))

;;;###autoload
(define-minor-mode nael-x-eval-overlay-mode
  "Display inline overlays for Lean `#eval', `#check', `#print' output."
  :lighter " ⇒"
  :group 'nael-x-eval
  (if nael-x-eval-overlay-mode
      (progn
        (add-hook 'nael-x-eglot-diagnostics-functions
                  #'nael-x-eval--update-overlays nil t)
        (when nael-x-eglot-diagnostics
          (nael-x-eval--update-overlays nael-x-eglot-diagnostics)))
    (remove-hook 'nael-x-eglot-diagnostics-functions
                 #'nael-x-eval--update-overlays t)
    (nael-x-eval--clear-overlays)))

;;;; ElDoc integration:

(defun nael-x-eval--severity-label (severity)
  "Return a short label for LSP diagnostic SEVERITY."
  (pcase severity
    (1 "error")
    (2 "warning")
    (3 "info")
    (4 "hint")
    (_ "message")))

(defun nael-x-eval-eldoc-messages (cb &rest _)
  "ElDoc documentation function showing Lean messages/eval results at point.
Calls CB with formatted diagnostics overlapping the current line."
  (when-let* ((diags (nael-x-eglot-diagnostics-at-line)))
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
           (echo-str (if (and nael-x-eval-eldoc-echo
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

(defvar nael-x-eval-buffer-name "*nael-eval*"
  "Buffer name used by `nael-x-eval-show-at-point'.")

(defun nael-x-eval--messages-at-point ()
  "Return combined visible diagnostic message string at point, or nil."
  (when-let* ((diags (nael-x-eglot-diagnostics-at-line)))
    (mapconcat (lambda (d)
                 (string-trim (or (plist-get d :message) "")))
               diags "\n\n")))

;;;###autoload
(defun nael-x-eval-show-at-point ()
  "Display the full Lean `#eval' / diagnostic output at point in a buffer."
  (interactive)
  (let ((msg (nael-x-eval--messages-at-point)))
    (unless msg
      (user-error "No Lean message or #eval output on this line"))
    (let ((buf (get-buffer-create nael-x-eval-buffer-name)))
      (with-current-buffer buf
        (let ((inhibit-read-only t))
          (erase-buffer)
          (insert (nael-eglot-eldoc-fontify msg))
          (insert "\n")
          (goto-char (point-min)))
        (special-mode))
      (display-buffer buf))))

;;;###autoload
(defun nael-x-eval-copy-at-point ()
  "Copy the Lean `#eval' / diagnostic output at point to the kill ring."
  (interactive)
  (let ((msg (nael-x-eval--messages-at-point)))
    (unless msg
      (user-error "No Lean message or #eval output on this line"))
    (kill-new msg)
    (message "Copied Lean output (%d chars)" (length msg))))

;;;###autoload
(defun nael-x-eval-insert-comment ()
  "Insert the Lean `#eval' / diagnostic output at point as a comment below."
  (interactive)
  (let ((msg (nael-x-eval--messages-at-point)))
    (unless msg
      (user-error "No Lean message or #eval output on this line"))
    (save-excursion
      (end-of-line)
      (insert "\n")
      (if (string-match-p "\n" msg)
          (insert "/-\n" msg "\n-/")
        (insert "-- => " msg)))))

(provide 'nael-x-eval)

;;; nael-x-eval.el ends here
