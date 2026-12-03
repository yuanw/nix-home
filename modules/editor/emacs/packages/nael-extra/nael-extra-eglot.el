;;; nael-extra-eglot.el --- Extended Eglot support for Nael  -*- lexical-binding: t; -*-

;; Copyright (C) 2026

;; Author: Yuan Wang
;; Keywords: languages, lean
;; Package-Requires: ((emacs "29.1") (nael "0.8.3"))

;;; Commentary:

;; Core Eglot transport layer for `nael-extra'.
;;
;; Subclasses `eglot-lsp-server' as `nael-extra-eglot-server' so Lean-specific
;; LSP extensions are cleanly scoped to Lean servers:
;; - Captures `textDocument/publishDiagnostics' (filtering `:isSilent' out of
;;   Flymake) and dispatches buffer-local and URI-level hooks.
;; - Captures `$/lean/fileProgress' and dispatches buffer-local and URI-level
;;   hooks (supporting both real buffers and virtual REPL documents).
;; - Handles `workspace/semanticTokens/refresh' and `workspace/inlayHint/refresh'.
;; - Injects `dependencyBuildMode' on `textDocument/didOpen' and provides
;;   `nael-extra-restart-file'.

;;; Code:

(require 'cl-lib)
(require 'eglot)
(require 'jsonrpc)
(require 'seq)
(require 'nael)
(require 'nael-eglot)

(defgroup nael-extra-eglot nil
  "Extended Eglot integration for `nael-mode'."
  :group 'nael-extra
  :group 'eglot
  :prefix "nael-extra-eglot-")

;;;; Server class and registration:

(defclass nael-extra-eglot-server (eglot-lsp-server) ()
  :documentation "Eglot server class for the Lean 4 language server.")

(defun nael-extra-eglot-install ()
  "Register `nael-extra-eglot-server' in `eglot-server-programs' for `nael-mode'."
  (setq eglot-server-programs
        (cl-remove 'nael-mode eglot-server-programs :key #'car))
  (add-to-list 'eglot-server-programs
               (cons 'nael-mode
                     (lambda (&optional _interactive _project)
                       (cons 'nael-extra-eglot-server nael-eglot-contact)))))

;;;; Capabilities and initialization options:

(defcustom nael-extra-eglot-rpc-wire-format "v1"
  "RPC wire format advertised to Lean servers (\"v1\" for Lean 4.30+)."
  :type 'string
  :group 'nael-extra-eglot)

(cl-defmethod eglot-client-capabilities :around ((_server nael-extra-eglot-server))
  "Advertise Lean-specific client capabilities."
  (append (cl-call-next-method)
          (list :lean (list :rpcWireFormat nael-extra-eglot-rpc-wire-format
                            :silentDiagnosticSupport t))))

;;;; URI / buffer helpers:

(defun nael-extra-eglot-uri-to-path (uri)
  "Convert LSP URI to a local file path."
  (if (fboundp 'eglot-uri-to-path)
      (eglot-uri-to-path uri)
    (with-suppressed-warnings ((obsolete eglot--uri-to-path))
      (eglot--uri-to-path uri))))

(defun nael-extra-eglot-path-to-uri (path)
  "Convert local file PATH to an LSP URI."
  (if (fboundp 'eglot-path-to-uri)
      (eglot-path-to-uri path)
    (with-suppressed-warnings ((obsolete eglot--path-to-uri))
      (eglot--path-to-uri path))))

(defun nael-extra-eglot-uri-buffer (uri)
  "Return the live buffer visiting URI, or nil."
  (when-let* ((path (ignore-errors (nael-extra-eglot-uri-to-path uri))))
    (find-buffer-visiting path)))

;;;; Diagnostics and file progress state & hooks:

(defvar-local nael-extra-eglot-diagnostics nil
  "Latest raw LSP diagnostics vector published for the current buffer.
Includes silent diagnostics filtered from Flymake.")

(defvar nael-extra-eglot-diagnostics-functions nil
  "Abnormal hook run in a Lean buffer when diagnostics are published.
Each function is called with the raw DIAGNOSTICS vector.")

(defvar nael-extra-eglot-uri-diagnostics-functions nil
  "Abnormal hook run whenever diagnostics are published for any URI.
Each function is called with (SERVER URI DIAGNOSTICS).
Used by virtual-document clients such as `nael-extra-repl'.")

(defvar nael-extra-eglot--uri-diagnostics (make-hash-table :test #'equal)
  "Map from document URI string to latest raw diagnostics vector.")

(defvar-local nael-extra-eglot-file-progress nil
  "Latest `processing' vector from `$/lean/fileProgress' for this buffer.")

(defvar nael-extra-eglot-file-progress-functions nil
  "Abnormal hook run in a Lean buffer when `$/lean/fileProgress' arrives.
Each function is called with the PROCESSING vector.")

(defvar nael-extra-eglot-uri-file-progress-functions nil
  "Abnormal hook run whenever `$/lean/fileProgress' arrives for any URI.
Each function is called with (SERVER URI PROCESSING).
Used by virtual-document clients such as `nael-extra-repl'.")

(defvar nael-extra-eglot--uri-progress (make-hash-table :test #'equal)
  "Map from document URI string to latest `processing' vector.")

(cl-defmethod eglot-handle-notification :around
  ((server nael-extra-eglot-server)
   (method (eql textDocument/publishDiagnostics))
   &rest args &key uri diagnostics &allow-other-keys)
  "Capture raw DIAGNOSTICS, filter silent ones from Flymake, and run hooks."
  (let ((visible (seq-into
                  (seq-remove (lambda (diag)
                                (eq (plist-get diag :isSilent) t))
                              diagnostics)
                  'vector)))
    (apply #'cl-call-next-method server method
           (plist-put (copy-sequence args) :diagnostics visible))
    (puthash uri diagnostics nael-extra-eglot--uri-diagnostics)
    (when-let* ((buffer (nael-extra-eglot-uri-buffer uri)))
      (with-current-buffer buffer
        (setq nael-extra-eglot-diagnostics diagnostics)
        (run-hook-with-args 'nael-extra-eglot-diagnostics-functions diagnostics)))
    (run-hook-with-args 'nael-extra-eglot-uri-diagnostics-functions
                        server uri diagnostics)))

(cl-defmethod eglot-handle-notification
  ((server nael-extra-eglot-server)
   (_method (eql $/lean/fileProgress))
   &key textDocument processing &allow-other-keys)
  "Record PROCESSING ranges for TEXTDOCUMENT and run progress hooks."
  (let ((uri (plist-get textDocument :uri)))
    (puthash uri processing nael-extra-eglot--uri-progress)
    (when-let* ((buffer (nael-extra-eglot-uri-buffer uri)))
      (with-current-buffer buffer
        (setq nael-extra-eglot-file-progress processing)
        (run-hook-with-args 'nael-extra-eglot-file-progress-functions processing)))
    (run-hook-with-args 'nael-extra-eglot-uri-file-progress-functions
                        server uri processing)))

;;;; Diagnostic query helpers:

(defconst nael-extra-eglot-diagnostic-tags
  '((unsolved-goals . 1)
    (goals-accomplished . 2))
  "Lean diagnostic tag codes in `:leanTags'.")

(defun nael-extra-eglot-diagnostic-tag-p (diagnostic tag)
  "Return non-nil if DIAGNOSTIC has Lean TAG."
  (seq-contains-p (plist-get diagnostic :leanTags)
                  (alist-get tag nael-extra-eglot-diagnostic-tags)))

(defun nael-extra-eglot-diagnostic-lines (diagnostic &optional full)
  "Return (FIRST . LAST) 0-based line numbers for DIAGNOSTIC.
If FULL is non-nil, prefer `:fullRange' over `:range'."
  (let* ((range (or (and full (plist-get diagnostic :fullRange))
                    (plist-get diagnostic :range)))
         (start (plist-get range :start))
         (end (plist-get range :end))
         (first (plist-get start :line))
         (last (plist-get end :line)))
    (when (and (integerp first) (integerp last))
      (when (and (> last first) (eql (plist-get end :character) 0))
        (cl-decf last))
      (cons first last))))

(defun nael-extra-eglot-diagnostic-visible-p (diagnostic)
  "Return non-nil if DIAGNOSTIC is a user-visible (non-silent) message."
  (not (eq (plist-get diagnostic :isSilent) t)))

(defun nael-extra-eglot-diagnostics-at-line (&optional line diagnostics)
  "Return visible DIAGNOSTICS overlapping 0-based LINE.
LINE defaults to the line of point; DIAGNOSTICS defaults to
`nael-extra-eglot-diagnostics'."
  (let ((line (or line (1- (line-number-at-pos nil t))))
        (diags (or diagnostics nael-extra-eglot-diagnostics)))
    (seq-filter
     (lambda (diag)
       (and (nael-extra-eglot-diagnostic-visible-p diag)
            (when-let* ((lines (nael-extra-eglot-diagnostic-lines diag)))
              (<= (car lines) line (cdr lines)))))
     diags)))

(defun nael-extra-eglot-diagnostics-at-position (&optional line diagnostics include-accomplished)
  "Return DIAGNOSTICS whose `:fullRange' (or `:range') overlaps 0-based LINE.
LINE defaults to the line of point; DIAGNOSTICS defaults to
`nael-extra-eglot-diagnostics'.  When INCLUDE-ACCOMPLISHED is non-nil,
also include silent diagnostics tagged with `goals-accomplished'
\(matching VS Code's InfoView Messages pane)."
  (let ((line (or line (1- (line-number-at-pos nil t))))
        (diags (or diagnostics nael-extra-eglot-diagnostics)))
    (seq-filter
     (lambda (diag)
       (and (or (nael-extra-eglot-diagnostic-visible-p diag)
                (and include-accomplished
                     (nael-extra-eglot-diagnostic-tag-p diag 'goals-accomplished)))
            (when-let* ((lines (nael-extra-eglot-diagnostic-lines diag t)))
              (<= (car lines) line (cdr lines)))))
     diags)))

(defun nael-extra-eglot-visible-diagnostics (&optional diagnostics)
  "Return all non-silent DIAGNOSTICS (defaults to `nael-extra-eglot-diagnostics')."
  (seq-filter #'nael-extra-eglot-diagnostic-visible-p
              (or diagnostics nael-extra-eglot-diagnostics)))

(defun nael-extra-eglot-processing-range-p (processing start-line end-line)
  "Return non-nil if PROCESSING covers any line in [START-LINE, END-LINE]."
  (seq-some
   (lambda (item)
     (let* ((range (plist-get item :range))
            (s (plist-get (plist-get range :start) :line))
            (e (plist-get (plist-get range :end) :line)))
       (and (memql (plist-get item :kind) '(nil 1))
            (integerp s) (integerp e)
            (<= s end-line)
            (<= start-line e))))
   processing))

;;;; Semantic tokens & inlay hints refresh (from lena):

(defvar eglot-semantic-tokens-mode)
(defvar eglot--semtok-state)

(cl-defmethod eglot-handle-request
  ((server nael-extra-eglot-server) (_method (eql workspace/semanticTokens/refresh)))
  "Refresh semantic tokens in buffers managed by SERVER."
  (dolist (buffer (buffer-list))
    (with-current-buffer buffer
      (when (and (eglot-managed-p)
                 (eq (eglot-current-server) server)
                 (bound-and-true-p eglot-semantic-tokens-mode))
        (when (boundp 'eglot--semtok-state)
          (setq eglot--semtok-state nil))
        (save-restriction
          (widen)
          (font-lock-flush)))))
  nil)

(cl-defmethod eglot-handle-request
  ((_server nael-extra-eglot-server) (_method (eql workspace/inlayHint/refresh)))
  "Acknowledge `workspace/inlayHint/refresh' without error."
  nil)

;;;; Dependency building and file restart:

(defcustom nael-extra-eglot-build-dependencies nil
  "Whether opening a Lean file automatically builds outdated imports.
When nil, use `nael-extra-restart-file' to rebuild imports on demand."
  :type 'boolean
  :group 'nael-extra-eglot)

(defvar nael-extra-eglot--build-dependencies-once nil
  "Non-nil while `nael-extra-restart-file' is reopening a document.")

(defun nael-extra-eglot--dependency-build-mode ()
  "Return the `dependencyBuildMode' string for `textDocument/didOpen'."
  (cond (nael-extra-eglot-build-dependencies "always")
        (nael-extra-eglot--build-dependencies-once "once")
        (t "never")))

(cl-defmethod jsonrpc-connection-send :around
  ((server nael-extra-eglot-server) &rest args &key method params
   &allow-other-keys)
  "Inject `dependencyBuildMode' into `textDocument/didOpen' unless already set."
  (if (and (eq method :textDocument/didOpen)
           (not (plist-member params :dependencyBuildMode)))
      (apply #'cl-call-next-method server
             (plist-put (copy-sequence args) :params
                        (append params
                                (list :dependencyBuildMode
                                      (nael-extra-eglot--dependency-build-mode)))))
    (apply #'cl-call-next-method server args)))

;;;###autoload
(defun nael-extra-restart-file ()
  "Restart Lean's file worker for the current buffer, rebuilding stale imports."
  (interactive)
  (unless (eglot-managed-p)
    (user-error "Buffer is not managed by Eglot"))
  (eglot--signal-textDocument/didClose)
  (let ((nael-extra-eglot--build-dependencies-once t))
    (eglot--signal-textDocument/didOpen))
  (when (and (bound-and-true-p eglot-semantic-tokens-mode)
             (boundp 'eglot--semtok-state))
    (setq eglot--semtok-state nil)
    (save-restriction
      (widen)
      (font-lock-flush)))
  (message "nael-extra: restarted Lean file worker"))

(provide 'nael-extra-eglot)

;;; nael-extra-eglot.el ends here
