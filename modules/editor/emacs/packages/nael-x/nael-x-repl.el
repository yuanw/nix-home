;;; nael-x-repl.el --- Lean 4 REPL and scratch buffer for Nael  -*- lexical-binding: t; -*-

;; Copyright (C) 2026

;; Author: Yuan Wang
;; Keywords: languages, lean
;; Package-Requires: ((emacs "29.1") (nael "0.8.3"))

;;; Commentary:

;; Provides an interactive Lean 4 REPL (`nael-x-repl') and project-aware
;; scratch buffer (`nael-x-scratch') built on top of `nael-x-eglot'.
;;
;; The default REPL backend reuses the project's running `lake serve` Eglot
;; server via a virtual document URI (`textDocument/didOpen' / `didChange').
;; Because Lean 4 caches elaboration snapshots per top-level command, prior
;; imports and definitions stay warm in memory and each new expression
;; evaluates incrementally.

;;; Code:

(require 'cl-lib)
(require 'comint)
(require 'jsonrpc)
(require 'project)
(require 'seq)
(require 'subr-x)
(require 'nael)
(require 'nael-eglot)
(require 'nael-x-eglot)
(require 'nael-x-eval)

(defgroup nael-x-repl nil
  "Interactive Lean 4 REPL for `nael-mode'."
  :group 'nael-x
  :prefix "nael-x-repl-")

(defcustom nael-x-repl-prompt "lean> "
  "Prompt string for `nael-x-repl-mode'."
  :type 'string
  :group 'nael-x-repl)

(defcustom nael-x-repl-settle-delay 0.05
  "Seconds to wait after fileProgress clears before reading diagnostics."
  :type 'number
  :group 'nael-x-repl)

(defcustom nael-x-repl-timeout 120
  "Maximum seconds to wait for a single REPL evaluation (allows Mathlib load)."
  :type 'number
  :group 'nael-x-repl)

;;;; Input classification:

(defconst nael-x-repl--declaration-regexp
  (rx string-start
      (* space)
      (or (seq (or "private" "protected" "noncomputable" "partial" "unsafe"
                   "local" "scoped" "def" "abbrev" "theorem" "lemma" "example"
                   "structure" "inductive" "class" "instance" "axiom" "opaque"
                   "constant" "namespace" "section" "end" "open" "export"
                   "variable" "universe" "universes" "set_option" "import"
                   "attribute" "syntax" "macro" "macro_rules" "elab" "notation"
                   "infix" "infixl" "infixr" "prefix" "postfix" "mutual"
                   "deriving" "run_cmd" "initialize")
               (or space line-end))
          "@["
          "#"))
  "Regexp matching Lean commands/declarations sent verbatim to the server.")

(defconst nael-x-repl--query-regexp
  (rx string-start
      (* space)
      "#"
      (or "eval" "check" "print" "reduce" "synth" "check_failure" "help")
      (or space line-end))
  "Regexp matching ephemeral Lean query commands.")

(defun nael-x-repl-classify-input (input)
  "Classify user INPUT string for the Lean REPL.
Returns a plist `(:kind KIND :code CODE :arg ARG)':
- KIND is `meta' for `:t', `:p', `:r', `:s', `:import', `:load', `:reset',
  `:doc', `:help'.
- KIND is `query' for `#eval'/`#check'/bare expressions (not persisted).
- KIND is `decl' for persistent definitions/commands (`def', `open', etc.)."
  (let ((trimmed (string-trim input)))
    (cond
     ((string-empty-p trimmed)
      (list :kind 'empty))
     ((string-match (rx string-start ":" (group (+ (not space)))
                        (? (+ space) (group (* anything))) string-end)
                    trimmed)
      (let ((cmd (match-string 1 trimmed))
            (arg (string-trim (or (match-string 2 trimmed) ""))))
        (pcase cmd
          ((or "t" "type")
           (list :kind 'query :code (format "#check %s" arg)))
          ((or "p" "print")
           (list :kind 'query :code (format "#print %s" arg)))
          ((or "r" "reduce")
           (list :kind 'query :code (format "#reduce %s" arg)))
          ((or "s" "synth")
           (list :kind 'query :code (format "#synth %s" arg)))
          ((or "i" "import")
           (list :kind 'meta :meta 'import :arg arg))
          ((or "l" "load")
           (list :kind 'meta :meta 'load :arg arg))
          ("reset"
           (list :kind 'meta :meta 'reset))
          ("doc"
           (list :kind 'meta :meta 'doc))
          ((or "h" "help" "?")
           (list :kind 'meta :meta 'help))
          (_
           (list :kind 'meta :meta 'unknown :arg cmd)))))
     ((string-match-p nael-x-repl--query-regexp trimmed)
      (list :kind 'query :code trimmed))
     ((string-match-p nael-x-repl--declaration-regexp trimmed)
      (list :kind 'decl :code trimmed))
     (t
      (list :kind 'query :code (format "#eval (%s)" trimmed))))))

(defun nael-x-repl--extract-imports (buffer)
  "Extract leading `import ...' lines from BUFFER."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (save-excursion
        (save-restriction
          (widen)
          (goto-char (point-min))
          (let (imports)
            (while (re-search-forward
                    (rx line-start (* space) "import" (+ space) (+ nonl))
                    nil t)
              (let ((beg (match-beginning 0))
                    (line (string-trim (match-string-no-properties 0))))
                (unless (save-excursion
                          (save-match-data
                            (nth 4 (syntax-ppss beg))))
                  (push line imports))))
            (nreverse imports)))))))

;;;; Buffer-local REPL state:

(defvar-local nael-x-repl--server nil
  "Active `nael-x-eglot-server' backing this REPL.")
(defvar-local nael-x-repl--uri nil
  "Virtual LSP document URI for this REPL.")
(defvar-local nael-x-repl--version 0
  "Current LSP document version of the virtual document.")
(defvar-local nael-x-repl--imports nil
  "List of `import ...' lines at the top of the virtual document.")
(defvar-local nael-x-repl--decls nil
  "List of committed persistent Lean snippets (oldest first).")
(defvar-local nael-x-repl--source-buffer nil
  "Originating `nael-mode' buffer, if any.")
(defvar-local nael-x-repl--pending nil
  "Plist describing the currently evaluating REPL request, or nil.")
(defvar-local nael-x-repl--doc-open nil
  "Non-nil if `textDocument/didOpen' has been sent for `nael-x-repl--uri'.")

(defvar nael-x-repl--uri-buffers (make-hash-table :test #'equal)
  "Map from virtual document URI to its live REPL buffer.")

(defun nael-x-repl--build-document (&optional extra-snippet)
  "Assemble the virtual document text from imports, decls, and EXTRA-SNIPPET.
Returns a plist `(:text TEXT :start-line START :end-line END)' where START
and END are 0-based line numbers of EXTRA-SNIPPET (or nil if none)."
  (let* ((prefix-parts (append nael-x-repl--imports nael-x-repl--decls))
         (prefix (if prefix-parts
                     (concat (mapconcat #'identity prefix-parts "\n\n") "\n\n")
                   ""))
         (start-line (if (string-empty-p prefix)
                         0
                       (cl-count ?\n prefix))))
    (if extra-snippet
        (let* ((full (concat prefix extra-snippet "\n"))
               (extra-lines (max 0 (cl-count ?\n extra-snippet)))
               (end-line (+ start-line extra-lines)))
          (list :text full :start-line start-line :end-line end-line))
      (list :text prefix :start-line nil :end-line nil))))

(defun nael-x-repl--send-did-open (text)
  "Send `textDocument/didOpen' for the REPL virtual document with TEXT."
  (setq nael-x-repl--version 0
        nael-x-repl--doc-open t)
  (jsonrpc-notify
   nael-x-repl--server
   :textDocument/didOpen
   (list :textDocument (list :uri nael-x-repl--uri
                             :languageId "lean4"
                             :version nael-x-repl--version
                             :text text)
         :dependencyBuildMode "never")))

(defun nael-x-repl--send-did-change (text)
  "Send full-text `textDocument/didChange' for the REPL virtual document."
  (cl-incf nael-x-repl--version)
  (jsonrpc-notify
   nael-x-repl--server
   :textDocument/didChange
   (list :textDocument (list :uri nael-x-repl--uri
                             :version nael-x-repl--version)
         :contentChanges (vector (list :text text)))))

(defun nael-x-repl--send-did-close ()
  "Send `textDocument/didClose' if the virtual document is open."
  (when (and nael-x-repl--doc-open
             nael-x-repl--server
             (jsonrpc-running-p nael-x-repl--server))
    (ignore-errors
      (jsonrpc-notify
       nael-x-repl--server
       :textDocument/didClose
       (list :textDocument (list :uri nael-x-repl--uri)))))
  (setq nael-x-repl--doc-open nil))

;;;; Output & prompt helpers:

(defun nael-x-repl--emit (text &optional prompt-p)
  "Insert TEXT into the current REPL buffer via `comint-output-filter'.
If PROMPT-P is non-nil, append `nael-x-repl-prompt'."
  (when-let* ((proc (get-buffer-process (current-buffer))))
    (let ((out (concat text
                       (if (or (string-empty-p text)
                               (string-suffix-p "\n" text))
                           "" "\n")
                       (if prompt-p nael-x-repl-prompt ""))))
      (comint-output-filter proc out))))

(defun nael-x-repl--cancel-timers (pending)
  "Cancel any timers stored in PENDING plist."
  (when-let* ((t1 (plist-get pending :settle-timer)))
    (when (timerp t1) (cancel-timer t1)))
  (when-let* ((t2 (plist-get pending :timeout-timer)))
    (when (timerp t2) (cancel-timer t2))))

(defun nael-x-repl--finish-pending ()
  "Collect diagnostics for the pending REPL snippet and print results."
  (when-let* ((pending nael-x-repl--pending))
    (nael-x-repl--cancel-timers pending)
    (setq nael-x-repl--pending nil)
    (let* ((start (plist-get pending :start-line))
           (end (plist-get pending :end-line))
           (kind (plist-get pending :kind))
           (code (plist-get pending :code))
           (callback (plist-get pending :callback))
           (all-diags (gethash nael-x-repl--uri nael-x-eglot--uri-diagnostics))
           (diags (seq-filter
                   (lambda (d)
                     (and (nael-x-eglot-diagnostic-visible-p d)
                          (when-let* ((lines (nael-x-eglot-diagnostic-lines d)))
                            (and (<= (car lines) end)
                                 (<= start (cdr lines))))))
                   all-diags))
           (has-error (seq-some (lambda (d) (eql (plist-get d :severity) 1)) diags))
           (output (mapconcat
                    (lambda (d)
                      (let ((msg (string-trim (or (plist-get d :message) "")))
                            (sev (plist-get d :severity)))
                        (if (eql sev 1)
                            (propertize (concat "error: " msg) 'face 'error)
                          (nael-eglot-eldoc-fontify msg))))
                    diags "\n")))
      ;; Commit persistent declarations only when they succeeded without error.
      (cond
       ((and (eq kind 'decl) (not has-error))
        (setq nael-x-repl--decls (append nael-x-repl--decls (list code)))
        (when (string-empty-p output)
          (setq output (propertize "ok" 'face 'shadow))))
       ((and (eq kind 'decl) has-error)
        ;; Roll back failed declaration so the virtual doc stays healthy.
        (let ((clean (nael-x-repl--build-document)))
          (nael-x-repl--send-did-change (plist-get clean :text))))
       ((eq kind 'query)
        ;; Keep the virtual doc clean of previous ephemeral queries on next turn.
        nil))
      (if callback
          (funcall callback output has-error)
        (nael-x-repl--emit output t)))))

(defun nael-x-repl--schedule-finish ()
  "Schedule finishing the pending request after `nael-x-repl-settle-delay'."
  (when-let* ((pending nael-x-repl--pending))
    (when-let* ((old (plist-get pending :settle-timer)))
      (when (timerp old) (cancel-timer old)))
    (let ((buf (current-buffer)))
      (plist-put pending :settle-timer
                 (run-with-timer
                  nael-x-repl-settle-delay nil
                  (lambda ()
                    (when (buffer-live-p buf)
                      (with-current-buffer buf
                        (nael-x-repl--finish-pending)))))))))

(defun nael-x-repl--on-file-progress (_server uri processing)
  "Handle `$/lean/fileProgress' for REPL virtual document URI."
  (when-let* ((buf (gethash uri nael-x-repl--uri-buffers)))
    (when (buffer-live-p buf)
      (with-current-buffer buf
        (when-let* ((pending nael-x-repl--pending))
          (let ((start (plist-get pending :start-line))
                (end (plist-get pending :end-line)))
            (if (nael-x-eglot-processing-range-p processing start end)
                ;; Still elaborating our range; cancel any premature settle timer.
                (when-let* ((t1 (plist-get pending :settle-timer)))
                  (when (timerp t1) (cancel-timer t1))
                  (plist-put pending :settle-timer nil))
              ;; Done elaborating our range!
              (nael-x-repl--schedule-finish))))))))

(defun nael-x-repl--on-diagnostics (_server uri _diagnostics)
  "Handle `textDocument/publishDiagnostics' for REPL virtual document URI."
  (when-let* ((buf (gethash uri nael-x-repl--uri-buffers)))
    (when (buffer-live-p buf)
      (with-current-buffer buf
        (when-let* ((pending nael-x-repl--pending))
          (let* ((processing (gethash uri nael-x-eglot--uri-progress))
                 (start (plist-get pending :start-line))
                 (end (plist-get pending :end-line)))
            (unless (nael-x-eglot-processing-range-p processing start end)
              (nael-x-repl--schedule-finish))))))))

(add-hook 'nael-x-eglot-uri-file-progress-functions #'nael-x-repl--on-file-progress)
(add-hook 'nael-x-eglot-uri-diagnostics-functions #'nael-x-repl--on-diagnostics)

;;;; Evaluating code & meta-commands:

(cl-defun nael-x-repl--eval-snippet (kind code &optional callback)
  "Send Lean snippet CODE of KIND (`query' or `decl') to the LSP server.
If CALLBACK is non-nil, call `(funcall CALLBACK OUTPUT HAS-ERROR)' instead
of printing to the REPL buffer."
  (unless (and nael-x-repl--server (jsonrpc-running-p nael-x-repl--server))
    (if callback
        (funcall callback "Lean LSP server is not running" t)
      (nael-x-repl--emit (propertize "Lean LSP server is not running" 'face 'error) t))
    (cl-return-from nael-x-repl--eval-snippet nil))
  (when nael-x-repl--pending
    (nael-x-repl--cancel-timers nael-x-repl--pending)
    (setq nael-x-repl--pending nil))
  (let* ((doc (nael-x-repl--build-document code))
         (text (plist-get doc :text))
         (start (plist-get doc :start-line))
         (end (plist-get doc :end-line))
         (buf (current-buffer))
         (timeout-timer
          (run-with-timer
           nael-x-repl-timeout nil
           (lambda ()
             (when (buffer-live-p buf)
               (with-current-buffer buf
                 (when nael-x-repl--pending
                   (nael-x-repl--cancel-timers nael-x-repl--pending)
                   (setq nael-x-repl--pending nil)
                   (let ((msg (propertize "Timed out waiting for Lean server." 'face 'error)))
                     (if callback
                         (funcall callback msg t)
                       (nael-x-repl--emit msg t))))))))))
    (setq nael-x-repl--pending
          (list :kind kind
                :code code
                :start-line start
                :end-line end
                :callback callback
                :settle-timer nil
                :timeout-timer timeout-timer))
    (if nael-x-repl--doc-open
        (nael-x-repl--send-did-change text)
      (nael-x-repl--send-did-open text))))

(defun nael-x-repl--handle-meta (meta arg)
  "Execute REPL meta-command META with ARG."
  (pcase meta
    ('help
     (nael-x-repl--emit
      (concat
       "Lean REPL commands:\n"
       "  <expr>          Evaluate expression (#eval)\n"
       "  def / open ...  Add persistent declaration/command to session\n"
       "  :t <expr>       Show type (#check)\n"
       "  :p <name>       Print definition (#print)\n"
       "  :r <expr>       Reduce expression (#reduce)\n"
       "  :s <type>       Synthesize instance (#synth)\n"
       "  :import <Mod>   Add import and reload virtual document\n"
       "  :load           Sync imports from originating Lean buffer\n"
       "  :reset          Clear session declarations\n"
       "  :doc            Show virtual Lean document buffer\n"
       "  :help           Show this help")
      t))
    ('import
     (if (string-empty-p arg)
         (nael-x-repl--emit "Usage: :import Module.Name" t)
       (let ((line (if (string-prefix-p "import " arg) arg (concat "import " arg))))
         (unless (member line nael-x-repl--imports)
           (setq nael-x-repl--imports (append nael-x-repl--imports (list line))))
         (nael-x-repl--send-did-close)
         (nael-x-repl--send-did-open (plist-get (nael-x-repl--build-document) :text))
         (nael-x-repl--emit (format "Imported %s" arg) t))))
    ('load
     (if (buffer-live-p nael-x-repl--source-buffer)
         (progn
           (setq nael-x-repl--imports
                 (nael-x-repl--extract-imports nael-x-repl--source-buffer)
                 nael-x-repl--decls nil)
           (nael-x-repl--send-did-close)
           (nael-x-repl--send-did-open (plist-get (nael-x-repl--build-document) :text))
           (nael-x-repl--emit
            (format "Reloaded imports from %s (%d imports)"
                    (buffer-name nael-x-repl--source-buffer)
                    (length nael-x-repl--imports))
            t))
       (nael-x-repl--emit "No live source buffer associated with this REPL." t)))
    ('reset
     (setq nael-x-repl--decls nil)
     (nael-x-repl--send-did-close)
     (nael-x-repl--send-did-open (plist-get (nael-x-repl--build-document) :text))
     (nael-x-repl--emit "Session reset." t))
    ('doc
     (let ((text (plist-get (nael-x-repl--build-document) :text))
           (buf (get-buffer-create "*nael-repl-doc*")))
       (with-current-buffer buf
         (let ((inhibit-read-only t))
           (erase-buffer)
           (insert text)
           (nael-mode)
           (view-mode 1)))
       (display-buffer buf)
       (nael-x-repl--emit "" t)))
    (_
     (nael-x-repl--emit (format "Unknown command :%s (try :help)" arg) t))))

(defun nael-x-repl--input-sender (_proc input)
  "Comint input sender for `nael-x-repl-mode'."
  (let ((parsed (nael-x-repl-classify-input input)))
    (pcase (plist-get parsed :kind)
      ('empty
       (nael-x-repl--emit "" t))
      ('meta
       (nael-x-repl--handle-meta (plist-get parsed :meta)
                                 (plist-get parsed :arg)))
      ((and kind (or 'query 'decl))
       (nael-x-repl--eval-snippet kind (plist-get parsed :code))))))

(defun nael-x-repl-interrupt ()
  "Cancel any pending REPL evaluation and restore prompt."
  (interactive)
  (when nael-x-repl--pending
    (nael-x-repl--cancel-timers nael-x-repl--pending)
    (setq nael-x-repl--pending nil)
    (nael-x-repl--emit (propertize "Interrupted." 'face 'warning) t)))

(defun nael-x-repl--on-kill ()
  "Clean up virtual document and registry when the REPL buffer is killed."
  (when nael-x-repl--pending
    (nael-x-repl--cancel-timers nael-x-repl--pending)
    (setq nael-x-repl--pending nil))
  (nael-x-repl--send-did-close)
  (when nael-x-repl--uri
    (remhash nael-x-repl--uri nael-x-repl--uri-buffers)
    (remhash nael-x-repl--uri nael-x-eglot--uri-diagnostics)
    (remhash nael-x-repl--uri nael-x-eglot--uri-progress)))

;;;; Major mode:

(defvar-keymap nael-x-repl-mode-map
  :parent comint-mode-map
  "C-c C-c" #'nael-x-repl-interrupt)

(define-derived-mode nael-x-repl-mode comint-mode "Nael-REPL"
  "Major mode for interacting with a Lean 4 REPL via `lake serve'."
  :syntax-table nael-mode-syntax-table
  (setq-local comint-prompt-regexp
              (concat "^" (regexp-quote nael-x-repl-prompt)))
  (setq-local comint-prompt-read-only t)
  (setq-local comint-use-prompt-regexp t)
  (setq-local comint-input-sender #'nael-x-repl--input-sender)
  (setq-local font-lock-defaults nael-font-lock-defaults)
  (add-hook 'kill-buffer-hook #'nael-x-repl--on-kill nil t))

;;;; Entry points & source-buffer commands:

(defun nael-x-repl--project-root ()
  "Return the current Lean project root directory."
  (or (when-let* ((proj (project-current)))
        (project-root proj))
      (locate-dominating-file default-directory "lakefile.lean")
      (locate-dominating-file default-directory "lakefile.toml")
      default-directory))

(defun nael-x-repl--find-server ()
  "Find an active `nael-x-eglot-server' for the current buffer or project."
  (or (let ((s (eglot-current-server)))
        (and (cl-typep s 'nael-x-eglot-server) s))
      (cl-some (lambda (buf)
                 (with-current-buffer buf
                   (let ((s (eglot-current-server)))
                     (and (cl-typep s 'nael-x-eglot-server) s))))
               (buffer-list))))

(defun nael-x-repl--buffer-name (root)
  "Return the REPL buffer name for project ROOT."
  (format "*nael-repl:%s*"
          (file-name-nondirectory (directory-file-name root))))

(defun nael-x-repl--ensure-buffer (&optional source-buf)
  "Return (creating if needed) the REPL buffer for SOURCE-BUF's project."
  (let* ((src (or source-buf (current-buffer)))
         (server (with-current-buffer src (nael-x-repl--find-server)))
         (root (with-current-buffer src (nael-x-repl--project-root)))
         (buf-name (nael-x-repl--buffer-name root))
         (existing (get-buffer buf-name)))
    (unless server
      (user-error "No active `nael-x-eglot-server'; start Eglot in a Lean buffer first (C-c C-e)"))
    (if (and existing
             (with-current-buffer existing
               (and nael-x-repl--server (jsonrpc-running-p nael-x-repl--server))))
        existing
      (let* ((lake-dir (expand-file-name ".lake" root))
             (virtual-path (expand-file-name
                            "nael-repl.lean"
                            (if (file-directory-p lake-dir) lake-dir root)))
             (uri (nael-x-eglot-path-to-uri virtual-path))
             (imports (nael-x-repl--extract-imports src))
             (buf (get-buffer-create buf-name)))
        (with-current-buffer buf
          (let ((inhibit-read-only t))
            (erase-buffer))
          (setq default-directory root)
          (nael-x-repl-mode)
          (setq nael-x-repl--server server
                nael-x-repl--uri uri
                nael-x-repl--imports imports
                nael-x-repl--decls nil
                nael-x-repl--source-buffer src)
          (puthash uri buf nael-x-repl--uri-buffers)
          (let ((proc (make-pipe-process :name "nael-x-repl"
                                         :buffer buf
                                         :noquery t)))
            (set-marker (process-mark proc) (point-max)))
          (nael-x-repl--send-did-open
           (plist-get (nael-x-repl--build-document) :text))
          (nael-x-repl--emit
           (format "Nael Lean REPL (LSP: %s, %d imports). Type :help for commands.\n"
                   (file-name-nondirectory (directory-file-name root))
                   (length imports))
           t))
        buf))))

;;;###autoload
(defun nael-x-repl ()
  "Start or switch to the Lean 4 REPL for the current project."
  (interactive)
  (let ((buf (nael-x-repl--ensure-buffer (current-buffer))))
    (pop-to-buffer buf)))

;;;###autoload
(defun nael-x-repl-send-string (string)
  "Send STRING to the project's Lean REPL and display the REPL."
  (interactive "sLean expression/command: ")
  (let ((buf (nael-x-repl--ensure-buffer (current-buffer))))
    (display-buffer buf)
    (with-current-buffer buf
      (goto-char (point-max))
      (insert string)
      (comint-send-input))))

;;;###autoload
(defun nael-x-eval-region (beg end)
  "Evaluate the region between BEG and END in the Lean REPL.
If no region is active, prompt for an expression to evaluate."
  (interactive
   (if (use-region-p)
       (list (region-beginning) (region-end))
     (list nil nil)))
  (let ((code (if (and beg end)
                  (string-trim (buffer-substring-no-properties beg end))
                (read-string "Lean eval: "))))
    (nael-x-repl-send-string code)))

;;;###autoload
(defun nael-x-repl-send-defun ()
  "Send the Lean declaration at point to the REPL."
  (interactive)
  (save-excursion
    (let ((beg (progn (beginning-of-defun) (point)))
          (end (progn (end-of-defun) (point))))
      (nael-x-repl-send-string
       (string-trim (buffer-substring-no-properties beg end))))))

;;;###autoload
(defun nael-x-scratch ()
  "Open a project-aware `nael-mode' scratch buffer with live `#eval' overlays."
  (interactive)
  (let* ((src (current-buffer))
         (root (nael-x-repl--project-root))
         (lake-dir (expand-file-name ".lake" root))
         (scratch-path (expand-file-name
                        "nael-scratch.lean"
                        (if (file-directory-p lake-dir) lake-dir root)))
         (imports (nael-x-repl--extract-imports src))
         (existed (file-exists-p scratch-path))
         (buf (find-file-noselect scratch-path)))
    (with-current-buffer buf
      (when (and (not existed) (zerop (buffer-size)))
        (when imports
          (insert (mapconcat #'identity imports "\n") "\n\n"))
        (insert "#eval 1 + 1\n")
        (save-buffer))
      (unless (derived-mode-p 'nael-mode)
        (nael-mode))
      (nael-x-eval-overlay-mode 1)
      (eglot-ensure))
    (pop-to-buffer buf)))

(provide 'nael-x-repl)

;;; nael-x-repl.el ends here
