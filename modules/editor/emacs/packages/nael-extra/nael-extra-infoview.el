;;; nael-extra-infoview.el --- VS Code-style Lean 4 InfoView for Nael  -*- lexical-binding: t; -*-

;; Copyright (C) 2026

;; Author: Yuan Wang
;; Keywords: languages, lean
;; Package-Requires: ((emacs "29.1") (nael "0.8.3"))

;;; Commentary:

;; Provides a dedicated Lean 4 InfoView buffer (`*Lean InfoView*') modelled
;; after the VS Code lean4 extension's InfoView:
;; - Tactic state (goal count, case names, hypotheses, turnstile, and diff
;;   highlighting via Lean's `Lean.Widget.getInteractiveGoals' RPC, with
;;   automatic fallback to `$/lean/plainGoal').
;; - Expected type (`$/lean/plainTermGoal').
;; - Messages at cursor (matching `:fullRange', including `Goals accomplished!').
;; - All Messages across the file (clickable `File.lean:line:col' links).
;; - Pinning (`P'), pausing (`p'), collapsible sections (`TAB'), and automatic
;;   refresh on cursor movement, diagnostic updates, and `$/lean/fileProgress'.

;;; Code:

(require 'cl-lib)
(require 'eglot)
(require 'jsonrpc)
(require 'seq)
(require 'subr-x)
(require 'nael)
(require 'nael-eglot)
(require 'nael-extra-eglot)

(defgroup nael-extra-infoview nil
  "VS Code-style Lean 4 InfoView for `nael-mode'."
  :group 'nael-extra
  :prefix "nael-extra-infoview-")

(defcustom nael-extra-infoview-buffer-name "*Lean InfoView*"
  "Name of the Lean InfoView buffer."
  :type 'string
  :group 'nael-extra-infoview)

(defcustom nael-extra-infoview-idle-delay 0.12
  "Idle delay in seconds before refreshing the InfoView after cursor movement."
  :type 'number
  :group 'nael-extra-infoview)

(defcustom nael-extra-infoview-use-rpc t
  "When non-nil, query `Lean.Widget.getInteractiveGoals' over Lean RPC.
This enables structured hypothesis formatting and goal diff highlighting.
Falls back automatically to `$/lean/plainGoal' if RPC is unavailable."
  :type 'boolean
  :group 'nael-extra-infoview)

(defcustom nael-extra-infoview-window-width 0.42
  "Default width of the InfoView side window (fraction or column count)."
  :type '(choice float integer)
  :group 'nael-extra-infoview)

(defcustom nael-extra-infoview-show-all-messages t
  "When non-nil, display the `All Messages' section in the InfoView."
  :type 'boolean
  :group 'nael-extra-infoview)

;;;; Faces:

(defface nael-extra-infoview-section-face
  '((t :inherit bold :height 1.05))
  "Face for InfoView section headers (`Tactic state', `Expected type', etc.)."
  :group 'nael-extra-infoview)

(defface nael-extra-infoview-goal-count-face
  '((t :inherit font-lock-keyword-face :weight bold))
  "Face for goal count headers (`1 goal', `2 goals')."
  :group 'nael-extra-infoview)

(defface nael-extra-infoview-case-face
  '((t :inherit font-lock-function-name-face :weight bold))
  "Face for tactic case labels (`case ...')."
  :group 'nael-extra-infoview)

(defface nael-extra-infoview-hyp-name-face
  '((t :inherit font-lock-variable-name-face :weight bold))
  "Face for hypothesis names in the tactic state."
  :group 'nael-extra-infoview)

(defface nael-extra-infoview-turnstile-face
  '((t :inherit font-lock-keyword-face :weight bold))
  "Face for the goal turnstile (`⊢')."
  :group 'nael-extra-infoview)

(defface nael-extra-infoview-accomplished-face
  '((t :inherit success :weight bold))
  "Face for `No goals' / `Goals accomplished!' messages."
  :group 'nael-extra-infoview)

(defface nael-extra-infoview-diff-inserted-face
  '((((class color) (background dark))
     :background "#243b2c" :extend nil)
    (((class color) (background light))
     :background "#d8f5e0" :extend nil)
    (t :inherit diff-added))
  "Face for inserted or changed subexpressions in goal diffs."
  :group 'nael-extra-infoview)

(defface nael-extra-infoview-diff-deleted-face
  '((((class color) (background dark))
     :background "#4a2328" :strike-through t :extend nil)
    (((class color) (background light))
     :background "#fbdce0" :strike-through t :extend nil)
    (t :inherit diff-removed :strike-through t))
  "Face for deleted subexpressions in goal diffs."
  :group 'nael-extra-infoview)

(defface nael-extra-infoview-location-face
  '((t :inherit link :underline nil :weight bold))
  "Face for clickable `File.lean:line:col' headers."
  :group 'nael-extra-infoview)

(defface nael-extra-infoview-error-location-face
  '((t :inherit error :weight bold))
  "Face for error message location headers."
  :group 'nael-extra-infoview)

(defface nael-extra-infoview-warning-location-face
  '((t :inherit warning :weight bold))
  "Face for warning message location headers."
  :group 'nael-extra-infoview)

(defface nael-extra-infoview-info-location-face
  '((t :inherit success :weight bold))
  "Face for informational message location headers."
  :group 'nael-extra-infoview)

(defface nael-extra-infoview-badge-face
  '((t :inherit shadow :weight bold))
  "Face for InfoView status badges (`[PAUSED]', `[PINNED]')."
  :group 'nael-extra-infoview)

;;;; Internal state:

(defvar nael-extra-infoview--source-buffer nil
  "Current `nael-mode' buffer tracked by the InfoView.")

(defvar nael-extra-infoview--paused nil
  "When non-nil, automatic InfoView updates are paused.")

(defvar nael-extra-infoview--pinned nil
  "When non-nil, plist `(:buffer BUF :line LINE :col COL)' of pinned cursor.")

(defvar nael-extra-infoview--collapsed-sections nil
  "List of section symbols currently collapsed in the InfoView.")

(defvar nael-extra-infoview--idle-timer nil
  "Idle timer debouncing cursor-triggered InfoView refreshes.")

(defvar nael-extra-infoview--last-key nil
  "Tuple `(BUFFER TICK LINE COL)' of the last requested InfoView position.")

(defvar nael-extra-infoview--request-id 0
  "Monotonic sequence counter to ignore stale async LSP responses.")

(defvar nael-extra-infoview--state nil
  "Current rendered state plist for the InfoView buffer.
Keys: `:buffer', `:file', `:line', `:col', `:goals-mode' (`rpc' or `plain'),
`:goals', `:term-goal', `:messages', `:all-messages', `:pending'.")

(defvar nael-extra-infoview--rpc-sessions (make-hash-table :test #'equal)
  "Map from `(SERVER . URI)' to Lean RPC session ID string.")

;;;; Position & LSP helpers:

(defun nael-extra-infoview--position-params (uri line col)
  "Build an LSP `TextDocumentPositionParams' plist for URI, 0-based LINE, COL."
  (list :textDocument (list :uri uri)
        :position (list :line line :character col)))

(defun nael-extra-infoview--current-line-col ()
  "Return `(LINE . COL)' as 0-based LSP coordinates for point."
  (cons (1- (line-number-at-pos nil t))
        (- (point) (line-beginning-position))))

(defun nael-extra-infoview--buffer-uri (buffer)
  "Return LSP URI string for BUFFER, or nil."
  (with-current-buffer buffer
    (when buffer-file-name
      (nael-extra-eglot-path-to-uri buffer-file-name))))

(defun nael-extra-infoview--strip-code-fence (str)
  "Strip surrounding markdown code fences from STR, if present."
  (let ((s (string-trim (or str ""))))
    (if (string-match "\\`\\s-*```[a-zA-Z0-9_-]*\n\\(\\(?:.\\|\n\\)*?\\)\n?```\\s-*\\'" s)
        (match-string 1 s)
      s)))

;;;; TaggedText & goal formatting:

(defun nael-extra-infoview-render-tagged-text (tt &optional diff-face)
  "Render Lean RPC TaggedText TT into a propertized string.
DIFF-FACE, if non-nil, is inherited from an enclosing `:diffStatus' tag."
  (cond
   ((null tt) "")
   ((stringp tt)
    (if diff-face
        (propertize tt 'face diff-face)
      tt))
   ((plist-member tt :text)
    (let ((text (or (plist-get tt :text) "")))
      (if diff-face
          (propertize text 'face diff-face)
        text)))
   ((plist-member tt :append)
    (mapconcat (lambda (child)
                 (nael-extra-infoview-render-tagged-text child diff-face))
               (plist-get tt :append)
               ""))
   ((plist-member tt :tag)
    (let* ((pair (plist-get tt :tag))
           (info (and (sequencep pair) (> (length pair) 0) (elt pair 0)))
           (inner (and (sequencep pair) (> (length pair) 1) (elt pair 1)))
           (status (and (listp info) (plist-get info :diffStatus)))
           (next-face (pcase status
                        ((or "wasInserted" "wasChanged")
                         'nael-extra-infoview-diff-inserted-face)
                        ("wasDeleted"
                         'nael-extra-infoview-diff-deleted-face)
                        (_ diff-face))))
      (nael-extra-infoview-render-tagged-text inner next-face)))
   (t "")))

(defun nael-extra-infoview--merge-face (str face)
  "Apply Lean syntax fontification to STR while preserving diff faces.
FACE, if non-nil, is added across the whole string."
  (let* ((raw (substring-no-properties str))
         (fontified (nael-eglot-eldoc-fontify raw))
         (len (length str))
         (pos 0))
    ;; Copy any diff face properties from STR onto FONTIFIED.
    (while (< pos len)
      (let* ((next (or (next-single-property-change pos 'face str) len))
             (orig-face (get-text-property pos 'face str)))
        (when orig-face
          (add-face-text-property pos next orig-face nil fontified))
        (setq pos next)))
    (when face
      (add-face-text-property 0 len face nil fontified))
    fontified))

(defun nael-extra-infoview--format-rpc-hyp (hyp)
  "Format a single Lean RPC `InteractiveHypothesisBundle' HYP."
  (let* ((names (seq-into (plist-get hyp :names) 'list))
         (name-str (mapconcat #'identity names " "))
         (type-tt (plist-get hyp :type))
         (val-tt (plist-get hyp :val))
         (inserted (eq (plist-get hyp :isInserted) t))
         (removed (eq (plist-get hyp :isRemoved) t))
         (line-diff (cond (inserted 'nael-extra-infoview-diff-inserted-face)
                          (removed 'nael-extra-infoview-diff-deleted-face)))
         (name-prop (propertize name-str 'face
                                (if line-diff
                                    (list 'nael-extra-infoview-hyp-name-face line-diff)
                                  'nael-extra-infoview-hyp-name-face)))
         (type-str (nael-extra-infoview--merge-face
                    (nael-extra-infoview-render-tagged-text type-tt line-diff)
                    line-diff))
         (val-str (when val-tt
                    (concat " := "
                            (nael-extra-infoview--merge-face
                             (nael-extra-infoview-render-tagged-text val-tt line-diff)
                             line-diff)))))
    (concat name-prop " : " type-str (or val-str ""))))

(defun nael-extra-infoview-format-rpc-goal (goal)
  "Format a single Lean RPC `InteractiveGoal' GOAL into a display string."
  (let* ((user-name (plist-get goal :userName))
         (hyps (plist-get goal :hyps))
         (prefix (or (plist-get goal :goalPrefix) "⊢ "))
         (type-tt (plist-get goal :type))
         (lines nil))
    (when (and (stringp user-name) (not (string-empty-p user-name)))
      (push (propertize (concat "case " user-name)
                        'face 'nael-extra-infoview-case-face)
            lines))
    (seq-doseq (hyp hyps)
      (push (nael-extra-infoview--format-rpc-hyp hyp) lines))
    (let ((type-str (nael-extra-infoview--merge-face
                     (nael-extra-infoview-render-tagged-text type-tt)
                     nil)))
      (push (concat (propertize prefix 'face 'nael-extra-infoview-turnstile-face)
                    type-str)
            lines))
    (mapconcat #'identity (nreverse lines) "\n")))

(defun nael-extra-infoview-format-plain-goal (goal-str)
  "Format a plain Lean goal string GOAL-STR with hypothesis/turnstile faces."
  (let ((lines (split-string (string-trim-right (or goal-str "")) "\n")))
    (mapconcat
     (lambda (line)
       (cond
        ((string-match "\\`\\(case\\s-+.*\\)\\'" line)
         (propertize (match-string 1 line) 'face 'nael-extra-infoview-case-face))
        ((string-match "\\`\\(⊢\\s-*\\)\\(.*\\)\\'" line)
         (concat (propertize (match-string 1 line) 'face 'nael-extra-infoview-turnstile-face)
                 (nael-eglot-eldoc-fontify (match-string 2 line))))
        ((string-match "\\`\\([^:⊢\n]+?\\)\\(\\s-*:\\s-*\\)\\(.*\\)\\'" line)
         (concat (propertize (match-string 1 line) 'face 'nael-extra-infoview-hyp-name-face)
                 (match-string 2 line)
                 (nael-eglot-eldoc-fontify (match-string 3 line))))
        (t
         (nael-eglot-eldoc-fontify line))))
     lines
     "\n")))

;;;; Buffer rendering:

(defun nael-extra-infoview--section-collapsed-p (section)
  "Return non-nil if SECTION symbol is currently collapsed."
  (memq section nael-extra-infoview--collapsed-sections))

(defun nael-extra-infoview--insert-section (section title body-fn)
  "Insert a collapsible SECTION with TITLE and content from BODY-FN."
  (let* ((collapsed (nael-extra-infoview--section-collapsed-p section))
         (glyph (if collapsed "▸ " "▾ "))
         (start (point)))
    (insert (propertize (concat glyph title "\n")
                        'face 'nael-extra-infoview-section-face
                        'nael-extra-infoview-section section))
    (add-text-properties start (point)
                         (list 'mouse-face 'highlight
                               'help-echo "TAB or click to toggle section"))
    (unless collapsed
      (funcall body-fn)
      (unless (bolp) (insert "\n")))
    (insert "\n")))

(defun nael-extra-infoview--severity-location-face (severity)
  "Return location header face for LSP diagnostic SEVERITY."
  (pcase severity
    (1 'nael-extra-infoview-error-location-face)
    (2 'nael-extra-infoview-warning-location-face)
    (_ 'nael-extra-infoview-info-location-face)))

(defun nael-extra-infoview--insert-location-link (file line col face &optional buffer)
  "Insert a clickable FILE:LINE:COL link (1-based display, 0-based LINE/COL)."
  (let ((label (format "%s:%d:%d" file (1+ line) col)))
    (insert (propertize label
                        'face face
                        'mouse-face 'highlight
                        'help-echo "RET or click to jump to location"
                        'nael-extra-infoview-location
                        (list :buffer buffer :line line :col col)))))

(defun nael-extra-infoview--insert-diagnostic (diag file buffer)
  "Insert a single diagnostic DIAG for FILE / BUFFER."
  (let* ((range (plist-get diag :range))
         (start (plist-get range :start))
         (line (or (plist-get start :line) 0))
         (col (or (plist-get start :character) 0))
         (sev (plist-get diag :severity))
         (msg (string-trim (or (plist-get diag :message) "")))
         (accomplished (nael-extra-eglot-diagnostic-tag-p diag 'goals-accomplished))
         (loc-face (nael-extra-infoview--severity-location-face sev)))
    (insert "  ")
    (nael-extra-infoview--insert-location-link file line col loc-face buffer)
    (insert "\n")
    (let ((body (cond
                 (accomplished
                  (propertize msg 'face 'nael-extra-infoview-accomplished-face))
                 ((eql sev 3)
                  (nael-eglot-eldoc-fontify msg))
                 (t msg))))
      (insert (replace-regexp-in-string "^" "    " body))
      (insert "\n"))))

(defun nael-extra-infoview--render ()
  "Render `nael-extra-infoview--state' into the InfoView buffer."
  (when-let* ((buf (get-buffer nael-extra-infoview-buffer-name)))
    (with-current-buffer buf
      (let* ((inhibit-read-only t)
             (win (get-buffer-window buf t))
             (saved-point (point))
             (saved-start (and win (window-start win)))
             (st nael-extra-infoview--state)
             (src-buf (plist-get st :buffer))
             (file (or (plist-get st :file)
                       (and (buffer-live-p src-buf) (buffer-name src-buf))
                       "Lean"))
             (line (or (plist-get st :line) 0))
             (col (or (plist-get st :col) 0))
             (goals-mode (plist-get st :goals-mode))
             (goals (plist-get st :goals))
             (term-goal (plist-get st :term-goal))
             (messages (plist-get st :messages))
             (all-messages (plist-get st :all-messages))
             (pending (plist-get st :pending)))
        (erase-buffer)
        ;; Top location bar
        (insert "▾ ")
        (nael-extra-infoview--insert-location-link
         file line col 'nael-extra-infoview-location-face src-buf)
        (when nael-extra-infoview--pinned
          (insert " " (propertize "[PINNED]" 'face 'nael-extra-infoview-badge-face)))
        (when nael-extra-infoview--paused
          (insert " " (propertize "[PAUSED]" 'face 'nael-extra-infoview-badge-face)))
        (when pending
          (insert " " (propertize "[updating…]" 'face 'nael-extra-infoview-badge-face)))
        (insert "\n\n")

        ;; 1. Tactic state
        (when goals-mode
          (nael-extra-infoview--insert-section
           'tactic-state "Tactic state"
           (lambda ()
             (let ((count (length goals)))
               (cond
                ((= count 0)
                 (insert "  "
                         (propertize "No goals"
                                     'face 'nael-extra-infoview-accomplished-face)
                         "\n"))
                (t
                 (insert "  "
                         (propertize (format "%d %s"
                                             count (if (= count 1) "goal" "goals"))
                                     'face 'nael-extra-infoview-goal-count-face)
                         "\n")
                 (let ((idx 0))
                   (seq-doseq (g goals)
                     (when (> idx 0) (insert "\n"))
                     (let ((formatted
                            (if (eq goals-mode 'rpc)
                                (nael-extra-infoview-format-rpc-goal g)
                              (nael-extra-infoview-format-plain-goal g))))
                       (insert (replace-regexp-in-string "^" "  " formatted))
                       (insert "\n"))
                     (cl-incf idx)))))))))

        ;; 2. Expected type
        (when (and (stringp term-goal) (not (string-empty-p term-goal)))
          (nael-extra-infoview--insert-section
           'expected-type "Expected type"
           (lambda ()
             (let ((clean (nael-extra-infoview--strip-code-fence term-goal)))
               (insert (replace-regexp-in-string
                        "^" "  " (nael-extra-infoview-format-plain-goal clean)))
               (insert "\n")))))

        ;; 3. Messages at cursor
        (when (and messages (> (length messages) 0))
          (nael-extra-infoview--insert-section
           'messages (format "Messages (%d)" (length messages))
           (lambda ()
             (let ((first t))
               (seq-doseq (d messages)
                 (unless first (insert "\n"))
                 (setq first nil)
                 (nael-extra-infoview--insert-diagnostic d file src-buf))))))

        ;; 4. All Messages in file
        (when (and nael-extra-infoview-show-all-messages
                   all-messages (> (length all-messages) 0))
          (nael-extra-infoview--insert-section
           'all-messages (format "All Messages (%d)" (length all-messages))
           (lambda ()
             (let ((sorted (sort (copy-sequence (seq-into all-messages 'list))
                                 (lambda (a b)
                                   (let* ((sa (plist-get (plist-get a :range) :start))
                                          (sb (plist-get (plist-get b :range) :start))
                                          (la (or (plist-get sa :line) 0))
                                          (lb (or (plist-get sb :line) 0)))
                                     (if (= la lb)
                                         (< (or (plist-get sa :character) 0)
                                            (or (plist-get sb :character) 0))
                                       (< la lb))))))
                   (first t))
               (dolist (d sorted)
                 (unless first (insert "\n"))
                 (setq first nil)
                 (nael-extra-infoview--insert-diagnostic d file src-buf))))))

        ;; Empty state hint
        (when (and (not goals-mode)
                   (not (and (stringp term-goal) (not (string-empty-p term-goal))))
                   (seq-empty-p messages)
                   (seq-empty-p all-messages))
          (insert (propertize (if pending
                                  "Waiting for Lean server…"
                                "No info found at cursor.")
                              'face 'shadow)
                  "\n"))

        ;; Restore scroll/point gently
        (goto-char (min saved-point (point-max)))
        (when (and win (window-live-p win) saved-start)
          (set-window-start win (min saved-start (point-max)) t))))))

;;;; LSP / RPC fetching:

(defun nael-extra-infoview--query-plain-goal (server uri line col req-id)
  "Query `$/lean/plainGoal' on SERVER for URI at LINE, COL."
  (jsonrpc-async-request
   server
   :$/lean/plainGoal
   (nael-extra-infoview--position-params uri line col)
   :success-fn
   (lambda (resp)
     (when (= req-id nael-extra-infoview--request-id)
       (let ((goals (and resp (plist-get resp :goals)))
             (rendered (and resp (plist-get resp :rendered))))
         (setq nael-extra-infoview--state
               (plist-put nael-extra-infoview--state :pending nil))
         (cond
          ((and goals (sequencep goals))
           (setq nael-extra-infoview--state
                 (plist-put
                  (plist-put nael-extra-infoview--state :goals-mode 'plain)
                  :goals goals)))
          ((and (stringp rendered) (string-match-p "no goals" rendered))
           (setq nael-extra-infoview--state
                 (plist-put
                  (plist-put nael-extra-infoview--state :goals-mode 'plain)
                  :goals [])))
          (t
           (setq nael-extra-infoview--state
                 (plist-put
                  (plist-put nael-extra-infoview--state :goals-mode nil)
                  :goals nil))))
         (nael-extra-infoview--render))))
   :error-fn
   (lambda (_err)
     (when (= req-id nael-extra-infoview--request-id)
       (setq nael-extra-infoview--state
             (plist-put nael-extra-infoview--state :pending nil))
       (nael-extra-infoview--render)))))

(defun nael-extra-infoview--call-interactive-goals (server uri session-id line col req-id retry)
  "Call `Lean.Widget.getInteractiveGoals' via Lean RPC.
If RETRY is non-nil and the session expired, reconnect once; otherwise fall
back to `$/lean/plainGoal'."
  (let ((pos-params (nael-extra-infoview--position-params uri line col)))
    (jsonrpc-async-request
     server
     :$/lean/rpc/call
     (list :sessionId session-id
           :method "Lean.Widget.getInteractiveGoals"
           :params pos-params
           :textDocument (list :uri uri)
           :position (list :line line :character col))
     :success-fn
     (lambda (resp)
       (when (= req-id nael-extra-infoview--request-id)
         (setq nael-extra-infoview--state
               (plist-put nael-extra-infoview--state :pending nil))
         (if-let* ((goals (and resp (plist-get resp :goals)))
                   ((sequencep goals)))
             (setq nael-extra-infoview--state
                   (plist-put
                    (plist-put nael-extra-infoview--state :goals-mode 'rpc)
                    :goals goals))
           (setq nael-extra-infoview--state
                 (plist-put
                  (plist-put nael-extra-infoview--state :goals-mode nil)
                  :goals nil)))
         (nael-extra-infoview--render)))
     :error-fn
     (lambda (_err)
       (when (= req-id nael-extra-infoview--request-id)
         (remhash (cons server uri) nael-extra-infoview--rpc-sessions)
         (if retry
             (nael-extra-infoview--query-rpc-goals server uri line col req-id nil)
           (nael-extra-infoview--query-plain-goal server uri line col req-id)))))))

(defun nael-extra-infoview--query-rpc-goals (server uri line col req-id retry)
  "Ensure an RPC session for (SERVER . URI) and query interactive goals."
  (if-let* ((session-id (gethash (cons server uri) nael-extra-infoview--rpc-sessions)))
      (nael-extra-infoview--call-interactive-goals
       server uri session-id line col req-id retry)
    (jsonrpc-async-request
     server
     :$/lean/rpc/connect
     (list :uri uri)
     :success-fn
     (lambda (resp)
       (when (= req-id nael-extra-infoview--request-id)
         (if-let* ((sid (and resp (plist-get resp :sessionId))))
             (progn
               (puthash (cons server uri) sid nael-extra-infoview--rpc-sessions)
               (nael-extra-infoview--call-interactive-goals
                server uri sid line col req-id nil))
           (nael-extra-infoview--query-plain-goal server uri line col req-id))))
     :error-fn
     (lambda (_err)
       (when (= req-id nael-extra-infoview--request-id)
         (nael-extra-infoview--query-plain-goal server uri line col req-id))))))

(defun nael-extra-infoview--query-term-goal (server uri line col req-id)
  "Query `$/lean/plainTermGoal' on SERVER for URI at LINE, COL."
  (jsonrpc-async-request
   server
   :$/lean/plainTermGoal
   (nael-extra-infoview--position-params uri line col)
   :success-fn
   (lambda (resp)
     (when (= req-id nael-extra-infoview--request-id)
       (let ((goal (and resp (plist-get resp :goal))))
         (setq nael-extra-infoview--state
               (plist-put nael-extra-infoview--state
                          :term-goal (and (stringp goal)
                                          (not (string-empty-p goal))
                                          goal)))
         (nael-extra-infoview--render))))
   :error-fn #'ignore))

(defun nael-extra-infoview--visible-p ()
  "Return non-nil if the InfoView buffer is currently displayed in a window."
  (when-let* ((buf (get-buffer nael-extra-infoview-buffer-name)))
    (get-buffer-window buf t)))

(defun nael-extra-infoview--refresh-from (buffer line col &optional force)
  "Refresh InfoView from BUFFER at 0-based LINE, COL.
Unless FORCE is non-nil, skips querying when `(BUFFER TICK LINE COL)' matches
`nael-extra-infoview--last-key'."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (let* ((tick (buffer-chars-modified-tick))
             (key (list buffer tick line col))
             (file (if buffer-file-name
                       (file-name-nondirectory buffer-file-name)
                     (buffer-name buffer)))
             (diags nael-extra-eglot-diagnostics)
             (local-msgs (nael-extra-eglot-diagnostics-at-position line diags t))
             (all-msgs (nael-extra-eglot-visible-diagnostics diags))
             (server (and (eglot-managed-p) (eglot-current-server)))
             (uri (nael-extra-infoview--buffer-uri buffer)))
        (when (or force (not (equal key nael-extra-infoview--last-key)))
          (setq nael-extra-infoview--last-key key
                nael-extra-infoview--source-buffer buffer)
          (cl-incf nael-extra-infoview--request-id)
          (let ((req-id nael-extra-infoview--request-id))
            (setq nael-extra-infoview--state
                  (list :buffer buffer
                        :file file
                        :line line
                        :col col
                        :goals-mode (plist-get nael-extra-infoview--state :goals-mode)
                        :goals (plist-get nael-extra-infoview--state :goals)
                        :term-goal (plist-get nael-extra-infoview--state :term-goal)
                        :messages local-msgs
                        :all-messages all-msgs
                        :pending (and server uri t)))
            (nael-extra-infoview--render)
            (when (and server uri (jsonrpc-running-p server))
              (if nael-extra-infoview-use-rpc
                  (nael-extra-infoview--query-rpc-goals server uri line col req-id t)
                (nael-extra-infoview--query-plain-goal server uri line col req-id))
              (nael-extra-infoview--query-term-goal server uri line col req-id))))))))

(defun nael-extra-infoview--refresh-active (&optional force)
  "Refresh the InfoView for the active or pinned Lean buffer."
  (when (and (nael-extra-infoview--visible-p)
             (or force (not nael-extra-infoview--paused)))
    (cond
     (nael-extra-infoview--pinned
      (let ((buf (plist-get nael-extra-infoview--pinned :buffer))
            (line (plist-get nael-extra-infoview--pinned :line))
            (col (plist-get nael-extra-infoview--pinned :col)))
        (when (buffer-live-p buf)
          (nael-extra-infoview--refresh-from buf line col force))))
     ((derived-mode-p 'nael-mode)
      (pcase-let ((`(,line . ,col) (nael-extra-infoview--current-line-col)))
        (nael-extra-infoview--refresh-from (current-buffer) line col force)))
     ((buffer-live-p nael-extra-infoview--source-buffer)
      (with-current-buffer nael-extra-infoview--source-buffer
        (pcase-let ((`(,line . ,col) (nael-extra-infoview--current-line-col)))
          (nael-extra-infoview--refresh-from (current-buffer) line col force)))))))

;;;; Hooks:

(defun nael-extra-infoview--schedule-refresh ()
  "Schedule a debounced InfoView refresh after cursor movement."
  (when (and (not nael-extra-infoview--paused)
             (not nael-extra-infoview--pinned)
             (derived-mode-p 'nael-mode)
             (nael-extra-infoview--visible-p))
    (when (timerp nael-extra-infoview--idle-timer)
      (cancel-timer nael-extra-infoview--idle-timer))
    (let ((buf (current-buffer)))
      (setq nael-extra-infoview--idle-timer
            (run-with-idle-timer
             nael-extra-infoview-idle-delay nil
             (lambda ()
               (when (buffer-live-p buf)
                 (with-current-buffer buf
                   (nael-extra-infoview--refresh-active)))))))))

(defun nael-extra-infoview--on-diagnostics (_diagnostics)
  "Refresh InfoView when diagnostics arrive for the tracked buffer."
  (when (and (not nael-extra-infoview--paused)
             (nael-extra-infoview--visible-p)
             (or (eq (current-buffer) nael-extra-infoview--source-buffer)
                 (eq (current-buffer)
                     (plist-get nael-extra-infoview--pinned :buffer))))
    (nael-extra-infoview--refresh-active t)))

(defun nael-extra-infoview--on-file-progress (processing)
  "Refresh InfoView when Lean finishes elaborating the tracked buffer."
  (when (and (seq-empty-p processing)
             (not nael-extra-infoview--paused)
             (nael-extra-infoview--visible-p)
             (or (eq (current-buffer) nael-extra-infoview--source-buffer)
                 (eq (current-buffer)
                     (plist-get nael-extra-infoview--pinned :buffer))))
    (nael-extra-infoview--refresh-active t)))

;;;; Interactive commands & major mode:

(defun nael-extra-infoview-goto-location ()
  "Jump to the source location at point in the InfoView."
  (interactive)
  (if-let* ((loc (get-text-property (point) 'nael-extra-infoview-location))
            (buf (plist-get loc :buffer))
            ((buffer-live-p buf)))
      (let ((line (plist-get loc :line))
            (col (plist-get loc :col)))
        (pop-to-buffer buf)
        (goto-char (point-min))
        (forward-line line)
        (move-to-column col))
    (user-error "No source location at point")))

(defun nael-extra-infoview-toggle-section ()
  "Collapse or expand the InfoView section at point."
  (interactive)
  (let ((sec (or (get-text-property (point) 'nael-extra-infoview-section)
                 (save-excursion
                   (let ((p (previous-single-property-change (point) 'nael-extra-infoview-section)))
                     (and p (get-text-property (max (point-min) (1- p))
                                               'nael-extra-infoview-section)))))))
    (unless sec
      (user-error "No section at point"))
    (if (memq sec nael-extra-infoview--collapsed-sections)
        (setq nael-extra-infoview--collapsed-sections
              (delq sec nael-extra-infoview--collapsed-sections))
      (push sec nael-extra-infoview--collapsed-sections))
    (nael-extra-infoview--render)))

(defun nael-extra-infoview-next-section ()
  "Move point to the next section header in the InfoView."
  (interactive)
  (let ((pos (next-single-property-change (point) 'nael-extra-infoview-section)))
    (while (and pos (not (get-text-property pos 'nael-extra-infoview-section)))
      (setq pos (next-single-property-change pos 'nael-extra-infoview-section)))
    (when pos (goto-char pos))))

(defun nael-extra-infoview-prev-section ()
  "Move point to the previous section header in the InfoView."
  (interactive)
  (let ((pos (previous-single-property-change (point) 'nael-extra-infoview-section)))
    (while (and pos (> pos (point-min))
                (not (get-text-property pos 'nael-extra-infoview-section)))
      (setq pos (previous-single-property-change pos 'nael-extra-infoview-section)))
    (when (and pos (get-text-property pos 'nael-extra-infoview-section))
      (goto-char pos))))

;;;###autoload
(defun nael-extra-infoview-refresh ()
  "Force-refresh the Lean InfoView immediately."
  (interactive)
  (nael-extra-infoview--refresh-active t))

;;;###autoload
(defun nael-extra-infoview-toggle-pause ()
  "Toggle pausing automatic Lean InfoView updates."
  (interactive)
  (setq nael-extra-infoview--paused (not nael-extra-infoview--paused))
  (nael-extra-infoview--render)
  (unless nael-extra-infoview--paused
    (nael-extra-infoview--refresh-active t))
  (message "Lean InfoView: %s" (if nael-extra-infoview--paused "paused" "resumed")))

;;;###autoload
(defun nael-extra-infoview-toggle-pin ()
  "Pin or unpin the Lean InfoView to the current cursor position."
  (interactive)
  (if nael-extra-infoview--pinned
      (progn
        (setq nael-extra-infoview--pinned nil)
        (nael-extra-infoview--refresh-active t)
        (message "Lean InfoView: unpinned"))
    (let ((buf (if (derived-mode-p 'nael-mode)
                   (current-buffer)
                 nael-extra-infoview--source-buffer)))
      (unless (buffer-live-p buf)
        (user-error "No active Lean buffer to pin"))
      (with-current-buffer buf
        (pcase-let ((`(,line . ,col) (nael-extra-infoview--current-line-col)))
          (setq nael-extra-infoview--pinned
                (list :buffer buf :line line :col col))
          (nael-extra-infoview--refresh-from buf line col t)
          (message "Lean InfoView: pinned at %s:%d:%d"
                   (buffer-name buf) (1+ line) col))))))

(defvar-keymap nael-extra-infoview-mode-map
  :parent special-mode-map
  "g"   #'nael-extra-infoview-refresh
  "p"   #'nael-extra-infoview-toggle-pause
  "P"   #'nael-extra-infoview-toggle-pin
  "TAB" #'nael-extra-infoview-toggle-section
  "RET" #'nael-extra-infoview-goto-location
  "n"   #'nael-extra-infoview-next-section
  "M-p" #'nael-extra-infoview-prev-section)

(define-derived-mode nael-extra-infoview-mode special-mode "Lean-InfoView"
  "Major mode for the Lean 4 InfoView buffer.

\\{nael-extra-infoview-mode-map}"
  (setq-local truncate-lines nil)
  (setq-local word-wrap t)
  (setq-local header-line-format
              " Lean InfoView  [g] refresh  [p] pause  [P] pin  [TAB] fold  [RET] jump"))

;;;###autoload
(defun nael-extra-infoview-open ()
  "Open and display the Lean InfoView side window."
  (interactive)
  (let* ((src (when (derived-mode-p 'nael-mode) (current-buffer)))
         (buf (get-buffer-create nael-extra-infoview-buffer-name)))
    (with-current-buffer buf
      (unless (derived-mode-p 'nael-extra-infoview-mode)
        (nael-extra-infoview-mode)))
    (display-buffer-in-side-window
     buf
     `((side . right)
       (slot . 0)
       (window-width . ,nael-extra-infoview-window-width)
       (preserve-size . (t . nil))))
    (when src
      (with-current-buffer src
        (nael-extra-infoview--refresh-active t)))))

;;;###autoload
(defun nael-extra-infoview-close ()
  "Close the Lean InfoView window if visible."
  (interactive)
  (when-let* ((win (nael-extra-infoview--visible-p)))
    (delete-window win)))

;;;###autoload
(defun nael-extra-infoview-toggle ()
  "Toggle visibility of the Lean InfoView side window."
  (interactive)
  (if (nael-extra-infoview--visible-p)
      (nael-extra-infoview-close)
    (nael-extra-infoview-open)))

(defun nael-extra-infoview-enable-hooks ()
  "Install buffer-local InfoView tracking hooks in the current `nael-mode' buffer."
  (add-hook 'post-command-hook #'nael-extra-infoview--schedule-refresh nil t)
  (add-hook 'nael-extra-eglot-diagnostics-functions
            #'nael-extra-infoview--on-diagnostics nil t)
  (add-hook 'nael-extra-eglot-file-progress-functions
            #'nael-extra-infoview--on-file-progress nil t))

(defun nael-extra-infoview-disable-hooks ()
  "Remove buffer-local InfoView tracking hooks from the current buffer."
  (remove-hook 'post-command-hook #'nael-extra-infoview--schedule-refresh t)
  (remove-hook 'nael-extra-eglot-diagnostics-functions
               #'nael-extra-infoview--on-diagnostics t)
  (remove-hook 'nael-extra-eglot-file-progress-functions
               #'nael-extra-infoview--on-file-progress t))

(provide 'nael-extra-infoview)

;;; nael-extra-infoview.el ends here
