;;; blood-ts-mode.el --- Tree-sitter support for Blood  -*- lexical-binding: t; -*-

;; Author: Yuan Wang
;; Keywords: blood languages tree-sitter
;; Package-Requires: ((emacs "29.1"))

;;; Commentary:

;; Major mode for the Blood programming language powered by Emacs's
;; built-in `treesit' library and the official `tree-sitter-blood'
;; grammar (https://github.com/anomalyco/tree-sitter-blood).

;;; Code:

(require 'treesit)
(require 'prog-mode)

(declare-function treesit-parser-create "treesit.c")
(declare-function treesit-node-child-by-field-name "treesit.c")
(declare-function treesit-node-text "treesit.c")
(declare-function treesit-node-type "treesit.c")

(defgroup blood-ts nil
  "Major mode for editing Blood code using tree-sitter."
  :prefix "blood-ts-mode-"
  :group 'languages)

(defcustom blood-ts-mode-indent-offset 4
  "Number of spaces for each indentation step in `blood-ts-mode'."
  :type 'integer
  :safe #'integerp
  :group 'blood-ts)

(defvar blood-ts-mode--syntax-table
  (let ((table (make-syntax-table)))
    ;; Blood only has `//' line comments and `///' doc comments (no `/* */').
    (modify-syntax-entry ?/ ". 12" table)
    (modify-syntax-entry ?\n ">" table)
    (modify-syntax-entry ?\" "\"" table)
    (modify-syntax-entry ?\\ "\\" table)
    (modify-syntax-entry ?\' "." table)
    (modify-syntax-entry ?_ "_" table)
    (modify-syntax-entry ?+ "." table)
    (modify-syntax-entry ?- "." table)
    (modify-syntax-entry ?* "." table)
    (modify-syntax-entry ?% "." table)
    (modify-syntax-entry ?& "." table)
    (modify-syntax-entry ?| "." table)
    (modify-syntax-entry ?^ "." table)
    (modify-syntax-entry ?! "." table)
    (modify-syntax-entry ?~ "." table)
    (modify-syntax-entry ?= "." table)
    (modify-syntax-entry ?< "." table)
    (modify-syntax-entry ?> "." table)
    (modify-syntax-entry ?? "." table)
    (modify-syntax-entry ?@ "'" table)
    table)
  "Syntax table for `blood-ts-mode'.")

(defvar blood-ts-mode--keywords
  '("namespace" "struct" "enum" "const" "test" "prop"
    "trait" "impl" "type" "service" "shareable" "extern"
    "default" "layer" "bundle" "linear" "dyn"
    "requires" "ensures" "needs" "fails" "where"
    "let" "mut" "move" "view" "is" "as" "in" "from"
    "catch" "provide" "defer" "errdefer" "fn"
    "if" "else" "match" "loop" "while" "for"
    "continue" "return" "break" "try" "assert" "fail"
    "scope" "fork" "all" "race" "race_ok" "with_timeout")
  "Blood keywords for tree-sitter font-locking.")

(defvar blood-ts-mode--operators
  '("+" "-" "*" "/" "%" "&" "|" "^" "!" "~"
    ".." "..=" "..." "->" "=>"
    "==" "!=" "<=" ">=" "<<" ">>" "&&" "||" "??"
    "+=" "-=" "*=" "/=" "%=" "&=" "|=" "^=" "<<=" ">>="
    "=" "<" ">" "?")
  "Blood operators for tree-sitter font-locking.")

(defvar blood-ts-mode--font-lock-settings
  (treesit-font-lock-rules
   :language 'blood
   :feature 'comment
   '((doc_comment) @font-lock-doc-face
     (line_comment) @font-lock-comment-face
     (shebang) @font-lock-comment-face)

   :language 'blood
   :feature 'keyword
   `((visibility) @font-lock-keyword-face
     (quote_open) @font-lock-keyword-face
     [,@blood-ts-mode--keywords] @font-lock-keyword-face)

   :language 'blood
   :feature 'string
   '((string) @font-lock-string-face
     (raw_string) @font-lock-string-face
     (block_string) @font-lock-string-face
     (bytes_string) @font-lock-string-face
     (c_string) @font-lock-string-face
     (char) @font-lock-string-face)

   :language 'blood
   :feature 'escape-sequence
   :override t
   '((escape_sequence) @font-lock-escape-face
     (string_dollar) @font-lock-escape-face
     (interpolation_name) @font-lock-variable-use-face
     (dollar_hole) @font-lock-misc-punctuation-face)

   :language 'blood
   :feature 'number
   '((number) @font-lock-number-face)

   :language 'blood
   :feature 'constant
   '((boolean) @font-lock-constant-face
     (manifest_item ["Package" "Workspace"] @font-lock-type-face))

   :language 'blood
   :feature 'builtin
   '((self) @font-lock-builtin-face
     (self_type) @font-lock-builtin-face
     (scalar_type) @font-lock-builtin-face
     ((type_segment (identifier) @font-lock-builtin-face)
      (:match "\\`\\(?:simd\\|buf\\)\\'" @font-lock-builtin-face)))

   :language 'blood
   :feature 'attribute
   '((attribute) @font-lock-preprocessor-face
     (pin) @font-lock-preprocessor-face)

   :language 'blood
   :feature 'definition
   '((fn_item name: [(identifier) (raw_identifier)] @font-lock-function-name-face)
     (struct_item name: [(identifier) (raw_identifier)] @font-lock-type-face)
     (enum_item name: [(identifier) (raw_identifier)] @font-lock-type-face)
     (trait_item name: [(identifier) (raw_identifier)] @font-lock-type-face)
     (type_item name: [(identifier) (raw_identifier)] @font-lock-type-face)
     (service_item name: [(identifier) (raw_identifier)] @font-lock-type-face)
     (layer_item name: [(identifier) (raw_identifier)] @font-lock-type-face)
     (bundle_item name: [(identifier) (raw_identifier)] @font-lock-type-face)
     (const_item name: [(identifier) (raw_identifier)] @font-lock-constant-face)
     (variant name: [(identifier) (raw_identifier)] @font-lock-constant-face)
     (namespace_item [(identifier) (raw_identifier)] @font-lock-constant-face))

   :language 'blood
   :feature 'type
   '((type_path) @font-lock-type-face
     (type_parameter name: [(identifier) (raw_identifier)] @font-lock-type-face))

   :language 'blood
   :feature 'function
   '((call_expr
      function: (primary (path (path_segment (identifier) @font-lock-function-call-face))))
     (call_expr
      function: (member_expr property: (identifier) @font-lock-function-call-face))
     (generic_call_expr
      function: (primary (path (path_segment (identifier) @font-lock-function-call-face))))
     (generic_call_expr
      function: (member_expr property: (identifier) @font-lock-function-call-face)))

   :language 'blood
   :feature 'constructor
   '((construct_expr
      (path (path_segment (identifier) @font-lock-type-face)))
     (construct_expr
      (member_expr property: (identifier) @font-lock-type-face))
     (implicit_variant) @font-lock-constant-face)

   :language 'blood
   :feature 'property
   '((member_expr property: [(identifier) (raw_identifier)] @font-lock-property-use-face)
     (field name: [(identifier) (raw_identifier)] @font-lock-property-name-face)
     (field_initializer name: [(identifier) (raw_identifier)] @font-lock-property-use-face))

   :language 'blood
   :feature 'variable
   '((parameter name: [(identifier) (raw_identifier)] @font-lock-variable-name-face)
     (closure_parameter name: [(identifier) (raw_identifier)] @font-lock-variable-name-face)
     (block_params name: [(identifier) (raw_identifier)] @font-lock-variable-name-face)
     (let_member name: [(identifier) (raw_identifier)] @font-lock-variable-name-face)
     (raw_identifier) @font-lock-variable-use-face)

   :language 'blood
   :feature 'operator
   `([,@blood-ts-mode--operators] @font-lock-operator-face)

   :language 'blood
   :feature 'bracket
   '(["(" ")" "[" "]" "{" "}"] @font-lock-bracket-face)

   :language 'blood
   :feature 'delimiter
   '(["," ";" ":" "::" "."] @font-lock-delimiter-face))
  "Tree-sitter font-lock settings for `blood-ts-mode'.")

(defvar blood-ts-mode--indent-rules
  `((blood
     ((parent-is "source_file") column-0 0)
     ((node-is "}") parent-bol 0)
     ((node-is ")") parent-bol 0)
     ((node-is "]") parent-bol 0)
     ((node-is ">") parent-bol 0)
     ;; Keep stacked attributes/pins and item headers aligned with the item start.
     ((node-is ,(rx bos (or "attribute" "pin" "visibility"
                            "linear" "shareable" "extern"
                            "struct" "enum" "service" "layer"
                            "trait" "impl" "fn" "const" "type"
                            "bundle" "test" "prop")
                    eos))
      parent-bol 0)
     ((parent-is "block") parent-bol blood-ts-mode-indent-offset)
     ((parent-is "parameters") parent-bol blood-ts-mode-indent-offset)
     ((parent-is "type_parameters") parent-bol blood-ts-mode-indent-offset)
     ((parent-is "type_arguments") parent-bol blood-ts-mode-indent-offset)
     ((parent-is "list_expr") parent-bol blood-ts-mode-indent-offset)
     ((parent-is "map_literal") parent-bol blood-ts-mode-indent-offset)
     ((parent-is "tuple_expr") parent-bol blood-ts-mode-indent-offset)
     ((parent-is "match_expr") parent-bol blood-ts-mode-indent-offset)
     ((parent-is "catch_expr") parent-bol blood-ts-mode-indent-offset)
     ((parent-is "struct_item") parent-bol blood-ts-mode-indent-offset)
     ((parent-is "enum_item") parent-bol blood-ts-mode-indent-offset)
     ((parent-is "service_item") parent-bol blood-ts-mode-indent-offset)
     ((parent-is "layer_item") parent-bol blood-ts-mode-indent-offset)
     ((parent-is "trait_item") parent-bol blood-ts-mode-indent-offset)
     ((parent-is "impl_item") parent-bol blood-ts-mode-indent-offset)
     ((parent-is "manifest_item") parent-bol blood-ts-mode-indent-offset)
     ((parent-is "construct_expr") parent-bol blood-ts-mode-indent-offset)
     ((parent-is "brace_list") parent-bol blood-ts-mode-indent-offset)
     ((parent-is "call_expr") parent-bol blood-ts-mode-indent-offset)
     ((parent-is "generic_call_expr") parent-bol blood-ts-mode-indent-offset)
     ((parent-is "all_expr") parent-bol blood-ts-mode-indent-offset)
     ((parent-is "race_expr") parent-bol blood-ts-mode-indent-offset)
     ((parent-is "race_ok_expr") parent-bol blood-ts-mode-indent-offset)
     ((parent-is "variant") parent-bol blood-ts-mode-indent-offset)
     ((parent-is "block_string") no-indent 0)
     (no-node parent-bol 0)))
  "Tree-sitter indentation rules for `blood-ts-mode'.")

(defun blood-ts-mode--defun-name (node)
  "Return the defun name of NODE, or nil if it has none."
  (pcase (treesit-node-type node)
    ("impl_item"
     (let ((trait (treesit-node-child-by-field-name node "trait"))
           (type (treesit-node-child-by-field-name node "type")))
       (when (and trait type)
         (format "%s for %s"
                 (treesit-node-text trait t)
                 (treesit-node-text type t)))))
    ("test_item"
     (when-let* ((name (treesit-node-child-by-field-name node "name")))
       (string-trim (treesit-node-text name t) "\"" "\"")))
    (_
     (when-let* ((name (treesit-node-child-by-field-name node "name")))
       (treesit-node-text name t)))))

(defvar blood-ts-mode--defun-type-regexp
  (regexp-opt '("fn_item" "struct_item" "enum_item" "trait_item" "impl_item"
                "type_item" "const_item" "service_item" "layer_item"
                "bundle_item" "test_item"))
  "Regexp matching tree-sitter node types treated as defuns in Blood.")

;;;###autoload
(define-derived-mode blood-ts-mode prog-mode "Blood"
  "Major mode for editing Blood code, powered by tree-sitter."
  :group 'blood-ts
  :syntax-table blood-ts-mode--syntax-table

  (when (treesit-ready-p 'blood)
    (treesit-parser-create 'blood)

    ;; Comments
    (setq-local comment-start "// ")
    (setq-local comment-end "")
    (setq-local comment-start-skip "\\(?://+\\)\\s-*")

    ;; Font-lock
    (setq-local treesit-font-lock-settings blood-ts-mode--font-lock-settings)
    (setq-local treesit-font-lock-feature-list
                '((comment definition)
                  (keyword string type)
                  (attribute builtin constant escape-sequence number
                             property variable function constructor)
                  (bracket delimiter operator)))

    ;; Indentation
    (setq-local treesit-simple-indent-rules blood-ts-mode--indent-rules)

    ;; Navigation & Imenu
    (setq-local treesit-defun-type-regexp blood-ts-mode--defun-type-regexp)
    (setq-local treesit-defun-name-function #'blood-ts-mode--defun-name)
    (setq-local treesit-simple-imenu-settings
                '(("Function" "\\`fn_item\\'" nil nil)
                  ("Struct" "\\`struct_item\\'" nil nil)
                  ("Enum" "\\`enum_item\\'" nil nil)
                  ("Trait" "\\`trait_item\\'" nil nil)
                  ("Impl" "\\`impl_item\\'" nil nil)
                  ("Service" "\\`service_item\\'" nil nil)
                  ("Layer" "\\`layer_item\\'" nil nil)
                  ("Bundle" "\\`bundle_item\\'" nil nil)
                  ("Type" "\\`type_item\\'" nil nil)
                  ("Const" "\\`const_item\\'" nil nil)
                  ("Test" "\\`test_item\\'" nil nil)))

    (setq-local treesit-thing-settings
                `((blood
                   (defun ,blood-ts-mode--defun-type-regexp)
                   (sexp (not ,(rx bos (or "(" ")" "[" "]" "{" "}" "," ";") eos)))
                   (list ,(rx bos (or "block" "parameters" "type_parameters"
                                      "type_arguments" "list_expr" "tuple_expr"
                                      "match_expr" "brace_list" "construct_expr")
                              eos))
                   (comment ,(rx bos (or "line_comment" "doc_comment") eos))
                   (string ,(rx bos (or "string" "raw_string" "block_string"
                                        "bytes_string" "c_string" "char")
                                eos))
                   (text ,(rx bos (or "line_comment" "doc_comment"
                                      "string" "raw_string" "block_string")
                              eos)))))

    (treesit-major-mode-setup)))

;;;###autoload
(add-to-list 'auto-mode-alist '("\\.blood\\'" . blood-ts-mode))

(provide 'blood-ts-mode)
;;; blood-ts-mode.el ends here
