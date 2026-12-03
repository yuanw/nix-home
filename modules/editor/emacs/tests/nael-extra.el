;;; nael-extra-test.el --- ERT tests for nael-extra  -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(require 'nael-extra)

(ert-deftest nael-extra-test-diagnostic-lines ()
  (let ((single '(:range (:start (:line 5 :character 0)
                          :end (:line 5 :character 10))))
        (col0-end '(:range (:start (:line 5 :character 0)
                            :end (:line 7 :character 0)))))
    (should (equal (nael-extra-eglot-diagnostic-lines single) '(5 . 5)))
    (should (equal (nael-extra-eglot-diagnostic-lines col0-end) '(5 . 6)))))

(ert-deftest nael-extra-test-processing-range-p ()
  (let ((proc (vector '(:range (:start (:line 10 :character 0)
                                :end (:line 15 :character 0))
                        :kind 1))))
    (should (nael-extra-eglot-processing-range-p proc 12 12))
    (should (nael-extra-eglot-processing-range-p proc 8 10))
    (should-not (nael-extra-eglot-processing-range-p proc 0 9))
    (should-not (nael-extra-eglot-processing-range-p proc 16 20))
    (should-not (nael-extra-eglot-processing-range-p [] 10 15))))

(ert-deftest nael-extra-test-eval-overlay-rendering ()
  (with-temp-buffer
    (insert "def x := 1\n#eval x + 2\n")
    (nael-mode)
    (nael-extra-eval-overlay-mode 1)
    (let ((diags (vector
                  '(:range (:start (:line 1 :character 0)
                            :end (:line 1 :character 5))
                    :severity 3
                    :message "3\n"))))
      (setq nael-extra-eglot-diagnostics diags)
      (nael-extra-eval--update-overlays diags)
      (should (= (length nael-extra-eval--overlays) 1))
      (let ((ov (car nael-extra-eval--overlays)))
        (should (equal (overlay-get ov 'nael-extra-eval-message) "3"))
        (should (string-match-p "⇒ 3" (overlay-get ov 'after-string)))))))

(ert-deftest nael-extra-test-eval-overlay-multiline-badge ()
  (let ((str (nael-extra-eval--format-overlay-text "line1\nline2\nline3" 3)))
    (should (string-match-p "⇒ line1 \\[\\+2 lines\\]" str))))

(ert-deftest nael-extra-test-repl-classify-input ()
  (should (equal (nael-extra-repl-classify-input "1 + 1")
                 '(:kind query :code "#eval (1 + 1)")))
  (should (equal (nael-extra-repl-classify-input "#eval 1 + 1")
                 '(:kind query :code "#eval 1 + 1")))
  (should (equal (nael-extra-repl-classify-input ":t Nat.add")
                 '(:kind query :code "#check Nat.add")))
  (should (equal (nael-extra-repl-classify-input ":p Nat")
                 '(:kind query :code "#print Nat")))
  (should (equal (nael-extra-repl-classify-input "def foo := 42")
                 '(:kind decl :code "def foo := 42")))
  (should (equal (nael-extra-repl-classify-input ":reset")
                 '(:kind meta :meta reset))))

(ert-deftest nael-extra-test-repl-build-document ()
  (with-temp-buffer
    (setq-local nael-extra-repl--imports '("import Mathlib"))
    (setq-local nael-extra-repl--decls '("def a := 1"))
    (let ((doc (nael-extra-repl--build-document "#eval a + 1")))
      (should (equal (plist-get doc :text)
                     "import Mathlib\n\ndef a := 1\n\n#eval a + 1\n"))
      (should (= (plist-get doc :start-line) 4))
      (should (= (plist-get doc :end-line) 4)))))

(ert-deftest nael-extra-test-repl-extract-imports ()
  (with-temp-buffer
    (insert "/-\n  import Ignored.Comment\n-/\nimport Mathlib\n-- import Also.Ignored\nimport Quests.Q01\n")
    (nael-mode)
    (should (equal (nael-extra-repl--extract-imports (current-buffer))
                   '("import Mathlib" "import Quests.Q01")))))

(ert-deftest nael-extra-test-diagnostics-at-position-accomplished ()
  (let ((diags (vector
                '(:range (:start (:line 55 :character 0) :end (:line 56 :character 0))
                  :fullRange (:start (:line 55 :character 0) :end (:line 63 :character 25))
                  :isSilent t
                  :leanTags [2]
                  :severity 3
                  :message "Goals accomplished!")
                '(:range (:start (:line 76 :character 0) :end (:line 76 :character 12))
                  :severity 3
                  :message "1269"))))
    ;; Inside proof body (line 57): includes Goals accomplished! when requested.
    (should (= (length (nael-extra-eglot-diagnostics-at-position 57 diags t)) 1))
    (should (= (length (nael-extra-eglot-diagnostics-at-position 57 diags nil)) 0))
    ;; Visible diagnostics (All Messages) excludes silent Goals accomplished!
    (should (= (length (nael-extra-eglot-visible-diagnostics diags)) 1))
    (should (equal (plist-get (car (nael-extra-eglot-visible-diagnostics diags)) :message)
                   "1269"))))

(ert-deftest nael-extra-test-infoview-tagged-text-diff ()
  (let* ((tt '(:append
               [(:text "n ≤ ")
                (:tag [(:diffStatus "wasChanged")
                       (:text "((n - 1).sqrt + 1) * ((n - 1).sqrt + 1)")])]))
         (rendered (nael-extra-infoview-render-tagged-text tt)))
    (should (equal (substring-no-properties rendered)
                   "n ≤ ((n - 1).sqrt + 1) * ((n - 1).sqrt + 1)"))
    (should-not (get-text-property 0 'face rendered))
    (should (eq (get-text-property 4 'face rendered)
                'nael-extra-infoview-diff-inserted-face))))

(ert-deftest nael-extra-test-infoview-render-sections ()
  (let ((nael-extra-infoview-buffer-name "*nael-extra-test-infoview*")
        (nael-extra-infoview--collapsed-sections nil)
        (nael-extra-infoview--paused nil)
        (nael-extra-infoview--pinned nil)
        (nael-extra-infoview--state
         (list :file "Q01.lean"
               :line 57
               :col 14
               :goals-mode 'rpc
               :goals (vector
                       '(:userName "inl"
                         :goalPrefix "⊢ "
                         :hyps [(:names ["n"]
                                 :type (:text "ℕ"))]
                         :type (:append [(:text "n ≤ ")
                                         (:tag [(:diffStatus "wasInserted")
                                                (:text "k * k")])])))
               :term-goal "```lean\n⊢ ∀ (a : ℕ), a ^ 2 = a * a\n```"
               :messages (list '(:range (:start (:line 55 :character 0)
                                         :end (:line 55 :character 7))
                                 :leanTags [2]
                                 :isSilent t
                                 :severity 3
                                 :message "Goals accomplished!"))
               :all-messages (list '(:range (:start (:line 76 :character 0)
                                             :end (:line 76 :character 12))
                                     :severity 3
                                     :message "1269")))))
    (unwind-protect
        (progn
          (with-current-buffer (get-buffer-create nael-extra-infoview-buffer-name)
            (nael-extra-infoview-mode))
          (nael-extra-infoview--render)
          (with-current-buffer nael-extra-infoview-buffer-name
            (let ((text (buffer-string)))
              (should (string-match-p "Q01\\.lean:58:14" text))
              (should (string-match-p "Tactic state" text))
              (should (string-match-p "1 goal" text))
              (should (string-match-p "case inl" text))
              (should (string-match-p "n : ℕ" text))
              (should (string-match-p "⊢ n ≤ k \\* k" text))
              (should (string-match-p "Expected type" text))
              (should (string-match-p "Messages (1)" text))
              (should (string-match-p "Goals accomplished!" text))
              (should (string-match-p "All Messages (1)" text))
              (should (string-match-p "Q01\\.lean:77:0" text))
              (should (string-match-p "1269" text)))))
      (when-let* ((b (get-buffer nael-extra-infoview-buffer-name)))
        (kill-buffer b)))))

(provide 'nael-extra-test)

;;; nael-extra-test.el ends here
