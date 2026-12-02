;;; nael-x-test.el --- ERT tests for nael-x  -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(require 'nael-x)

(ert-deftest nael-x-test-diagnostic-lines ()
  (let ((single '(:range (:start (:line 5 :character 0)
                          :end (:line 5 :character 10))))
        (col0-end '(:range (:start (:line 5 :character 0)
                            :end (:line 7 :character 0)))))
    (should (equal (nael-x-eglot-diagnostic-lines single) '(5 . 5)))
    (should (equal (nael-x-eglot-diagnostic-lines col0-end) '(5 . 6)))))

(ert-deftest nael-x-test-processing-range-p ()
  (let ((proc (vector '(:range (:start (:line 10 :character 0)
                                :end (:line 15 :character 0))
                        :kind 1))))
    (should (nael-x-eglot-processing-range-p proc 12 12))
    (should (nael-x-eglot-processing-range-p proc 8 10))
    (should-not (nael-x-eglot-processing-range-p proc 0 9))
    (should-not (nael-x-eglot-processing-range-p proc 16 20))
    (should-not (nael-x-eglot-processing-range-p [] 10 15))))

(ert-deftest nael-x-test-eval-overlay-rendering ()
  (with-temp-buffer
    (insert "def x := 1\n#eval x + 2\n")
    (nael-mode)
    (nael-x-eval-overlay-mode 1)
    (let ((diags (vector
                  '(:range (:start (:line 1 :character 0)
                            :end (:line 1 :character 5))
                    :severity 3
                    :message "3\n"))))
      (setq nael-x-eglot-diagnostics diags)
      (nael-x-eval--update-overlays diags)
      (should (= (length nael-x-eval--overlays) 1))
      (let ((ov (car nael-x-eval--overlays)))
        (should (equal (overlay-get ov 'nael-x-eval-message) "3"))
        (should (string-match-p "⇒ 3" (overlay-get ov 'after-string)))))))

(ert-deftest nael-x-test-eval-overlay-multiline-badge ()
  (let ((str (nael-x-eval--format-overlay-text "line1\nline2\nline3" 3)))
    (should (string-match-p "⇒ line1 \\[\\+2 lines\\]" str))))

(ert-deftest nael-x-test-repl-classify-input ()
  (should (equal (nael-x-repl-classify-input "1 + 1")
                 '(:kind query :code "#eval (1 + 1)")))
  (should (equal (nael-x-repl-classify-input "#eval 1 + 1")
                 '(:kind query :code "#eval 1 + 1")))
  (should (equal (nael-x-repl-classify-input ":t Nat.add")
                 '(:kind query :code "#check Nat.add")))
  (should (equal (nael-x-repl-classify-input ":p Nat")
                 '(:kind query :code "#print Nat")))
  (should (equal (nael-x-repl-classify-input "def foo := 42")
                 '(:kind decl :code "def foo := 42")))
  (should (equal (nael-x-repl-classify-input ":reset")
                 '(:kind meta :meta reset))))

(ert-deftest nael-x-test-repl-build-document ()
  (with-temp-buffer
    (setq-local nael-x-repl--imports '("import Mathlib"))
    (setq-local nael-x-repl--decls '("def a := 1"))
    (let ((doc (nael-x-repl--build-document "#eval a + 1")))
      (should (equal (plist-get doc :text)
                     "import Mathlib\n\ndef a := 1\n\n#eval a + 1\n"))
      (should (= (plist-get doc :start-line) 4))
      (should (= (plist-get doc :end-line) 4)))))

(ert-deftest nael-x-test-repl-extract-imports ()
  (with-temp-buffer
    (insert "/-\n  import Ignored.Comment\n-/\nimport Mathlib\n-- import Also.Ignored\nimport Quests.Q01\n")
    (nael-mode)
    (should (equal (nael-x-repl--extract-imports (current-buffer))
                   '("import Mathlib" "import Quests.Q01")))))

(provide 'nael-x-test)

;;; nael-x-test.el ends here
