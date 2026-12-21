;;; core-gtd-tests.el --- GTD tests -*- lexical-binding: t; -*-

(require 'ert)
(require 'cl-lib)
(require 'org)

(ert-deftest worklog-week-only-and-repeat ()
  (with-temp-buffer
    (org-mode)
    (+org-insert-date-tree)
    (let ((expected (format-time-string
                     "\n* %Y\n** %B\n*** summary\n\n*** Week %W\n**** goals\n**** summary\n")))
      (should (equal (buffer-string) expected))
      (should (looking-at "\\*\\*\\* Week"))
      (+org-insert-date-tree)
      (should (equal (buffer-string) expected)))))

(ert-deftest worklog-existing-tree-and-day-target ()
  (with-temp-buffer
    (org-mode)
    (insert (format-time-string
             "* %Y\n** %B\n*** Week %W\n**** [%Y-%m-%d %a] [/]\n- [ ] Existing\n**** Later day\n- [ ] Later\n** Other month\n*** Keep me\n"))
    (+org-insert-date-tree t)
    (let ((destination (current-buffer)))
      (with-temp-buffer
        (org-mode)
        (insert "* Source task\n")
        (cl-letf (((symbol-function 'find-file-noselect)
                   (lambda (&rest _) destination))
                  ((symbol-function 'org-id-get-create) (lambda () "test-id"))
                  ((symbol-function 'org-store-link) (lambda (&rest _) "New")))
          (+org-item-to-worklog (copy-marker (point-min))))))
    (should (string-match-p "\\*\\*\\* summary\n\\*\\*\\* Week" (buffer-string)))
    (should (string-match-p "\\*\\*\\*\\* goals\n\\*\\*\\*\\* summary\n\\*\\*\\*\\* \\[" (buffer-string)))
    (should (string-match-p "- \\[ \\] Existing\n- \\[ \\] New\n\\*\\*\\*\\* Later day" (buffer-string)))
    (should (string-match-p "\\[0/2\\]" (buffer-string)))
    (let ((before (buffer-string)))
      (+org-insert-date-tree t)
      (should (equal (buffer-string) before)))))

(ert-deftest worklog-preserves-section-notes ()
  (with-temp-buffer
    (org-mode)
    (insert (format-time-string
             "* %Y\n** %B\n*** summary\nMonth notes\n*** Week %W\n**** goals\nGoal notes\n***** Nested goal\n**** [%Y-%m-%d %a] [0/0]\n"))
    (+org-insert-date-tree t)
    (should (string-match-p "Month notes\n\\*\\*\\* Week" (buffer-string)))
    (should (string-match-p "Goal notes\n\\*\\*\\*\\*\\* Nested goal\n\\*\\*\\*\\* summary\n\\*\\*\\*\\* \\[" (buffer-string)))))

(provide 'core-gtd-tests)
;;; core-gtd-tests.el ends here
