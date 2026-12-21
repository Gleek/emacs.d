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

(ert-deftest agenda-filter-modes-cycle ()
  (let ((+agenda-filter-mode 'default)
        (redraws 0))
    (cl-letf (((symbol-function 'org-agenda-redo-all)
               (lambda () (cl-incf redraws))))
      (dolist (expected '(no-work-hours all default))
        (+agenda-toggle-skips)
        (should (eq +agenda-filter-mode expected)))
      (should (= redraws 3)))))

(ert-deftest agenda-work-mode-bypasses-only-work-hours ()
  (cl-letf (((symbol-function 'decode-time)
             (lambda (&rest _) '(0 0 12 16 11 2026 1 nil nil))))
    (dolist (entry '("* TODO Errand :errand:"
                     "* TODO Business :business:"
                     "* TODO Scheduled :work:\nSCHEDULED: <2099-01-01 Thu>"
                     "* TODO Future :work:\n<2099-01-01 Thu 10:00>"
                     "* BLOCKED Parent\n** TODO Child"))
      (with-temp-buffer
        (org-mode)
        (insert entry "\n")
        (goto-char (point-max))
        (re-search-backward "^\\*+ TODO")
        (let ((+agenda-filter-mode 'default))
          (should (save-excursion (+agenda-skip))))
        (let ((+agenda-filter-mode 'no-work-hours))
          (if (string-match-p ":\\(errand\\|business\\):" entry)
              (should-not (save-excursion (+agenda-skip)))
            (should (save-excursion (+agenda-skip)))))
        (let ((+agenda-filter-mode 'all))
          (should-not (+agenda-skip)))))))

(ert-deftest agenda-work-mode-preserves-day-filters ()
  (dolist (entry '("* TODO Work :work:" "* DONE Work :work:" "* TODO Personal"))
    (with-temp-buffer
      (org-mode)
      (insert entry "\n<2099-01-01 Thu 10:00>\n")
      (goto-char (point-min))
      (dolist (+agenda-filter-mode '(default no-work-hours))
        (should (+agenda-day-skip)))
      (let ((+agenda-filter-mode 'all))
        (should-not (+agenda-day-skip))))))

(provide 'core-gtd-tests)
;;; core-gtd-tests.el ends here
