;;; dojo-language-test.el --- Offline learner language tests -*- lexical-binding: t; -*-

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'dojo)
(require 'clankers)
(require 'dojo-sensei)
(require 'dojo-drill)

(ert-deftest dojo-language-validates-script-and-native-recipes ()
  (let* ((spec '((status . "kata") (title . "Example") (lang . "example")
                 (recipe . "script") (solution_file . "solution.example")
                 (test_file . "tests.example") (instructions . "Instructions")
                 (solution_code . "stub") (reference_solution . "solved") (test_code . "tests")))
         (check (lambda (&rest fields)
                  (plist-get (dojo-sensei-validate-exercise-payload
                              (append fields spec) :standalone) :ok))))
    (cl-letf (((symbol-function 'executable-find) (lambda (_tool) nil)))
      (should-not (funcall check)))
    (cl-letf (((symbol-function 'executable-find) (lambda (name) (concat "/usr/bin/" name))))
      (should (funcall check))
      (should (funcall check '(lang . "Rust") '(recipe . "rust-test")
                       '(solution_file . "solution.rs") '(test_file . "tests.rs")))
      (dolist (bad '((lang . "rust") (lang . "python") (lang . "  ") (lang . "x\ny")
                     (recipe . "python-script") (recipe . "execute") (recipe . "rust-test")
                     (solution_file . "tests.example") (solution_file . "../solution.ex")
                     (solution_file . "-c") (solution_file . "solution.gz")
                     (solution_file . "auth.json") (test_file . "token.py")
                     (lang . "/bin/sh") (lang . "sh -c") (test_file . "tests.gpg")))
        (should-not (funcall check bad))))))

(defvar gloss-extra-instructions)

(defmacro dojo-language-test--with-request (request &rest body)
  "Capture the provider REQUEST locally while evaluating BODY."
  (declare (indent 1))
  `(let ((dojo-workspace--current nil)
         (dojo-sensei--pending-clarification nil)
         (dojo-sensei--answer-button nil)
         ;; Never read the learner's own log.
         (dojo-directory (make-temp-name (expand-file-name "dojo-none-" temporary-file-directory)))
         (,request nil))
     (cl-letf (((symbol-function 'dojo-ai-ask)
                (lambda (&rest args) (setq ,request args)))
               ((symbol-function 'dojo-workspace-capture-origin) (lambda () '(:fixture t))))
       ,@body)))

(ert-deftest dojo-language-forwards-questions-verbatim ()
  (dojo-language-test--with-request request
    (with-temp-buffer
      (let ((dojo-dashboard--project-root temporary-file-directory)
            (topic "How to use for loops in C?")
            created)
        (dojo-sensei-generate-kata topic)
        (should (equal topic (plist-get request :input)))
        (should (string-search topic (plist-get request :prompt)))
        (should-not (string-match-p "^Language:" (plist-get request :prompt)))
        (cl-letf (((symbol-function 'dojo-org-create-kata) (lambda (spec) (setq created spec)))
                  ((symbol-function 'dojo-workspace-check-exercise)
                   (lambda (_spec callback) (funcall callback nil)))
                  ((symbol-function 'dojo-activity-start) #'ignore)
                  ((symbol-function 'dojo-workspace-when-ready) #'ignore))
          (funcall (plist-get request :on-done)
                   (json-serialize '((status . "kata") (title . "Loops") (lang . "c")
                                     (recipe . "c-compile-run") (solution_file . "solution.c")
                                     (test_file . "test.c") (instructions . "Count to ten.")
                                     (solution_code . "// TODO") (reference_solution . "// solved") (test_code . "// tests")))
                   (clankers--make-request :provider 'fixture)))
        (should (equal (plist-get created :lang) "c"))))))

(ert-deftest dojo-language-explicit-choice-cannot-be-overridden-by-text ()
  (let ((obj '((status . "kata") (title . "Recursion") (lang . "Racket")
               (recipe . "script") (solution_file . "solution.rkt")
               (test_file . "tests.rkt") (instructions . "Instructions")
               (solution_code . "stub") (reference_solution . "solved") (test_code . "tests"))))
    (cl-letf (((symbol-function 'executable-find) (lambda (_) "/usr/bin/racket")))
      (should (plist-get (dojo-sensei-validate-exercise-payload obj :standalone) :ok))
      (should-not (plist-get (dojo-sensei-validate-exercise-payload
                              obj :standalone '(:lang "elisp" :prompt "Recursion in Racket"))
                             :ok)))))

(ert-deftest dojo-language-forwards-clarifications-without-parsing-the-answer ()
  (dojo-language-test--with-request request
    (setq dojo-sensei--pending-clarification
          '(:session nil :project-root :standalone
            :prompt "How to use for loops?" :question "Do you want Python?"
            :learner-answer "previous answer"
            :origin-file "private.el"))
    (dojo-sensei-answer-clarification " Rust ")
    (let ((prompt (plist-get request :prompt)))
      (should (equal (plist-get request :input) "Rust"))
      (should (string-search "Learner answer: Rust" prompt))
      (should-not (string-match-p "^Language:" prompt))
      (should-not (string-search "private" prompt)))))

(ert-deftest dojo-language-follow-up-keeps-existing-kata-language ()
  (dojo-language-test--with-request request
    (dojo-sensei-request-kata
     :context '(:project-root :standalone :lang "python" :prompt "Loops in C?")
     :variant 'follow-up)
    (should (string-match-p "^Language: python$" (plist-get request :prompt)))))

(ert-deftest dojo-language-drill-uses-only-explicit-or-parent-language ()
  (dojo-language-test--with-request request
    (let ((dojo-dashboard--project-root :standalone))
      (dolist (topic '("Borrowing in Rust" "Loops"))
        (dojo-drill-start topic)
        (should (string-search (concat "CONCEPT: " topic) (plist-get request :prompt)))
        (should-not (string-match-p "^Language:" (plist-get request :prompt)))))
    (dojo-sensei-request-drill :concept "Compare to Rust" :lang "c" :project-root :standalone)
    (should (string-match-p "^Language: c$" (plist-get request :prompt)))
    (let ((dojo-workspace--current
           (dojo-workspace-session-create :kata (dojo-kata-create :lang "python"
                                                                  :project-root :standalone))))
      (dojo-drill-start "Compare to Rust")
      (should (string-match-p "^Language: python$" (plist-get request :prompt))))))

(ert-deftest dojo-language-clarification-rejects-blank-and-stale-replies ()
  (dojo-language-test--with-request request
    (let ((pending '(:session nil :project-root :standalone
                     :prompt "Loops?" :question "Which language?")))
      (setq dojo-sensei--pending-clarification pending)
      (should-error (dojo-sensei-answer-clarification "  \t ") :type 'user-error)
      (should (eq pending dojo-sensei--pending-clarification))
      (dolist (change '(pending workspace))
        (let ((dojo-sensei--pending-clarification pending)
              (dojo-workspace--current nil))
          (cl-letf (((symbol-function 'read-string)
                     (lambda (&rest _)
                       (pcase change
                         ('pending (setq dojo-sensei--pending-clarification (copy-sequence pending)))
                         ('workspace (setq dojo-workspace--current 'other)))
                       "C")))
            (should-error (dojo-sensei-answer-clarification) :type 'user-error))))
      (should-not request))))

(ert-deftest dojo-exercise-size-works-for-any-topic ()
  (should (eq (eval (car (get 'dojo-exercise-size 'standard-value)) t) 'small))
  (dojo-language-test--with-request request
    (dolist (topic '("Joins in SQL" "Borrowing in Rust" "Folds in Haskell"))
      (dolist (size '(small medium large))
        (let ((dojo-exercise-size size))
          (dojo-sensei-request-kata :context `(:project-root :standalone :prompt ,topic))
          (let ((prompt (plist-get request :prompt)))
            (should (string-search topic prompt))
            (dolist (other '(small medium large))
              (should (eq (and (string-search (format "Exercise size: %s." other) prompt) t)
                          (eq other size))))))))))

(ert-deftest dojo-new-kata-continues-the-latest-topic ()
  (dojo-language-test--with-request request
    (let* ((make (lambda (id day prompt &rest fields)
                   (apply #'dojo-kata-create :id id :title id :project-root :standalone
                          :started-at (format "2027-01-%02dT10:00:00" day) :prompt prompt
                          :what-clicked "private note" fields)))
           (katas (list (funcall make "Old sum" 1 "Loops" :lang "c" :status 'done)
                        (funcall make "Hard borrow" 3
                                 "Borrowing Clarification Q: Which language? Learner answer: Rust"
                                 :lang "rust" :status 'active)
                        (funcall make "Count rows" 2 "Counting" :lang "sql" :status 'done :hints 2)))
           asked)
      (cl-letf (((symbol-function 'dojo-org-load-all) (lambda () (list katas)))
                ((symbol-function 'read-string)
                 (lambda (prompt _initial _history default &rest _)
                   (setq asked prompt)
                   (should (equal default '("Borrowing" "Counting" "Loops")))
                   (car default))))
        (dojo-sensei--generate-kata '(:project-root :standalone) nil nil)
        (should (string-search "RET: next step in \"Borrowing\"" asked))
        (let ((prompt (plist-get request :prompt)))
          (should (string-match-p "^Language: rust$" prompt))
          (should (string-search (concat "- rust: Hard borrow (not finished)\n"
                                         "- sql: Count rows (solved with hints)\n"
                                         "- c: Old sum (solved)\n")
                                 prompt))
          (should-not (string-search "private note" prompt))))
      ;; A new topic gets no language from the history.
      (cl-letf (((symbol-function 'dojo-org-load-all) (lambda () (list katas)))
                ((symbol-function 'read-string) (lambda (&rest _) "Regular expressions")))
        (dojo-sensei--generate-kata '(:project-root :standalone) nil nil)
        (should-not (string-match-p "^Language:" (plist-get request :prompt)))))))

(ert-deftest dojo-too-hard-asks-for-a-smaller-kata ()
  (dojo-language-test--with-request request
    (let* ((kata (dojo-kata-create :title "Normalize" :lang "c" :status 'active
                                   :project-root :standalone :prompt "C strings"
                                   :instructions "Trim in place."))
           (dojo-workspace--current (dojo-workspace-session-create :kata kata))
           (dojo-exercise-size 'large))
      (cl-letf (((symbol-function 'dojo-workspace-active-p) (lambda () t))
                ((symbol-function 'dojo-workspace--ensure-live-buffers) #'ignore))
        (dojo-sensei-easier)
        (let ((prompt (plist-get request :prompt)))
          (dolist (text '("DOJO_VARIANT:EASIER" "Exercise size: small." "Language: c"
                          "Learner request: C strings" "too hard: Normalize" "Trim in place."))
            (should (string-search text prompt)))
          (should-not (string-search "Exercise size: large." prompt)))
        (should (eq (dojo-kata-status kata) 'active))
        (setq request nil)
        (setf (dojo-kata-drill-p kata) t)
        (should-error (dojo-sensei-easier) :type 'user-error)
        (setf (dojo-kata-drill-p kata) nil
              (dojo-kata-status kata) 'done)
        (should-error (dojo-sensei-easier) :type 'user-error)
        (should-not request)))))

(ert-deftest dojo-other-helpers-give-hints-only-until-cleared ()
  (let* ((kata (dojo-kata-create :title "Swap" :status 'active :instructions "Swap two values."))
         (dojo-workspace--current (dojo-workspace-session-create :kata kata)))
    (cl-letf (((symbol-function 'dojo-workspace-active-p) (lambda () t)))
      (with-temp-buffer
        (dojo-workspace-mode 1)
        (let ((text (funcall gloss-extra-instructions)))
          (should (string-search "Swap\nSwap two values." text))
          (should (string-search "Never reveal its solution" text)))
        (should (stringp (funcall golem-inhibit)))
        (setf (dojo-kata-status kata) 'done)
        (should-not (funcall gloss-extra-instructions))
        (should-not (funcall golem-inhibit))
        (dojo-workspace-mode -1)
        (should-not (local-variable-p 'gloss-extra-instructions))
        (should-not (local-variable-p 'golem-inhibit))))
    (should-not (let ((dojo-workspace--current nil)) (dojo-workspace-hints-only)))
    (should-not (let ((dojo-workspace--current nil)) (dojo-workspace-no-agent)))))

(provide 'dojo-language-test)
;;; dojo-language-test.el ends here
