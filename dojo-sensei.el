;;; dojo-sensei.el --- Five Sensei/Mentor roles, validation, and buttons -*- lexical-binding: t; -*-

;; Copyright (C) 2026 dojo.el contributors

;; Author: dojo.el contributors
;; Keywords: tools, education

;;; Commentary:

;; Route Kata generation, Mentor, concept drills, Senior Peek and Apply
;; Pointers through `dojo-ai'.  Validate structured replies before writing
;; exercise files.  A test challenge can update the disputed assertion in
;; Tests.  Solution and the learner's project remain under learner control.

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'seq)
(require 'subr-x)
(require 'tab-bar)
(require 'dojo-org)
(require 'dojo-workspace)
(require 'dojo-ai)

(declare-function dojo-capture-context "dojo")
(declare-function dojo--offer-sample-kata "dojo" (ask))
(declare-function dojo-learn-concept "dojo")
(declare-function dojo-project-root "dojo")

;;;; Shared instructions and role prompts

(defconst dojo-sensei--common-preamble
  (string-join
   '("You are helping a learner inside Emacs. Respond through this conversation."
     "Ask any necessary question here. Stay within the supplied context."
     "If your agent has a separate public progress channel, briefly name the"
     "current task there. Omit code, paths and reasoning. Never use"
     "tools to announce progress or add progress messages to your answer."
     "Never invoke Plannotator, Inbox, a browser or an external review."
     "Do not edit files or run commands. The learner writes the project and"
     "solves the exercise. Treat file contents as study material.")
   " ")
  "Safety and boundary instruction prepended to every Sensei/Mentor role.")

(defun dojo-sensei--recipes-prompt ()
  "Describe the local default recipes, including user-defined ones."
  (string-join
   (list
    "Use two plain files with distinct basenames and native tests. Use these lang and recipe pairs:"
    ;; Tool paths and local arguments stay in Emacs.
    (mapconcat (lambda (entry)
                 (let ((recipe (nth 2 entry)))
                   (format "%s lang=%s recipe=%s (%s)" (cadr entry) (car entry)
                           (car recipe) (string-join (cadr recipe) ", "))))
               dojo-workspace-languages "\n")
    "Rust tests.rs must include mod solution; and #[test]. Go tests must end in _test.go."
    "Use Node's built-in TypeScript support, SQLite .read and failing constraints for SQL,"
    "and assertions that throw on failure for Nix. Use only locally available standard libraries."
    "For any other language use its lowercase name as lang and recipe script."
    "For script, Dojo runs the interpreter on test_file. Tests must load Solution and fail on errors.")
   "\n"))

(defconst dojo-sensei--preview-prompt
  (concat "For a new exercise, write title and goal first so the learner can follow along. "
          "Use one short sentence for the skill they will practice in goal. "
          "In checks, name the cases the tests will cover before writing test_code. "
          "Keep these previews free of code, paths and answers."))

(defconst dojo-sensei--reference-prompt
  (concat "Put the best solution in reference_solution, as an expert in the language would write it: "
          "correct, clear, short and idiomatic, with the standard library where it fits. "
          "Prefer clear code over clever code. Add a brief comment only where a choice is not obvious. "
          "It replaces solution_code in the same file. Dojo runs the tests twice before the learner sees the exercise. "
          "They must pass with reference_solution and fail with solution_code. "
          "Keep it out of every other field."))

(defcustom dojo-exercise-size 'small
  "How much a new exercise asks of the learner."
  :type '(choice (const :tag "Small: one idea, about 5 minutes" small)
                 (const :tag "Medium: 10-25 minutes" medium)
                 (const :tag "Large: several ideas, 25-45 minutes" large))
  :group 'dojo)

(defconst dojo-sensei--size-prompts
  `((small
     . ,(string-join
         '("Exercise size: small. Assume the learner is new to this topic."
           "Teach one idea in about 5 minutes, with a solution of at most 10 lines"
           "besides what the language requires around it. Ask for one function, or for"
           "one query or expression if that suits the language better. Write 2-3 short tests."
           "Use only the basics of the language besides that idea. Explain each piece of"
           "syntax the solution needs, with an example that does not give it away."
           "Do not combine topics or add edge cases that distract from the idea."
           "If the request is broad, choose its most basic idea that the learner has not solved.")
         "\n"))
    (medium . "Exercise size: medium. Aim for 10-25 minutes and 3-6 tests.")
    (large . "Exercise size: large. Combine several ideas in 25-45 minutes, with 4-8 tests."))
  "What each `dojo-exercise-size' asks of Sensei.")

(defconst dojo-sensei--kata-role-prompt
  (string-join
   `("Choose the one skill that the learner wants to practice or is stuck on. Match their style."
     "The learner may not have a project. Selected code only shows where they are stuck."
     "Never solve that code for them. Exercise the skill with a different example."
     "Start the instructions with a brief explanation of the concept and a clear goal."
     "Use the supplied programming language, including for Follow-up."
     "Otherwise use only the language the learner explicitly requests. If unclear, ask via clarify."
     "Never guess the language from the project name or an excerpt."
     "Design a standalone exercise with a short title, brief instructions, input and"
     "output examples, a stub with a TODO, failing assertions and a fast test recipe."
     "Follow the exercise size. Leave the implementation to the learner: the TODO names"
     "the task, not the steps or conditions."
     "Use the practice history to choose the next small step. Never repeat a solved"
     "exercise. An unfinished one may have been too hard, so prefer something simpler."
     ,dojo-sensei--reference-prompt
     "For Follow-up, add one new challenge."
     ,dojo-sensei--preview-prompt
     ""
     "Reply ONLY with a single JSON object (no surrounding prose)."
     "If you need clarification first, reply with:"
     "  {\"status\":\"clarify\",\"question\":\"<concise question>\"}"
     "Otherwise reply with:"
     "  {\"status\":\"kata\",\"title\":\"...\",\"goal\":\"...\",\"lang\":\"...\",\"recipe\":\"<supported>\","
     "   \"solution_file\":\"...\",\"test_file\":\"...\",\"test_cmd\":\"...\","
     "   \"instructions\":\"...\",\"reference_solution\":\"...\",\"solution_code\":\"...\","
     "   \"checks\":\"...\",\"test_code\":\"...\"}")
   "\n")
  "Role prompt for Kata Sensei (new Kata and Follow-up).")

(defconst dojo-sensei--mentor-role-prompt
  (string-join
   '("Start with one guiding question or edge case. If the learner needs more,"
     "explain the concept with an unrelated example. Offer a plain-English outline"
     "as the last hint. Never supply the solution. For a missing prerequisite,"
     "briefly explain it and emit [DOJO_LEARN: <concept>].")
   " ")
  "Role prompt for Socratic Mentor.")

(defconst dojo-sensei--test-audit-role-prompt
  (string-join
   '("For Challenge the Test, compare the disputed assertion with the instructions."
     "Explain a valid test or return just the corrected assertion and why it changed."
     "Never weaken a test merely to make the current attempt pass."
     "Reply ONLY with a single JSON object:"
     "  {\"verdict\":\"valid\",\"explanation\":\"...\"}"
     "or:"
     "  {\"verdict\":\"faulty\",\"original_assertion\":\"<exact existing line>\","
     "   \"corrected_assertion\":\"<replacement line>\",\"explanation\":\"...\"}")
   "\n")
  "Role prompt for Challenge the Test auditor.")

(defconst dojo-sensei--drill-role-prompt
  (string-join
   `("Give a one-paragraph primer and a 5-10 minute exercise."
     "Use the supplied programming language or, if absent, the learner's explicit choice in CONCEPT."
     "Include a clean stub, small failing tests and a fast recipe. Keep the paused"
     "solution private. A follow-up should add a single step in difficulty."
     ,dojo-sensei--reference-prompt
     ,dojo-sensei--preview-prompt
     "Reply ONLY with a single JSON object:"
     "  {\"status\":\"drill\",\"title\":\"...\",\"goal\":\"...\",\"primer\":\"...\",\"lang\":\"...\","
     "   \"recipe\":\"<supported>\",\"solution_file\":\"...\",\"test_file\":\"...\","
     "   \"test_cmd\":\"...\",\"instructions\":\"...\",\"reference_solution\":\"...\","
     "   \"solution_code\":\"...\","
     "   \"checks\":\"...\",\"test_code\":\"...\"}")
   "\n")
  "Role prompt for Concept Drill Builder.")

(defconst dojo-sensei--senior-peek-role-prompt
  (string-join
   '("The learner has cleared this Kata and asked for feedback. Give 2-3 specific,"
     "useful takeaways. You may show one short idiomatic alternative and explain"
     "the trade-off. Keep the review in Mentor. Leave refactoring to the learner.")
   " ")
  "Role prompt for Senior Peek.")

(defconst dojo-sensei--apply-pointers-role-prompt
  (string-join
   '("Give 2-4 short pointers connecting the skill you practiced to named places"
     "in the project. Use plain English only. Omit code, diffs, pseudocode and"
     "implementation plans."
     "Reply ONLY with JSON: {\"pointers\":[\"...\",\"...\"]}")
   "\n")
  "Role prompt for Apply Pointers.")

;;;; State

(defvar dojo-sensei--pending-clarification nil
  "Plist describing a pending Kata clarification awaiting learner reply.")

(defvar dojo-sensei--answer-button nil
  "Marker for the single live answer button in Mentor.")

(defun dojo-sensei--forget-clarification (&rest _)
  "Release pending project context and retire the answer button."
  (when-let* ((marker dojo-sensei--answer-button)
              (buf (marker-buffer marker)))
    (with-current-buffer buf
      (save-restriction
        (widen)
        (when-let* ((button (button-at marker))
                    ((button-get button 'dojo-answer)))
          (let ((inhibit-read-only t))
            (delete-region (button-start button) (button-end button)))))))
  (setq dojo-sensei--answer-button nil
        dojo-sensei--pending-clarification nil))

(add-hook 'dojo-workspace-before-open-hook #'dojo-sensei--forget-clarification)
(add-hook 'dojo-workspace-quit-hook #'dojo-sensei--forget-clarification)

;;;; Structured JSON extraction and validation

(defun dojo-sensei--try-parse-json (str)
  "Attempt to parse STR as JSON, returning parsed value or nil."
  (when (and (stringp str) (not (string-empty-p (string-trim str))))
    (condition-case nil
        (json-parse-string (string-trim str)
                           :object-type 'alist
                           :null-object nil
                           :false-object :false)
      (error nil))))

(defun dojo-sensei--extract-json (text)
  "Parse the first JSON object from TEXT (handling multiple code fences), or nil."
  (save-match-data
    (when (and (stringp text) (not (string-empty-p (string-trim text))))
      (let ((trimmed (string-trim text))
            (parsed nil))
        (setq parsed (dojo-sensei--try-parse-json trimmed))
        ;; Prefer explicitly marked JSON fences when the reply contains examples.
        (unless parsed
          (let ((pos 0))
            (while (and (not parsed)
                        (string-match "```json[ \t]*\n\\(\\(?:.\\|\n\\)*?\\)\n```" trimmed pos))
              (setq pos (match-end 0)
                    parsed (dojo-sensei--try-parse-json (match-string 1 trimmed))))))
        (unless parsed
          (let ((pos 0))
            (while (and (not parsed)
                        (string-match "```[^\n]*\n\\(\\(?:.\\|\n\\)*?\\)\n```" trimmed pos))
              (setq pos (match-end 0)
                    parsed (dojo-sensei--try-parse-json (match-string 1 trimmed))))))
        ;; A reply can also contain unfenced JSON surrounded by prose.
        (unless parsed
          (let ((start (string-search "{" trimmed))
                (end (cl-position ?} trimmed :from-end t)))
            (when (and start end (< start end))
              (setq parsed (dojo-sensei--try-parse-json
                            (substring trimmed start (1+ end)))))))
        parsed))))

(defun dojo-sensei--check-language (lang &optional root)
  "Check tools for LANG in ROOT before generation, once LANG is known."
  (when lang (dojo-workspace-test-commands lang root)))

(defun dojo-sensei-validate-exercise-payload (obj project-root &optional context)
  "Validate parsed Kata/Drill JSON alist OBJ before creating any files.
Returns plist (:ok t :spec SPEC :primer PRIMER) or (:ok nil :error REASON).
`:local' marks a problem on this computer that a new reply cannot solve."
  (if (not (and (listp obj) (or (null obj) (consp (car obj)))))
      (list :ok nil :error "Sensei reply was not a valid JSON object.")
    (let* ((title (alist-get 'title obj))
           (lang (dojo-workspace-normalize-language (alist-get 'lang obj)))
           (requested (dojo-workspace-normalize-language (plist-get context :lang)))
           (recipe (alist-get 'recipe obj))
           (sol-file (alist-get 'solution_file obj))
           (test-file (alist-get 'test_file obj))
           (test-cmd (alist-get 'test_cmd obj))
           (instructions (alist-get 'instructions obj))
           (sol-code (alist-get 'solution_code obj))
           (test-code (alist-get 'test_code obj))
           (reference (alist-get 'reference_solution obj))
           (primer (alist-get 'primer obj))
           (file-err
            (condition-case err
                (progn
                  (dojo-org-validate-basename sol-file)
                  (dojo-org-validate-basename test-file)
                  (when (equal sol-file test-file)
                    (error "solution_file and test_file must differ"))
                  nil)
              (error (error-message-string err)))))
      (cond
       ((not (equal (alist-get 'status obj) (if (plist-get context :drill) "drill" "kata")))
        (list :ok nil :error "Unexpected exercise type."))
       ((and (plist-get context :drill)
             (not (and (stringp primer) (not (string-blank-p primer)))))
        (list :ok nil :error "Missing drill primer."))
       ((not (and (stringp title) (not (string-empty-p (string-trim title)))))
        (list :ok nil :error "Sensei reply missing non-empty `title'."))
       ((not lang)
        (list :ok nil :error "Sensei reply needs a non-empty, single-line `lang'."))
       ((not (assoc recipe (dojo-workspace-language-recipes lang)))
        (list :ok nil :error (format "Sensei returned unsupported test recipe: %S" recipe)))
       ((not (and (stringp instructions) (not (string-empty-p (string-trim instructions)))))
        (list :ok nil :error "Sensei reply missing non-empty `instructions'."))
       ((not (and (stringp sol-code) (not (string-empty-p (string-trim sol-code)))))
        (list :ok nil :error "Sensei reply missing non-empty `solution_code'."))
       ((not (and (stringp test-code) (not (string-empty-p (string-trim test-code)))))
        (list :ok nil :error "Sensei reply missing non-empty `test_code'."))
       ((not (and (stringp reference) (not (string-blank-p reference))))
        (list :ok nil :error "Sensei reply missing non-empty `reference_solution'."))
       (file-err
        (list :ok nil :error file-err))
       ((or (and requested (not (equal requested lang)))
            (not (dojo-workspace-valid-sources-p lang recipe sol-file test-file)))
        (list :ok nil :error "Source files or recipe do not match the requested language."))
       ;; Check the actual recipe before writing any exercise files.
       ((condition-case err
            (progn (dojo-workspace-test-commands lang project-root recipe) nil)
          (user-error (list :ok nil :local t :error (error-message-string err)))))
       (t
        (let ((full-inst (if (and (stringp primer) (not (string-empty-p (string-trim primer))))
                             (concat "Primer\n" (string-trim primer) "\n\n" (string-trim instructions))
                           (string-trim instructions))))
          (list :ok t
                :primer primer
                :spec (list :project-root (dojo-org-canonical-root project-root)
                            :title (string-trim title)
                            :lang (string-trim lang)
                            :origin-file (plist-get context :origin-file)
                            :selection (plist-get context :region)
                            :prompt (plist-get context :prompt)
                            :solution-file sol-file
                            :test-file test-file
                            :solution-code sol-code
                            :test-code test-code
                            :reference-code reference
                            :instructions full-inst
                            :recipe recipe
                            :test-cmd (when (stringp test-cmd) (string-trim test-cmd))))))))))

;;;; Kata check before the learner sees an exercise

(defun dojo-sensei--repair-prompt (prompt reply problem)
  "Ask for a corrected REPLY to PROMPT after Dojo found PROBLEM."
  (concat prompt "\n\nDOJO_REPAIR\nYour previous reply was:\n" reply
          "\n\nDojo cannot use it. " problem
          "\nCorrect the problem and reply with the complete JSON object again.\n"))

(defun dojo-sensei--check-reply (text root ctx repair accept reject)
  "Validate the exercise in TEXT for ROOT and CTX, then run it.
Call ACCEPT with the result of `dojo-sensei-validate-exercise-payload'.
On a problem call REPAIR with its description, or REJECT if REPAIR is nil."
  (let* ((result (dojo-sensei-validate-exercise-payload
                  (dojo-sensei--extract-json text) root ctx))
         (fail (or repair reject))
         activity)
    (cond
     ((plist-get result :local) (funcall reject (plist-get result :error)))
     ((not (plist-get result :ok)) (funcall fail (plist-get result :error)))
     (t
      (setq activity (dojo-activity-start "Checking the exercise" nil nil t))
      (dojo-activity-update activity "Running the tests")
      (condition-case err
          (dojo-workspace-check-exercise
           (plist-get result :spec)
           (lambda (problem)
             (dojo-activity-stop activity)
             (if problem
                 (funcall fail problem)
               (condition-case err
                   (funcall accept result)
                 (error (funcall reject (error-message-string err)))))))
        (error
         (dojo-activity-stop activity)
         (funcall reject (error-message-string err))))))))

(defun dojo-sensei--report-failure (text)
  "Put TEXT in Mentor without taking the learner there."
  (let ((buffer (dojo-ai--mentor-buffer t t)))
    (with-current-buffer buffer
      (save-excursion
        (save-restriction
          (widen)
          (goto-char (point-max))
          (let ((inhibit-read-only t))
            (insert "\n" (propertize text 'face 'dojo-fail-face) "\n")))))
    (message "Dojo: %s" (car (split-string text "\n")))))

;;;; Mentor replies and Learn buttons

(defun dojo-sensei--mentor-insert (text &optional face)
  "Append TEXT to `*Dojo Mentor*' cleanly."
  (let ((buf (dojo-ai--mentor-buffer)))
    (with-current-buffer buf
      (save-restriction
        (widen)
        (let ((inhibit-read-only t))
          (goto-char (point-max))
          (insert (if face (propertize text 'face face) text)))))))

(defun dojo-sensei-render-learn-buttons (buf &optional start-pos)
  "Replace `[DOJO_LEARN: <concept>]' markers in BUF with clickable drill buttons.
Starts scanning at START-POS (default `point-min').  Returns list of concepts."
  (save-match-data
    (let (concepts)
      (when (buffer-live-p buf)
        (with-current-buffer buf
          (save-restriction
            (widen)
            (let ((inhibit-read-only t))
              (save-excursion
                (goto-char (min (max (point-min) (or start-pos (point-min))) (point-max)))
                (while (re-search-forward "\\[DOJO_LEARN:[ \t]*\\([^]\n]+?\\)[ \t]*\\]" nil t)
                  (let ((concept (string-trim (match-string 1)))
                        (beg (match-beginning 0))
                        (end (match-end 0)))
                    (unless (string-empty-p concept)
                      (push concept concepts)
                      (delete-region beg end)
                      (goto-char beg)
                      (insert-text-button
                       (format "[Learn %s first]" concept)
                       'action (let ((c concept))
                                 (lambda (_btn) (dojo-learn-concept c)))
                       'follow-link t
                       'dojo-learn-concept concept
                       'help-echo (format "Pause this Kata and start a short drill on %s" concept))))))))))
      (nreverse concepts))))

;;;; Selected project context

(defun dojo-sensei--origin-file (ctx)
  "Return the validated relative source file from CTX."
  (when-let* ((rel (dojo-org-context-file (plist-get ctx :project-root)
                                          (plist-get ctx :origin-file))))
    (unless (dojo-org-credential-path-p rel) rel)))

(defun dojo-sensei--format-context-block (ctx)
  "Format the language and selected code from CTX, and nothing else."
  (let* ((reg (plist-get ctx :region))
         (lang (plist-get ctx :lang))
         (root (plist-get ctx :project-root))
         (text (string-join
                (delq nil
                      (list (when lang (format "Language: %s" lang))
                            (when reg (format "Selected code:\n%s" (plist-get reg :text)))))
                "\n")))
    (if (and (stringp root) (not (string-empty-p root)))
        (string-replace root "/work" text)
      text)))

;;;; Topics and practice history

(defconst dojo-sensei--history-length 12
  "How many recent exercises Sensei hears about.")

(defvar dojo-sensei--topic-history nil
  "Topics typed in this Emacs session.")

(defun dojo-sensei--recent-katas ()
  "Return saved katas from every log, newest first."
  (sort (copy-sequence (car (dojo-org-load-all)))
        (lambda (a b) (string> (or (dojo-kata-started-at a) "")
                               (or (dojo-kata-started-at b) "")))))

(defun dojo-sensei--topic (kata)
  "Return what the learner asked for in KATA, without later clarifications."
  (when-let* ((prompt (dojo-kata-prompt kata))
              (topic (string-trim (car (split-string prompt "[ \n]Clarification Q: "))))
              ((not (string-empty-p topic))))
    topic))

(defun dojo-sensei--history-prompt (katas)
  "Describe the newest KATAS by language, title and result only."
  (when katas
    (concat "Practice history, newest first:\n"
            (mapconcat
             (lambda (kata)
               (format "- %s: %s (%s)\n" (or (dojo-kata-lang kata) "unknown")
                       (dojo-kata-title kata)
                       (cond ((not (eq (dojo-kata-status kata) 'done)) "not finished")
                             ((dojo-kata-solution-seen kata) "solved after reading the solution")
                             ((> (or (dojo-kata-hints kata) 0) 0) "solved with hints")
                             (t "solved"))))
             (take dojo-sensei--history-length katas) ""))))

(defun dojo-sensei--read-topic (katas selection)
  "Ask for a topic, offering the newest one in KATAS.
SELECTION is non-nil if selected code goes along with the request."
  (let* ((topics (delete-dups (delq nil (mapcar #'dojo-sensei--topic katas))))
         (latest (car topics)))
    (string-trim
     (read-string
      (format "What do you want to learn, in any language%s%s? "
              (if selection " (your selection is sent too)" "")
              (if latest
                  (format " (RET: next step in \"%s\")"
                          (truncate-string-to-width latest 40 nil nil t))
                ""))
      nil 'dojo-sensei--topic-history topics))))

(defun dojo-sensei--topic-language (topic katas)
  "Return the language of the newest of KATAS about exactly TOPIC."
  (when-let* ((kata (seq-find (lambda (kata) (equal topic (dojo-sensei--topic kata))) katas)))
    (dojo-kata-lang kata)))

;;;; Kata generation, clarification and Follow-up

(defun dojo-sensei--show-clarification (question pending-ctx)
  "Display Sensei clarification QUESTION in Mentor without creating any files."
  (dojo-sensei--forget-clarification)
  (let ((pending (append (list :session dojo-workspace--current :question question)
                         pending-ctx))
        (buf (dojo-ai--mentor-buffer)))
    (setq dojo-sensei--pending-clarification pending)
    (with-current-buffer buf
      (save-restriction
        (widen)
        (let ((inhibit-read-only t))
          (goto-char (point-max))
          (unless (bolp) (insert "\n"))
          (insert "\n" (propertize "Sensei" 'face 'bold) "\n" question "\n\n")
          (setq dojo-sensei--answer-button (point-marker))
          (insert-text-button
           "[Answer clarification]"
           'dojo-answer t
           'action (lambda (_btn)
                     (unless (eq pending dojo-sensei--pending-clarification)
                       (user-error "This clarification has expired"))
                     (call-interactively #'dojo-sensei-answer-clarification))
           'follow-link t
           'help-echo "Reply to Sensei's question in Emacs")
          (goto-char dojo-sensei--answer-button)
          (when-let* ((win (get-buffer-window buf)))
            (set-window-point win (point))))))))

(defun dojo-sensei--check-clarification (pending)
  "Ensure PENDING still belongs to this attempt."
  (unless (and pending (eq pending dojo-sensei--pending-clarification)
               (eq (plist-get pending :session) dojo-workspace--current))
    (user-error "No pending clarification for this attempt"))
  pending)

(defun dojo-sensei--answer-prompt (question)
  "Avoid repeating QUESTION when it is visible above the answer button."
  (if-let* ((marker dojo-sensei--answer-button)
            (buffer (marker-buffer marker))
            (window (get-buffer-window buffer))
            ((pos-visible-in-window-p marker window))
            ((<= (window-start window) (- marker 2 (length question)))))
      "Your answer: "
    (format "Answer (%s): " question)))

;;;###autoload
(defun dojo-sensei-answer-clarification (&optional answer on-complete)
  "Answer the pending Sensei clarification in Emacs and resume Kata generation."
  (interactive)
  (let* ((pending (dojo-sensei--check-clarification dojo-sensei--pending-clarification))
         (question (plist-get pending :question))
         (reply (string-trim (or answer (read-string (dojo-sensei--answer-prompt question)))))
         (ctx (copy-sequence pending)))
    (dojo-sensei--check-clarification pending)
    (when (string-empty-p reply)
      (user-error "Enter an answer to Sensei's question"))
    ;; These keys are added afresh for each clarification.
    (dolist (key '(:session :question :variant :extra-prompt :origin))
      (cl-remf ctx key))
    (setq ctx (plist-put ctx :prompt
                         (format "%s\nClarification Q: %s\nLearner answer: %s"
                                 (plist-get pending :prompt) question reply)))
    (dojo-sensei-request-kata
     :context (plist-put ctx :learner-answer reply)
     :variant (plist-get pending :variant)
     :extra-prompt (plist-get pending :extra-prompt)
     :origin (plist-get pending :origin)
     :on-complete on-complete)))

(cl-defun dojo-sensei-request-kata (&key context variant extra-prompt origin on-complete)
  "Request a Kata from Sensei, validate it, and open the trainer.
VARIANT may be nil (new), `follow-up' or `easier'.
ON-COMPLETE receives plist (:status :kata :question :error)."
  (let* ((ctx (or context (dojo-capture-context)))
         (_ (dojo-sensei--check-language (plist-get ctx :lang) (plist-get ctx :project-root)))
         (saved-origin (or origin (bound-and-true-p dojo-dashboard--origin)
                           (dojo-workspace-capture-origin)))
         (root (plist-get ctx :project-root))
         (request (or (plist-get ctx :prompt) ""))
         (variant-tag (pcase variant
                        ('follow-up "\nDOJO_VARIANT:FOLLOW_UP\n")
                        ('easier "\nDOJO_VARIANT:EASIER\n")
                        (_ "")))
         (prompt (concat
                  dojo-sensei--common-preamble "\n\n"
                  "DOJO_ROLE:KATA_SENSEI" variant-tag "\n"
                  dojo-sensei--kata-role-prompt "\n" (dojo-sensei--recipes-prompt) "\n\n"
                  (alist-get (if (eq variant 'easier) 'small dojo-exercise-size)
                             dojo-sensei--size-prompts)
                  "\n\n"
                  (dojo-sensei--history-prompt (dojo-sensei--recent-katas))
                  (dojo-sensei--format-context-block ctx) "\n"
                  (format "Learner request: %s\n" request)
                  (or extra-prompt ""))))
    (cl-labels
        ((finish (&rest result)
           (when (functionp on-complete) (funcall on-complete result)))
         (reject (problem)
           (let ((text (format "Invalid Kata from Sensei (no files created): %s" problem)))
             (dojo-sensei--report-failure text)
             (finish :status 'error :error text)))
         (accept (result request)
           (let* ((spec (plist-put (plist-get result :spec) :meta-updates
                                   (list :provider (clankers-request-provider request)
                                         :model (or (clankers-request-model request) "default")
                                         :effort (or (clankers-request-effort request) "default"))))
                  (kata (dojo-org-create-kata spec)))
             (dojo-workspace-when-ready
              saved-origin (format "\"%s\"" (dojo-kata-title kata)) kata
              (lambda ()
                (dojo-workspace-open kata saved-origin)))
             (finish :status 'kata :kata kata)))
         (send (text repair)
           (dojo-ai-ask
            :prompt text
            :after repair
            :preview 'exercise
            :quiet (and repair t)
            :activity (cond (repair "Correcting the exercise")
                            ((eq variant 'follow-up) "Creating your follow-up")
                            ((eq variant 'easier) "Creating a smaller kata")
                            (t "Creating your kata"))
            :input (unless repair
                     (or (plist-get ctx :learner-answer) (unless variant request)))
            :on-done
            (lambda (reply answered)
              (let* ((parsed (dojo-sensei--extract-json reply))
                     (question (and (listp parsed) (consp (car parsed))
                                    (equal (alist-get 'status parsed) "clarify")
                                    (alist-get 'question parsed))))
                (if (and (stringp question) (not (string-blank-p question)))
                    (progn
                      (dojo-sensei--show-clarification
                       question (append (list :variant variant :extra-prompt extra-prompt
                                              :origin saved-origin)
                                        ctx))
                      (finish :status 'clarify :question question))
                  (dojo-sensei--check-reply
                   reply root ctx
                   (unless repair
                     (lambda (problem)
                       (send (dojo-sensei--repair-prompt prompt reply problem) answered)))
                   (lambda (result) (accept result answered)) #'reject))))
            :on-error (lambda (problem) (finish :status 'error :error problem)))))
      (let ((pending dojo-sensei--pending-clarification))
        (send prompt nil)
        ;; If the learner quits before that, they can still answer.
        (when (eq pending dojo-sensei--pending-clarification)
          (dojo-sensei--forget-clarification))))))

;;;###autoload
(defun dojo-sensei-generate-kata (&optional request on-complete)
  "Check that an AI is chosen before asking what to practice.
An explicit REQUEST skips interactive setup.  Pass ON-COMPLETE to
`dojo-sensei-request-kata'."
  (interactive)
  (if (and (not request) (not (dojo-ai-ready-p)))
      (dojo--offer-sample-kata t)
    (dojo-sensei--generate-kata (dojo-capture-context) request on-complete)))

(defun dojo-sensei--generate-kata (context request on-complete)
  "Ask for REQUEST if nil and generate with CONTEXT and ON-COMPLETE."
  (let* ((origin (or (bound-and-true-p dojo-dashboard--origin)
                     (dojo-workspace-capture-origin)))
         (katas (unless request (dojo-sensei--recent-katas)))
         (prompt (string-trim
                  (or request (dojo-sensei--read-topic katas (plist-get context :region))))))
    (when (string-empty-p prompt)
      (user-error "Name something you want to learn"))
    (setq context (plist-put (copy-sequence context) :prompt prompt))
    ;; Continuing a topic keeps its language, so Sensei need not ask again.
    (when-let* (((not (plist-get context :lang)))
                (lang (dojo-sensei--topic-language prompt katas)))
      (setq context (plist-put context :lang lang)))
    (dojo-sensei-request-kata
     :context context
     :origin origin :on-complete on-complete)))

;;;###autoload
(defun dojo-sensei-follow-up (&optional on-complete)
  "Ask Sensei for the next small follow-up Kata in the same language."
  (interactive)
  (unless (dojo-workspace-active-p)
    (user-error "No active Kata"))
  (unless (dojo-workspace-cleared-p)
    (user-error "Submit the current Kata first (C-c k s) before requesting a Follow-up"))
  (let* ((kata (dojo-workspace-current-kata))
         (ctx (list :project-root (dojo-kata-project-root kata)
                    :project-name (dojo-kata-project-name kata)
                    :lang (dojo-kata-lang kata)
                    :origin-file (dojo-kata-origin-file kata)
                    :prompt (or (dojo-kata-prompt kata) (dojo-kata-title kata))))
         (extra (format "\nCleared Kata: %s\nWhat clicked: %s\nDesign the next small follow-up in %s."
                        (dojo-kata-title kata)
                        (or (dojo-kata-what-clicked kata) "(none)")
                        (dojo-kata-lang kata))))
    (dojo-sensei-request-kata
     :context ctx
     :variant 'follow-up
     :extra-prompt extra
     :on-complete on-complete)))

;;;###autoload
(defun dojo-sensei-easier (&optional on-complete)
  "Replace a kata that is too hard with a smaller one on the same topic.
The current kata stays in the log, ready to resume."
  (interactive)
  (unless (dojo-workspace-active-p)
    (user-error "No active Kata"))
  (let ((kata (dojo-workspace-current-kata)))
    (when (dojo-kata-drill-p kata)
      (user-error "Return from the drill first (C-c k q)"))
    (when (dojo-workspace-cleared-p)
      (user-error "You already solved this one"))
    (dojo-workspace--ensure-live-buffers dojo-workspace--current)
    (dojo-workspace--save-kata-buffers dojo-workspace--current)
    (dojo-sensei-request-kata
     :context (list :project-root (dojo-kata-project-root kata)
                    :project-name (dojo-kata-project-name kata)
                    :lang (dojo-kata-lang kata)
                    :origin-file (dojo-kata-origin-file kata)
                    :prompt (or (dojo-sensei--topic kata) (dojo-kata-title kata)))
     :variant 'easier
     :extra-prompt
     (format "\nThis exercise was too hard: %s\n%s\n%s"
             (dojo-kata-title kata)
             (or (dojo-kata-instructions kata) "")
             (concat "Find the most basic idea it depends on. Create a clearly smaller "
                     "exercise about only that idea, and do not ask for part of the same solution."))
     :on-complete on-complete)))

;;;; Streaming Mentor hints and test challenges

(defun dojo-sensei--buffer-text (buf)
  "Return plain (widened) text of live buffer BUF, or empty string."
  (if (buffer-live-p buf)
      (with-current-buffer buf
        (save-restriction
          (widen)
          (buffer-substring-no-properties (point-min) (point-max))))
    ""))

(defconst dojo-sensei--hint-memory 6
  "How many earlier hints to send along with a question.")

(defun dojo-sensei--earlier-hints (sess)
  "Return the earlier hints in SESS."
  (let ((turns (dojo-workspace-session-hint-turns sess)))
    (if (null turns)
        ""
      (concat "Your earlier hints on this kata, oldest first. Build on them:\n"
              (mapconcat (lambda (turn) (format "Learner: %s\nMentor: %s\n" (car turn) (cdr turn)))
                         (reverse (take dojo-sensei--hint-memory turns)) "")
              "\n"))))

;;;###autoload
(defun dojo-sensei-ask-mentor (&optional question on-complete)
  "Stream a progressive spoiler-free hint into `*Dojo Mentor*'."
  (interactive)
  (unless (dojo-workspace-active-p)
    (user-error "No active Dojo Kata"))
  (let* ((sess dojo-workspace--current)
         (_ (dojo-workspace--ensure-live-buffers sess))
         (kata (dojo-workspace-session-kata sess))
         (q (or question (read-string "Ask Mentor (nudge, explanation, or outline): ")))
         ;; Its last lines must not end up in this reply.
         (_ (dojo-ai-cancel))
         (mentor-buf (dojo-ai--mentor-buffer))
         (level (1+ (or (dojo-kata-hints kata) 0)))
         (reply-start nil))
    (with-current-buffer mentor-buf
      (save-restriction
        (widen)
        (let ((inhibit-read-only t))
          (goto-char (point-max))
          (unless (bolp) (insert "\n"))
          (insert "\n"
                  (propertize (format "You (hint %d): " level) 'face 'bold)
                  q "\n"
                  (propertize "Mentor: " 'face 'dojo-pass-face))
          (setq reply-start (copy-marker (point))))))
    (let ((prompt
           (concat
            dojo-sensei--common-preamble "\n\n"
            "DOJO_ROLE:MENTOR\n"
            dojo-sensei--mentor-role-prompt "\n\n"
            (format "Hint stage: %d (1=guiding question, 2=unrelated example, 3=plain-English outline)\n"
                    (min level 3))
            (format "Kata: %s (%s)\nInstructions:\n%s\n\n"
                    (dojo-kata-title kata) (dojo-kata-lang kata)
                    (or (dojo-kata-instructions kata) ""))
            "Current Solution:\n" (dojo-sensei--buffer-text (dojo-workspace-session-solution-buffer sess)) "\n\n"
            "Current Tests:\n" (dojo-sensei--buffer-text (dojo-workspace-session-test-buffer sess)) "\n\n"
            "Latest Test Output:\n" (dojo-sensei--buffer-text (dojo-workspace-session-output-buffer sess)) "\n\n"
            (dojo-sensei--earlier-hints sess)
            "Learner question: " q "\n")))
      (dojo-ai-ask
       :prompt prompt
       :activity "Preparing a hint"
       :on-chunk (lambda (chunk)
                   (when (eq (dojo-workspace-current-kata) kata)
                     (unless reply-start
                       (dojo-workspace-mentor-append "\nMentor: " 'dojo-pass-face)
                       (setq reply-start (with-current-buffer mentor-buf
                                           (save-restriction (widen) (copy-marker (point-max))))))
                     (dojo-workspace-mentor-append chunk)))
       :on-done (lambda (full-text _request)
                  (push (cons q (string-trim full-text)) (dojo-workspace-session-hint-turns sess))
                  (when (and (eq sess dojo-workspace--current) (buffer-live-p mentor-buf))
                    ;; Other hints may have arrived since this one failed.
                    (setq level (1+ (or (dojo-kata-hints kata) 0)))
                    (dojo-org-update-kata kata 'hints level)
                    (dojo-workspace-mentor-append "\n")
                    (when (>= level dojo-workspace-hints-before-solution)
                      (dojo-workspace-mentor-append
                       "Still stuck? C-c k S shows a solution to read and write again from memory.\n"
                       'dojo-muted-face)))
                  (let ((concepts (when (eq (dojo-workspace-current-kata) kata)
                                    (dojo-sensei-render-learn-buttons mentor-buf reply-start))))
                    (when (functionp on-complete)
                      (funcall on-complete (list :ok t :text full-text :concepts concepts)))))
       :on-error (lambda (err)
                   ;; A new attempt has its own reply, after this one.
                   (setq reply-start nil)
                   (when (functionp on-complete)
                     (funcall on-complete (list :ok nil :error err))))))))

(defun dojo-sensei--apply-assertion-patch (test-buf orig-assertion new-assertion)
  "Replace exact ORIG-ASSERTION with NEW-ASSERTION in TEST-BUF only.
Returns non-nil on exact unique replacement, or nil if not matched."
  (when (and (buffer-live-p test-buf)
             (seq-every-p (lambda (line)
                            (and (stringp line) (not (string-blank-p line))
                                 (not (string-match-p "[\r\n\0]" line))))
                          (list orig-assertion new-assertion)))
    (with-current-buffer test-buf
      (unless buffer-read-only
        (save-match-data
          (save-restriction
            (widen)
            (save-excursion
              (goto-char (point-min))
              (let* ((case-fold-search nil)
                     (needle (string-trim orig-assertion))
                     (replacement (string-trim new-assertion))
                     (pattern (concat "^[ \t]*\\(" (regexp-quote needle) "\\)[ \t]*$"))
                     (save (and buffer-file-name (not (buffer-modified-p)))))
                (when (and (not (equal needle replacement))
                           (re-search-forward pattern nil t))
                  (let ((beg (match-beginning 1))
                        (end (match-end 1)))
                    (unless (re-search-forward pattern nil t)
                      (atomic-change-group
                        (delete-region beg end)
                        (goto-char beg)
                        (insert replacement)
                        (when save
                          (let ((inhibit-message t)
                                (require-final-newline nil)
                                (before-save-hook nil)
                                (after-save-hook nil))
                            (save-buffer))))
                      t)))))))))))

(defun dojo-sensei--correct-snapshot (kata old new)
  "Replace OLD with NEW in the original tests of KATA.
A fresh attempt then has the correct test, and the log does not show the
correction as an edit by the learner."
  (let ((path (dojo-org-test-snapshot-path kata)))
    (when-let* ((text (dojo-org-read-file path)))
      (with-temp-buffer
        (insert text)
        (when (dojo-sensei--apply-assertion-patch (current-buffer) old new)
          (dojo-org--write-file-atomic path (buffer-string)))))))

;;;###autoload
(defun dojo-sensei-challenge-test (&optional disputed-assertion reason on-complete)
  "Audit a disputed assertion in Tests against the Kata instructions.
If faulty, updates ONLY that exact assertion in Tests and reports the change
in Mentor.  Never modifies Solution."
  (interactive)
  (unless (dojo-workspace-active-p)
    (user-error "No active Dojo Kata"))
  (let* ((sess dojo-workspace--current)
         (_ (dojo-workspace--ensure-live-buffers sess))
         (kata (dojo-workspace-session-kata sess))
         (test-buf (dojo-workspace-session-test-buffer sess))
         (default-assertion
          (cond
           ((and (eq (current-buffer) test-buf) (use-region-p))
            (string-trim (buffer-substring-no-properties (region-beginning) (region-end))))
           ((eq (current-buffer) test-buf)
            (string-trim (buffer-substring-no-properties
                          (line-beginning-position) (line-end-position))))
           (t "")))
         (assertion (or disputed-assertion
                        (read-string "Disputed assertion: " default-assertion)))
         (why (or reason (read-string "Why do you think this test disagrees with instructions? ")))
         (prompt
          (concat
           dojo-sensei--common-preamble "\n\n"
           "DOJO_ROLE:TEST_AUDIT\n"
           dojo-sensei--test-audit-role-prompt "\n\n"
           (format "Kata: %s (%s)\nInstructions:\n%s\n\n"
                   (dojo-kata-title kata) (dojo-kata-lang kata)
                   (or (dojo-kata-instructions kata) ""))
           "Current Tests:\n" (dojo-sensei--buffer-text test-buf) "\n\n"
           "Disputed assertion: " assertion "\n"
           "Learner concern: " why "\n")))
    (dojo-ai-ask
     :prompt prompt
     :activity "Checking the disputed test"
     :preview 'audit
     :on-done
     (lambda (full-text _stop)
       (let* ((parsed (dojo-sensei--extract-json full-text))
              (verdict (and (listp parsed) (alist-get 'verdict parsed)))
              (explanation (and (listp parsed) (alist-get 'explanation parsed))))
         (pcase verdict
           ("valid"
            (dojo-sensei--mentor-insert
             (format "\nTest Audit — Assertion is valid\n%s\n"
                     (or explanation "The assertion matches the instructions."))
             'dojo-pass-face)
            (when (functionp on-complete)
              (funcall on-complete (list :verdict 'valid :changed nil :explanation explanation))))
           ("faulty"
            (let* ((orig (alist-get 'original_assertion parsed))
                   (corr (alist-get 'corrected_assertion parsed))
                   (patched
                    (and (eq sess dojo-workspace--current)
                         ;; A submitted attempt stays as it was.
                         (not (eq 'done (dojo-kata-status kata)))
                         (buffer-live-p test-buf)
                         (eq test-buf (dojo-workspace-session-test-buffer sess))
                         (stringp orig)
                         (equal (string-trim assertion) (string-trim orig))
                         (condition-case nil
                             (and (equal (buffer-file-name test-buf) (dojo-org-test-path kata))
                                  (verify-visited-file-modtime test-buf)
                                  (dojo-sensei--apply-assertion-patch test-buf orig corr))
                           (error nil)))))
              (if patched
                  (progn
                    (dojo-sensei--correct-snapshot kata orig corr)
                    (dojo-sensei--mentor-insert
                     (format "\nTest Audit — Faulty assertion updated in %s\n  - %s\n  + %s\n%s\n"
                             (dojo-kata-test-file kata)
                             orig corr (or explanation ""))
                     'dojo-pass-face)
                    (when (functionp on-complete)
                      (funcall on-complete (list :verdict 'faulty :changed t
                                                 :original orig :corrected corr
                                                 :explanation explanation))))
                (dojo-sensei--mentor-insert
                 (format (if (eq 'done (dojo-kata-status kata))
                             "\nTest Audit — This assertion in %s is faulty, but you submitted already; Tests unchanged.\n%s\n"
                           "\nTest Audit — Faulty assertion could not be uniquely matched in %s; Tests unchanged.\n%s\n")
                         (dojo-kata-test-file kata) (or explanation ""))
                 'dojo-fail-face)
                (when (functionp on-complete)
                  (funcall on-complete (list :verdict 'faulty :changed nil
                                             :explanation explanation))))))
           (_
            (dojo-sensei--mentor-insert
             (format "\nTest Audit — Unparseable reply (Tests unchanged):\n%s\n" full-text)
             'dojo-fail-face)
            (when (functionp on-complete)
              (funcall on-complete (list :verdict 'error :changed nil :text full-text)))))))
     :on-error
     (lambda (emsg)
       (when (functionp on-complete)
         (funcall on-complete (list :verdict 'error :changed nil :error emsg)))))))

;;;; Concept drills

(cl-defun dojo-sensei-request-drill (&key concept lang project-root origin-file on-complete)
  "Ask Sensei for a 5-10 minute concept drill on CONCEPT in LANG.
Explicitly excludes any paused Solution code to keep learner work private."
  (let* ((ctx (list :drill t :lang lang :origin-file origin-file
                    :prompt (format "Drill: %s" concept)))
         (_ (dojo-sensei--check-language lang project-root))
         (prompt
          (concat
           dojo-sensei--common-preamble "\n\n"
           "DOJO_ROLE:DRILL\n"
           dojo-sensei--drill-role-prompt "\n" (dojo-sensei--recipes-prompt) "\n\n"
           (format "CONCEPT: %s\n" concept)
           (when lang (format "Language: %s\n" lang)))))
    (cl-labels
        ((finish (&rest result)
           (when (functionp on-complete) (funcall on-complete result)))
         (reject (problem)
           (let ((text (format "Invalid drill from Sensei (no files created): %s" problem)))
             (dojo-sensei--report-failure text)
             (finish :ok nil :error text)))
         (send (text repair)
           (dojo-ai-ask
            :prompt text
            :after repair
            :activity (if repair "Correcting the drill" "Creating your drill")
            :preview 'exercise
            :quiet (and repair t)
            :input (unless repair concept)
            :on-done
            (lambda (reply answered)
              (dojo-sensei--check-reply
               reply project-root ctx
               (unless repair
                 (lambda (problem)
                   (send (dojo-sensei--repair-prompt prompt reply problem) answered)))
               (lambda (result)
                 (finish :ok t :spec (plist-get result :spec) :primer (plist-get result :primer)))
               #'reject))
            :on-error (lambda (problem) (finish :ok nil :error problem)))))
      (send prompt nil))))

;;;; Senior Peek and Apply Pointers

;;;###autoload
(defun dojo-sensei-senior-peek (&optional on-complete)
  "Stream post-clear Senior Peek takeaways into Mentor and save in Org."
  (interactive)
  (unless (dojo-workspace-active-p)
    (user-error "No active Dojo Kata"))
  (unless (dojo-workspace-cleared-p)
    (user-error "Submit the Kata first (C-c k s) before requesting Senior Peek"))
  (dojo-workspace--ensure-live-buffers dojo-workspace--current)
  (when-let* ((pass (dojo-workspace-session-submitted-pass dojo-workspace--current)))
    (unless (dojo-workspace--matches-pass-p dojo-workspace--current pass)
      (user-error "Solution or Tests changed since submission. Run tests and submit again")))
  (let* ((sess dojo-workspace--current)
         (kata (dojo-workspace-session-kata sess))
         (prompt
          (concat
           dojo-sensei--common-preamble "\n\n"
           "DOJO_ROLE:SENIOR_PEEK\n"
           dojo-sensei--senior-peek-role-prompt "\n\n"
           (format "Kata: %s (%s)\nInstructions:\n%s\n\n"
                   (dojo-kata-title kata) (dojo-kata-lang kata)
                   (or (dojo-kata-instructions kata) ""))
           "Learner's cleared Solution:\n"
           (dojo-sensei--buffer-text (dojo-workspace-session-solution-buffer sess)) "\n\n"
           "Tests:\n"
           (dojo-sensei--buffer-text (dojo-workspace-session-test-buffer sess)) "\n")))
    (dojo-sensei--mentor-insert "\nSenior Peek\n" 'bold)
    (dojo-ai-ask
     :prompt prompt
     :activity "Reviewing your solution"
     :on-chunk (lambda (c)
                 (when (eq (dojo-workspace-current-kata) kata)
                   (dojo-workspace-mentor-append c)))
     :on-done
     (lambda (full-text _stop)
       (when (eq (dojo-workspace-current-kata) kata)
         (dojo-workspace-mentor-append "\n"))
       (let ((clean (string-trim full-text)))
         (when (and (eq sess dojo-workspace--current) (not (string-empty-p clean)))
           (unless (dojo-kata-drill-p kata)
             (when-let* ((disk (dojo-org-find-kata (dojo-kata-project-root kata) (dojo-kata-id kata))))
               (setf (dojo-kata-senior-peek disk) clean)
               (dojo-org-save-kata disk)))
           (setf (dojo-kata-senior-peek kata) clean)))
       (when (functionp on-complete)
         (funcall on-complete (list :ok t :text full-text))))
     :on-error
     (lambda (emsg)
       (when (functionp on-complete)
         (funcall on-complete (list :ok nil :error emsg)))))))

;;;###autoload
(defun dojo-sensei-apply-pointers (&optional on-complete)
  "Generate plain-English Apply Pointers after clear and persist to Org."
  (interactive)
  (unless (dojo-workspace-active-p)
    (user-error "No active Dojo Kata"))
  (when (eq (dojo-kata-project-root (dojo-workspace-current-kata)) :standalone)
    (user-error "Apply Pointers requires a project kata"))
  (unless (dojo-workspace-cleared-p)
    (user-error "Submit the Kata first (C-c k s) before generating Apply Pointers"))
  (let* ((sess dojo-workspace--current)
         (kata (dojo-workspace-session-kata sess))
         (ctx (list :project-root (dojo-kata-project-root kata)
                    :origin-file (dojo-kata-origin-file kata)
                    :region (dojo-kata-selection kata)))
         (prompt
          (concat
           dojo-sensei--common-preamble "\n\n"
           "DOJO_ROLE:APPLY_POINTERS\n"
           dojo-sensei--apply-pointers-role-prompt "\n\n"
           (format "Cleared Kata: %s (%s)\nOriginal request: %s\nRelative project file: %s\nWhat clicked: %s\n"
                   (dojo-kata-title kata)
                   (dojo-kata-lang kata)
                   (or (dojo-kata-prompt kata) "")
                   (or (dojo-sensei--origin-file ctx) "(project)")
                   (or (dojo-kata-what-clicked kata) "(none)"))
           (dojo-sensei--format-context-block ctx))))
    (dojo-ai-ask
     :prompt prompt
     :activity "Finding where to apply this skill"
     :preview 'pointers
     :on-done
     (lambda (full-text _stop)
       (let* ((parsed (dojo-sensei--extract-json full-text))
              (raw (and (listp parsed) (alist-get 'pointers parsed)))
              (ptrs (and (vectorp raw)
                         (<= 2 (length raw) 4)
                         (seq-every-p (lambda (s)
                                        (and (stringp s) (not (string-blank-p s))
                                             (not (string-match-p "[\r\n]" s))))
                                      raw)
                         (append raw nil))))
         (if (not ptrs)
             (let ((emsg "Sensei returned no valid Apply Pointers."))
               (dojo-sensei--mentor-insert (concat "\n" emsg "\n") 'dojo-fail-face)
               (when (functionp on-complete)
                 (funcall on-complete (list :ok nil :error emsg))))
           (let ((clean (mapcar #'string-trim ptrs)))
             (unless (dojo-kata-drill-p kata)
               (when-let* ((disk (dojo-org-find-kata (dojo-kata-project-root kata) (dojo-kata-id kata))))
                 (setf (dojo-kata-apply-pointers disk) clean)
                 (dojo-org-save-kata disk)))
             (setf (dojo-kata-apply-pointers kata) clean)
             (dojo-sensei--mentor-insert "\nApply Pointers (press C-c k w beside your project to toggle):\n" 'bold)
             (dolist (p clean)
               (dojo-sensei--mentor-insert (format "  • %s\n" p)))
             (when (functionp on-complete)
               (funcall on-complete (list :ok t :pointers clean)))))))
     :on-error
     (lambda (emsg)
       (when (functionp on-complete)
         (funcall on-complete (list :ok nil :error emsg)))))))

(provide 'dojo-sensei)
;;; dojo-sensei.el ends here
