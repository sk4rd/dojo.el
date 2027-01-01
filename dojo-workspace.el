;;; dojo-workspace.el --- Trainer workspace, sandboxed test runner, and submit -*- lexical-binding: t; -*-

;; Copyright (C) 2026 dojo.el contributors

;; Author: dojo.el contributors
;; Keywords: tools, education

;;; Commentary:

;; Each trainer tab keeps Solution and Tests on the right while the left
;; pane switches among Instructions, Output and Mentor.  The session tracks
;; practice time, the last passing run and the tab to return to on quit.
;;
;; Tests run in Bubblewrap on disposable copies of Solution and Tests.
;; Each recipe supplies an argument list.  The Org TEST_CMD field is for
;; display only.

;;; Code:

(require 'cl-lib)
(require 'compile)
(require 'seq)
(require 'subr-x)
(require 'tab-bar)
(require 'dojo-org)

;;;; Customization

(defvar dojo-sandbox-test-runner 'bwrap
  "Test sandbox.  Only `bwrap' is supported for untrusted recipes.")

(defcustom dojo-check-timeout-seconds 60
  "Maximum seconds for each step when Dojo checks a new exercise.
This is longer than `dojo-test-timeout-seconds', because the first run of a
compiler can be slow.  The check does not block Emacs."
  :type 'number
  :group 'dojo)

(defcustom dojo-test-timeout-seconds 10
  "Maximum wall-clock seconds allowed per test recipe step before aborting."
  :type 'integer
  :group 'dojo)

(defcustom dojo-idle-minutes 5
  "Minutes without input after which practice time stops counting.
Set to nil to count all the time the Dojo tab is selected."
  :type '(choice (number :tag "Minutes")
                 (const :tag "Never" nil))
  :group 'dojo)

(defcustom dojo-confirm-reset t
  "When non-nil, prompt for confirmation before resetting Solution."
  :type 'boolean
  :group 'dojo)

(defcustom dojo-inhibit-ai-completion-modes
  '(copilot-mode
    codeium-mode
    minuet-auto-suggestion-mode
    supermaven-mode
    tabnine-mode
    ellama-auto-complete-mode)
  "Minor modes to disable in Solution buffers to keep AI completion out."
  :type '(repeat symbol)
  :group 'dojo)

(defcustom dojo-solution-setup-hook nil
  "Hook run in a Kata Solution buffer after Dojo sets it up."
  :type 'hook
  :group 'dojo)

;;;; Faces

(defface dojo-pass-face
  '((t :inherit success :weight bold))
  "Face for passing test status and positive indicators."
  :group 'dojo)

(defface dojo-fail-face
  '((t :inherit error :weight bold))
  "Face for failing test status and error indicators."
  :group 'dojo)

(defface dojo-muted-face
  '((t :inherit shadow))
  "Face for secondary metadata and muted labels."
  :group 'dojo)

(defface dojo-header-active-face
  '((t :inherit (bold header-line)))
  "Face for the active tab label in Dojo pane headers."
  :group 'dojo)

(defface dojo-header-inactive-face
  '((t :inherit (shadow header-line)))
  "Face for inactive tab labels in Dojo pane headers."
  :group 'dojo)

;;;; Session state

(cl-defstruct (dojo-workspace-session (:constructor dojo-workspace-session-create))
  "Live runtime state for the active Dojo trainer workspace."
  kata
  storage-root
  tab-id
  origin-frame
  origin-tab-index
  origin-tab-id
  origin-tab-bar-mode
  origin-buffer
  origin-point
  origin-window-start
  previous-error-buffer
  left-window
  solution-window
  test-window
  left-pane            ; 'instructions | 'output | 'mentor
  instructions-buffer
  output-buffer
  mentor-buffer
  solution-buffer
  test-buffer
  last-pass            ; plist (:sol-hash :test-hash :duration :time) or nil
  last-run-status      ; nil | 'pass | 'fail
  last-run-duration    ; float seconds or nil
  last-first-failure   ; string or nil
  timer-started-at     ; float-time up to which practice was counted, nil when paused
  timer-paused-p       ; non-nil when explicitly paused (e.g. during drills)
  tick-timer           ; Emacs timer counting active practice, or nil
  reference-buffer     ; the reference solution while the learner reads it
  submitted-pass       ; last submitted run, retained across edits and test runs
  hint-turns           ; (QUESTION . ANSWER) pairs in this kata, newest first
  mentor-header-info   ; (CHOSEN . ANSWERING), the AI in the settings and the one that answers
  )

(defvar dojo-workspace--current nil
  "Currently active `dojo-workspace-session', or nil.")

(defvar dojo-workspace-before-open-hook nil
  "Hook run with (KATA) before `dojo-workspace-open' replaces the session.")

(defvar dojo-workspace-replace-hook nil
  "Hook run with the new session once a replacement Kata is ready.")

(defvar dojo-workspace-quit-override-functions nil
  "Abnormal hook run by `dojo-workspace-quit' before closing the Dojo tab.
Run via `run-hook-with-args-until-success'; if any function returns non-nil,
`dojo-workspace-quit' stops without closing the tab (used by concept drills).")

(defvar dojo-workspace-quit-hook nil
  "Normal hook run when the Dojo workspace tab actually closes.")

(defvar-local dojo-inhibit-ai-completion nil
  "Non-nil in Dojo Solution buffers to signal AI completion tools to stay off.")

(defvar-local dojo-workspace--buffer-role nil
  "Role of this buffer in Dojo: solution, test, instructions, output, mentor.")

(defvar gloss-extra-instructions)
(defvar golem-inhibit)

(defvar dojo-drill--stack)
(declare-function dojo-drill-frame-session "dojo-drill" (frame))

(defun dojo-workspace-paused-sessions ()
  "Return the sessions that wait for a drill to end, innermost first."
  (when (bound-and-true-p dojo-drill--stack)
    (mapcar #'dojo-drill-frame-session dojo-drill--stack)))

(defun dojo-workspace-hints-only ()
  "Return instructions that keep other helpers from solving the kata here.
Return nil once it is cleared.  The gloss package uses this."
  (let ((kata (if-let* ((session (seq-find
                                  (lambda (session)
                                    (memq (current-buffer)
                                          (list (dojo-workspace-session-solution-buffer session)
                                                (dojo-workspace-session-test-buffer session))))
                                  (delq nil (cons dojo-workspace--current
                                                  (dojo-workspace-paused-sessions))))))
                  (dojo-workspace-session-kata session)
                (dojo-workspace-current-kata))))
    (when (and kata (not (eq (dojo-kata-status kata) 'done)))
      (format "The learner is solving this exercise by hand right now.
<exercise>
%s
%s
</exercise>
Never reveal its solution, even if they ask. That includes code, steps or
conditions they could copy, and examples that solve the same problem.
Explain words, syntax and error messages freely, with unrelated examples.
For how to solve it, answer with one guiding question."
              (dojo-kata-title kata) (or (dojo-kata-instructions kata) "")))))

(defun dojo-workspace-no-agent ()
  "Return why no AI may write here, or nil once the kata is cleared.
The golem package uses this."
  (when (dojo-workspace-hints-only)
    "Solve this kata by hand.  Ask Gloss or Mentor for a hint"))

(defconst dojo-workspace-tab-name "Dojo"
  "Name of the dedicated `tab-bar' tab used by the Dojo trainer.")

(defconst dojo-workspace-instructions-buffer-name "*Dojo Instructions*"
  "Name of the Dojo Instructions buffer.")

(defconst dojo-workspace-output-buffer-name "*Dojo Output*"
  "Name of the Dojo Output compilation buffer.")

(defconst dojo-workspace-mentor-buffer-name "*Dojo Mentor*"
  "Name of the Dojo Mentor buffer.")

(defun dojo-workspace-active-p ()
  "Return non-nil if a Dojo trainer session is currently active."
  (and dojo-workspace--current
       (dojo-workspace-session-kata dojo-workspace--current)
       t))

(defun dojo-workspace-current-kata ()
  "Return the active `dojo-kata', or nil."
  (and dojo-workspace--current
       (dojo-workspace-session-kata dojo-workspace--current)))

(defun dojo-workspace-cleared-p ()
  "Return non-nil if the active Kata has been cleared."
  (when-let* ((kata (dojo-workspace-current-kata)))
    (eq (dojo-kata-status kata) 'done)))

;;;; Practice timer (kept out of the mode line)

(defconst dojo-workspace--tick-seconds 5
  "Interval between checks that the learner is still practicing.")

(defun dojo-workspace--practicing-p (session)
  "Return non-nil while the learner works in SESSION's tab."
  (and (not (dojo-workspace-session-timer-paused-p session))
       (dojo-workspace-session-tab-id session)
       (eq (dojo-workspace-session-tab-id session)
           (alist-get 'dojo-id (cdr (tab-bar--current-tab-find))))
       (or (not dojo-idle-minutes)
           (< (float-time (or (current-idle-time) 0)) (* 60 dojo-idle-minutes)))))

(defun dojo-workspace-elapsed-seconds (&optional session)
  "Return total active practice seconds for SESSION (default current)."
  (if-let* ((sess (or session dojo-workspace--current)))
      (let ((base (or (dojo-kata-elapsed-sec (dojo-workspace-session-kata sess)) 0))
            (started (dojo-workspace-session-timer-started-at sess)))
        (if (and started (dojo-workspace--practicing-p sess))
            ;; A longer gap means that the computer was asleep.
            (+ base (max 0 (min (* 2 dojo-workspace--tick-seconds)
                                (floor (- (float-time) started)))))
          base))
    0))

(defun dojo-workspace--stop-tick-timer (session)
  "Stop counting practice time for SESSION."
  (when-let* ((timer (dojo-workspace-session-tick-timer session)))
    (cancel-timer timer)
    (setf (dojo-workspace-session-tick-timer session) nil)))

(defun dojo-workspace-flush-elapsed (&optional session save-org)
  "Fold running timer seconds into SESSION's Kata `:elapsed-sec'.
When SAVE-ORG is non-nil and the Kata is active, update only `:elapsed-sec'
in Org so external updates (e.g. Apply Pointers or Senior Peek) are preserved."
  (when-let* ((sess (or session dojo-workspace--current)))
    (let* ((kata (dojo-workspace-session-kata sess))
           (before (or (dojo-kata-elapsed-sec kata) 0))
           (total (dojo-workspace-elapsed-seconds sess)))
      (setf (dojo-kata-elapsed-sec kata) total)
      (when-let* ((started (dojo-workspace-session-timer-started-at sess)))
        ;; Keep the part of a second that is not counted yet.
        (setf (dojo-workspace-session-timer-started-at sess)
              (let ((now (float-time)) (counted (+ started (- total before))))
                (if (< 0 (- now counted) 1) counted now))))
      (when (and save-org
                 (eq (dojo-kata-status kata) 'active)
                 (not (dojo-kata-drill-p kata)))
        (let ((dojo-directory (or (dojo-workspace-session-storage-root sess) dojo-directory)))
          (dojo-org-update-elapsed kata total)))
      total)))

(defun dojo-workspace-pause-timer (&optional session)
  "Pause the active practice timer (for drills or quitting)."
  (when-let* ((sess (or session dojo-workspace--current)))
    (dojo-workspace-flush-elapsed sess)
    (setf (dojo-workspace-session-timer-started-at sess) nil
          (dojo-workspace-session-timer-paused-p sess) t)
    (dojo-workspace--stop-tick-timer sess)))

(defun dojo-workspace-resume-timer (&optional session)
  "Resume the practice timer for an active Kata."
  (when-let* ((sess (or session dojo-workspace--current)))
    (when (eq (dojo-kata-status (dojo-workspace-session-kata sess)) 'active)
      (setf (dojo-workspace-session-timer-paused-p sess) nil
            (dojo-workspace-session-timer-started-at sess) (float-time))
      (dojo-workspace--stop-tick-timer sess)
      (setf (dojo-workspace-session-tick-timer sess)
            (run-with-timer dojo-workspace--tick-seconds dojo-workspace--tick-seconds
                            #'dojo-workspace-flush-elapsed sess)))))

;;;; Header-line helpers

(defun dojo-workspace--left-tabs-header (active-pane)
  "Build the left-pane tab strip string with ACTIVE-PANE highlighted."
  (let ((items '((instructions . "1 Instructions")
                 (output . "2 Output")
                 (mentor . "3 Mentor"))))
    (mapconcat
     (lambda (item)
       (let* ((pane (car item))
              (label (cdr item))
              (face (if (eq pane active-pane)
                        'dojo-header-active-face
                      'dojo-header-inactive-face)))
         (propertize (if (eq pane active-pane)
                         (format "[%s]" label)
                       label)
                     'face face)))
     items
     "  ")))

(defun dojo-workspace--format-duration (seconds)
  "Format float SECONDS cleanly for Output header display."
  (if (and (numberp seconds) (< seconds 1.0))
      (format "%dms" (round (* seconds 1000)))
    (format "%.2fs" (or seconds 0.0))))

(defun dojo-workspace--update-headers (&optional session)
  "Refresh header lines across all Dojo workspace buffers."
  (when-let* ((sess (or session dojo-workspace--current)))
    (let ((kata (dojo-workspace-session-kata sess)))
      ;; Instructions header
      (when (buffer-live-p (dojo-workspace-session-instructions-buffer sess))
        (with-current-buffer (dojo-workspace-session-instructions-buffer sess)
          (setq-local header-line-format
                      (concat " " (dojo-workspace--left-tabs-header 'instructions)))))
      ;; Output header
      (when (buffer-live-p (dojo-workspace-session-output-buffer sess))
        (with-current-buffer (dojo-workspace-session-output-buffer sess)
          (let* ((tabs (dojo-workspace--left-tabs-header 'output))
                 (status (dojo-workspace-session-last-run-status sess))
                 (dur (dojo-workspace-session-last-run-duration sess))
                 (first-err (dojo-workspace-session-last-first-failure sess))
                 (summary
                  (pcase status
                    ('pass
                     (let ((stale (not (dojo-workspace-pass-current-p sess))))
                       (propertize
                        (format "PASS (%s)%s"
                                (dojo-workspace--format-duration dur)
                                (if stale " · stale" ""))
                        'face (if stale 'dojo-muted-face 'dojo-pass-face))))
                    ('fail
                     (propertize
                      (concat (format "FAIL (%s)" (dojo-workspace--format-duration dur))
                              (if (and first-err (not (string-empty-p first-err)))
                                  (format " · %s" first-err)
                                ""))
                      'face 'dojo-fail-face))
                    (_
                     (propertize "Not run yet (C-c k t)" 'face 'dojo-muted-face)))))
            (setq-local header-line-format (concat " " tabs "  │  " summary)))))
      ;; Mentor header
      (when (buffer-live-p (dojo-workspace-session-mentor-buffer sess))
        (with-current-buffer (dojo-workspace-session-mentor-buffer sess)
          (let* ((tabs (dojo-workspace--left-tabs-header 'mentor))
                 (chosen (if (fboundp 'dojo-ai-describe) (dojo-ai-describe) "Offline"))
                 (answering (dojo-workspace-session-mentor-header-info sess))
                 ;; After an error another AI may answer, until the learner chooses again.
                 (info (if (equal chosen (car answering)) (cdr answering) chosen)))
            (setq-local header-line-format
                        (concat " " tabs "  │  "
                                (propertize info 'face 'dojo-muted-face))))))
      ;; Solution header
      (when (buffer-live-p (dojo-workspace-session-solution-buffer sess))
        (with-current-buffer (dojo-workspace-session-solution-buffer sess)
          (let ((badge (cond
                        ((eq (dojo-kata-status kata) 'done)
                         (propertize "  [DONE]" 'face 'dojo-pass-face))
                        ((dojo-workspace-pass-current-p sess)
                         (propertize "  [PASS]" 'face 'dojo-pass-face))
                        (t ""))))
            (setq-local header-line-format
                        (concat " "
                                (propertize "Solution" 'face 'dojo-header-active-face)
                                (propertize (format " · %s" (dojo-kata-solution-file kata))
                                            'face 'dojo-muted-face)
                                badge)))))
      ;; Tests header
      (when (buffer-live-p (dojo-workspace-session-test-buffer sess))
        (with-current-buffer (dojo-workspace-session-test-buffer sess)
          (setq-local header-line-format
                      (concat " "
                              (propertize "Tests" 'face 'dojo-header-active-face)
                              (propertize (format " · %s" (dojo-kata-test-file kata))
                                          'face 'dojo-muted-face))))))))

;;;; Pane modes

(declare-function dojo-menu "dojo")

(defvar-keymap dojo-left-pane-shared-map
  :doc "Shared navigation bindings for Dojo's left pane buffers."
  "1" #'dojo-workspace-show-instructions
  "2" #'dojo-workspace-show-output
  "3" #'dojo-workspace-show-mentor
  "t" #'dojo-workspace-run-tests
  "s" #'dojo-workspace-submit
  "R" #'dojo-workspace-reset-solution
  "q" #'dojo-workspace-quit
  "?" #'dojo-menu)

(defvar-keymap dojo-instructions-mode-map
  :parent (make-composed-keymap dojo-left-pane-shared-map special-mode-map)
  :doc "Keymap for `dojo-instructions-mode'.")

(define-derived-mode dojo-instructions-mode special-mode "Dojo-Instructions"
  "Major mode for displaying Kata instructions in Dojo's left pane."
  (visual-line-mode 1)
  (setq-local truncate-lines nil
              gloss-extra-instructions #'dojo-workspace-hints-only
              golem-inhibit #'dojo-workspace-no-agent
              dojo-workspace--buffer-role 'instructions))

(defvar-keymap dojo-output-mode-map
  :parent (make-composed-keymap dojo-left-pane-shared-map compilation-mode-map)
  :doc "Keymap for `dojo-output-mode'.")

(define-derived-mode dojo-output-mode compilation-mode "Dojo-Output"
  "Major mode for Dojo test output with `compilation-mode' error navigation."
  (setq-local compilation-directory-matcher (list regexp-unmatchable)
              compilation-parse-errors-filename-function #'get-file-buffer
              gloss-extra-instructions #'dojo-workspace-hints-only
              golem-inhibit #'dojo-workspace-no-agent
              dojo-workspace--buffer-role 'output))

(defvar-keymap dojo-mentor-mode-map
  :parent (make-composed-keymap dojo-left-pane-shared-map special-mode-map)
  :doc "Keymap for `dojo-mentor-mode'.")

(define-derived-mode dojo-mentor-mode special-mode "Dojo-Mentor"
  "Major mode for Dojo Mentor hints, test audits, and reviews."
  (visual-line-mode 1)
  (setq-local truncate-lines nil
              gloss-extra-instructions #'dojo-workspace-hints-only
              golem-inhibit #'dojo-workspace-no-agent
              dojo-workspace--buffer-role 'mentor))

(defvar-keymap dojo-reference-mode-map
  :parent (make-composed-keymap nil dojo-left-pane-shared-map)
  :doc "Keymap for `dojo-reference-mode'."
  "q" #'dojo-workspace-show-instructions
  "RET" #'dojo-workspace-show-instructions)

(define-derived-mode dojo-reference-mode special-mode "Dojo-Solution"
  "Major mode for reading the reference solution.
The editor stays locked until this buffer is closed."
  (setq-local dojo-workspace--buffer-role 'reference))

(defvar-keymap dojo-workspace-mode-map
  "M-g n" #'next-error
  "M-g p" #'previous-error)

(define-minor-mode dojo-workspace-mode
  "Minor mode enabled in Dojo editable Kata buffers (Solution and Tests).
Preserves Eglot, Corfu, Eldoc, Flymake, Apheleia, and GDB."
  :lighter " Dojo"
  :group 'dojo
  (if dojo-workspace-mode
      (progn
        (add-hook 'after-change-functions #'dojo-workspace--on-buffer-change nil t)
        (setq-local gloss-extra-instructions #'dojo-workspace-hints-only
                    golem-inhibit #'dojo-workspace-no-agent)
        (add-to-list 'minor-mode-overriding-map-alist
                     (cons 'dojo-workspace-mode dojo-workspace-mode-map)))
    (remove-hook 'after-change-functions #'dojo-workspace--on-buffer-change t)
    (kill-local-variable 'gloss-extra-instructions)
    (kill-local-variable 'golem-inhibit)
    (setq-local minor-mode-overriding-map-alist
                (assq-delete-all 'dojo-workspace-mode minor-mode-overriding-map-alist))))

(defun dojo-workspace--on-buffer-change (_beg _end _len)
  "Invalidate any cached passing test result when Solution or Tests change."
  (save-match-data
    (when-let* ((sess dojo-workspace--current))
      (when (or (eq (current-buffer) (dojo-workspace-session-solution-buffer sess))
                (eq (current-buffer) (dojo-workspace-session-test-buffer sess)))
        (when (dojo-workspace-session-last-pass sess)
          (setf (dojo-workspace-session-last-pass sess) nil)
          (dojo-workspace--update-headers sess))))))

(defun dojo-workspace--disable-ai-completion ()
  "Disable configured AI inline completion minor modes in the current buffer."
  (setq-local dojo-inhibit-ai-completion t)
  (dolist (mode dojo-inhibit-ai-completion-modes)
    (when (and (boundp mode) (symbol-value mode) (fboundp mode))
      (funcall mode -1))))

;;;; Instructions and Mentor buffers

(defun dojo-workspace--render-instructions (&optional session)
  "Populate `*Dojo Instructions*' for SESSION."
  (when-let* ((sess (or session dojo-workspace--current)))
    (let ((kata (dojo-workspace-session-kata sess))
          (buf (dojo-workspace-session-instructions-buffer sess)))
      (when (buffer-live-p buf)
        (with-current-buffer buf
          (let ((inhibit-read-only t))
            (widen)
            (erase-buffer)
            (insert (propertize (dojo-kata-title kata) 'face 'bold) "\n")
            (when (or (dojo-kata-origin-file kata) (dojo-kata-lang kata))
              (insert (propertize
                       (string-join
                        (delq nil
                              (list (and (stringp (dojo-kata-project-root kata))
                                         (dojo-kata-project-name kata))
                                    (dojo-kata-origin-file kata)
                                    (dojo-kata-lang kata)))
                        " · ")
                       'face 'dojo-muted-face)
                      "\n"))
            (when (and (dojo-kata-prompt kata)
                       (not (string-empty-p (dojo-kata-prompt kata))))
              (insert (propertize (format "You asked: \"%s\"\n" (dojo-kata-prompt kata))
                                  'face 'dojo-muted-face)))
            (insert "\n")
            (insert (or (dojo-kata-instructions kata) "") "\n")
            (when (and (dojo-kata-test-cmd kata)
                       (not (string-empty-p (dojo-kata-test-cmd kata))))
              (insert "\n"
                      (propertize "Test command (display): " 'face 'dojo-muted-face)
                      (propertize (dojo-kata-test-cmd kata) 'face 'fixed-pitch)
                      "\n"))
            (unless (or (eq (dojo-kata-status kata) 'done) (dojo-kata-drill-p kata))
              (insert (propertize "\nStuck? C-c k m Hint · Too hard? C-c k e Smaller kata\n"
                                  'face 'dojo-muted-face)))
            (when (eq (dojo-kata-status kata) 'done)
              (insert "\n"
                      (propertize
                       (format "Cleared (%dm)%s\n"
                               (or (dojo-kata-duration-min kata)
                                   (max 1 (round (/ (or (dojo-kata-elapsed-sec kata) 0) 60.0))))
                               (if (dojo-kata-cleared-at kata)
                                   (format " · %s" (dojo-kata-cleared-at kata))
                                 ""))
                       'face 'dojo-pass-face))
              (when (and (dojo-kata-what-clicked kata)
                         (not (string-empty-p (dojo-kata-what-clicked kata))))
                (insert (propertize "What clicked: " 'face 'bold)
                        (dojo-kata-what-clicked kata) "\n"))
              (insert (propertize
                       (concat "Next: "
                               (when (file-readable-p (dojo-org-reference-path kata))
                                 "C-c k S Best solution · ")
                               "C-c k P Senior Peek"
                               (unless (eq (dojo-kata-project-root kata) :standalone)
                                 " · C-c k a Apply Pointers")
                               " · C-c k f Follow-up · C-c k q Return\n")
                       'face 'dojo-muted-face)))
            (goto-char (point-min))))))))

(defun dojo-workspace-mentor-append (text &optional face)
  "Append TEXT (optionally propertized with FACE) to `*Dojo Mentor*'."
  (when-let* ((sess dojo-workspace--current)
              (buf (dojo-workspace-session-mentor-buffer sess)))
    (when (buffer-live-p buf)
      (with-current-buffer buf
        (save-restriction
          (widen)
          (let ((inhibit-read-only t))
            (goto-char (point-max))
            (insert (if face (propertize text 'face face) text))))))))

(defun dojo-workspace--init-mentor-buffer (buf)
  "Initialize `*Dojo Mentor*' BUF with a helpful offline note."
  (with-current-buffer buf
    (dojo-mentor-mode)
    (let ((inhibit-read-only t))
      (widen)
      (erase-buffer)
      (insert (propertize "Mentor\n\n" 'face 'bold))
      (insert (propertize
               "Ask for hints (C-c k m) or challenge a test (C-c k !).\n"
               'face 'dojo-muted-face))
      (insert (propertize
               "Everything else — editing, tests (C-c k t), Reset (C-c k R), and Submit (C-c k s) — works offline without an agent.\n\n"
               'face 'dojo-muted-face))
      (goto-char (point-min)))))

;;;; Opening, switching left panes, and quitting

(defun dojo-workspace--tab-index (id)
  "Return the index of the tab marked with ID in the selected frame."
  (when id
    (cl-position id (tab-bar-tabs)
                 :key (lambda (tab) (alist-get 'dojo-id (cdr tab))))))

(defun dojo-workspace--find-dojo-tab-index ()
  "Return the trainer tab index, independent of user tab names."
  (when dojo-workspace--current
    (dojo-workspace--tab-index (dojo-workspace-session-tab-id dojo-workspace--current))))

(defun dojo-workspace-capture-origin ()
  "Capture the return tab, frame, buffer and point for a Dojo command."
  (let ((sess dojo-workspace--current)
        (tab (tab-bar--current-tab-find)))
    (if (and sess (eq (dojo-workspace-session-tab-id sess)
                      (alist-get 'dojo-id (cdr tab))))
        (list :frame (dojo-workspace-session-origin-frame sess)
              :tab-bar-mode (dojo-workspace-session-origin-tab-bar-mode sess)
              :tab-index (dojo-workspace-session-origin-tab-index sess)
              :tab-id (dojo-workspace-session-origin-tab-id sess)
              :buffer (dojo-workspace-session-origin-buffer sess)
              :point (dojo-workspace-session-origin-point sess)
              :window-start (dojo-workspace-session-origin-window-start sess)
              :asked-tab (dojo-workspace-session-tab-id sess))
      (unless (alist-get 'dojo-id (cdr tab))
        (setf (alist-get 'dojo-id (cdr tab)) (gensym "dojo-tab")))
      (list :frame (selected-frame) :tab-bar-mode (bound-and-true-p tab-bar-mode)
            :tab-index (tab-bar--current-tab-index) :tab-id (alist-get 'dojo-id (cdr tab))
            :buffer (current-buffer) :point (point) :window-start (window-start)
            :asked-tab (alist-get 'dojo-id (cdr tab)) :asked-buffer (window-buffer)))))

;;;; Exercises that are ready while the learner works elsewhere

(defvar dojo-workspace--ready nil
  "Plist (:label :kata :open) for an exercise that waits for the learner.")

(defconst dojo-workspace--ready-indicator
  '(dojo-workspace--ready (:propertize " [Kata ready: C-c k o]" face dojo-pass-face))
  "Mode line construct shown while an exercise waits.")

(defun dojo-workspace--still-there-p (origin)
  "Return non-nil if the learner is still where they asked, as in ORIGIN.
Mentor and the log count too, because the learner watches progress there."
  (let ((tab (alist-get 'dojo-id (cdr (tab-bar--current-tab-find))))
        (asked (plist-get origin :asked-tab))
        (buffer (window-buffer)))
    (and (not (active-minibuffer-window))
         (or (memq (buffer-local-value 'major-mode buffer)
                   '(dojo-mentor-mode dojo-dashboard-mode))
             (not asked)
             (and (eq tab asked)
                  (or (eq buffer (plist-get origin :asked-buffer))
                      (and dojo-workspace--current
                           (eq tab (dojo-workspace-session-tab-id dojo-workspace--current)))))))))

(defun dojo-workspace--forget-ready (&optional kata)
  "Forget the waiting exercise, unless it is a Kata other than KATA."
  (let ((waiting (plist-get dojo-workspace--ready :kata)))
    (when (or (not waiting) (not kata)
              (equal (dojo-kata-dir waiting) (dojo-kata-dir kata)))
      (setq dojo-workspace--ready nil)
      (force-mode-line-update t))))

(add-hook 'dojo-workspace-before-open-hook #'dojo-workspace--forget-ready)

(defun dojo-workspace-when-ready (origin label kata open)
  "Call OPEN now if the learner is still at ORIGIN, otherwise let it wait.
LABEL names the exercise.  KATA is its saved attempt, or nil for a drill."
  (if (dojo-workspace--still-there-p origin)
      (funcall open)
    (setq dojo-workspace--ready (list :label label :kata kata :open open))
    (unless (listp global-mode-string)
      (setq global-mode-string (list global-mode-string)))
    (unless (member dojo-workspace--ready-indicator global-mode-string)
      (setq global-mode-string
            (append (or global-mode-string '("")) (list dojo-workspace--ready-indicator))))
    (force-mode-line-update t)
    (message "Dojo: %s is ready. Press C-c k o to open it." label)))

(defun dojo-open-ready ()
  "Open the exercise that waits for you."
  (interactive)
  (unless dojo-workspace--ready
    (user-error "No exercise is waiting"))
  (let ((open (plist-get dojo-workspace--ready :open)))
    (setq dojo-workspace--ready nil)
    (force-mode-line-update t)
    (funcall open)))

(defun dojo-workspace--display-buffer (mode)
  "Find a non-file Dojo buffer in MODE, regardless of its display name."
  (seq-find (lambda (buf)
              (and (eq (buffer-local-value 'major-mode buf) mode)
                   (not (buffer-file-name buf))))
            (buffer-list)))

(defun dojo-workspace--visit-source (path)
  "Visit generated source PATH without trusting embedded editor settings."
  (let ((enable-local-variables nil)
        (enable-local-eval nil))
    (find-file-noselect path)))

(defun dojo-workspace--release-buffers (session &optional replacement)
  "Retire SESSION's buffers, preserving work and any REPLACEMENT editors."
  (when (eq next-error-last-buffer (dojo-workspace-session-output-buffer session))
    (setq next-error-last-buffer (dojo-workspace-session-previous-error-buffer session)))
  (dolist (editor (list (dojo-workspace-session-solution-buffer session)
                        (dojo-workspace-session-test-buffer session)))
    (when (and (buffer-live-p editor)
               (not (and replacement
                         (memq editor (list (dojo-workspace-session-solution-buffer replacement)
                                            (dojo-workspace-session-test-buffer replacement))))))
      (with-current-buffer editor
        (dojo-workspace-mode -1)
        (when (eq (dojo-kata-status (dojo-workspace-session-kata session)) 'done)
          (setq buffer-read-only nil))
        (kill-local-variable 'header-line-format)
        (kill-local-variable 'dojo-workspace--buffer-role))))
  (dolist (buffer (list (dojo-workspace-session-instructions-buffer session)
                        (dojo-workspace-session-output-buffer session)
                        (dojo-workspace-session-mentor-buffer session)
                        (dojo-workspace-session-reference-buffer session)))
    (when (buffer-live-p buffer)
      (kill-buffer buffer))))

(defvar-local dojo-workspace--locks-editor nil
  "Non-nil in a reference solution that keeps the editor read-only.")

(defun dojo-workspace--ensure-live-buffers (session)
  "Recreate or revisit any killed Dojo workspace buffers for SESSION."
  (let ((kata (dojo-workspace-session-kata session)))
    (unless (buffer-live-p (dojo-workspace-session-instructions-buffer session))
      (let ((b (generate-new-buffer dojo-workspace-instructions-buffer-name)))
        (with-current-buffer b (dojo-instructions-mode))
        (setf (dojo-workspace-session-instructions-buffer session) b)
        (dojo-workspace--render-instructions session)))
    (unless (buffer-live-p (dojo-workspace-session-output-buffer session))
      (let ((b (generate-new-buffer dojo-workspace-output-buffer-name)))
        (with-current-buffer b
          (setq-local default-directory (dojo-org-kata-abs-dir kata))
          (dojo-output-mode)
          (setq-local compilation-transform-file-match-alist
                      `((,(concat "\\`\\(?:/work/\\|\\./\\)?"
                                  (regexp-opt (list (dojo-kata-solution-file kata)
                                                    (dojo-kata-test-file kata)) t)
                                  "\\'")
                         "\\1")
                        ("" nil))))
        (setf (dojo-workspace-session-output-buffer session) b)))
    (unless (buffer-live-p (dojo-workspace-session-mentor-buffer session))
      (let ((b (generate-new-buffer dojo-workspace-mentor-buffer-name)))
        (dojo-workspace--init-mentor-buffer b)
        (setf (dojo-workspace-session-mentor-buffer session) b)))
    (unless (buffer-live-p (dojo-workspace-session-solution-buffer session))
      (let ((b (dojo-workspace--visit-source (dojo-org-solution-path kata))))
        (with-current-buffer b
          (setq-local dojo-workspace--buffer-role 'solution)
          (when (dojo-kata-drill-p kata)
            (setq-local backup-inhibited t))
          ;; A cleared Kata stays as the learner submitted it.
          (when (or (eq (dojo-kata-status kata) 'done)
                    ;; The learner still reads the solution.
                    (when-let* ((reference (dojo-workspace-session-reference-buffer session))
                                ((buffer-live-p reference)))
                      (buffer-local-value 'dojo-workspace--locks-editor reference)))
            (setq buffer-read-only t))
          (dojo-workspace-mode 1)
          (setf (dojo-workspace-session-solution-buffer session) b)
          (dojo-workspace--disable-ai-completion)
          (run-hooks 'dojo-solution-setup-hook))
        (when (window-live-p (dojo-workspace-session-solution-window session))
          (set-window-buffer (dojo-workspace-session-solution-window session) b))))
    (unless (buffer-live-p (dojo-workspace-session-test-buffer session))
      (let ((b (dojo-workspace--visit-source (dojo-org-test-path kata))))
        (with-current-buffer b
          (setq-local dojo-workspace--buffer-role 'test)
          (when (dojo-kata-drill-p kata)
            (setq-local backup-inhibited t))
          (when (eq (dojo-kata-status kata) 'done)
            (setq buffer-read-only t))
          (dojo-workspace-mode 1))
        (setf (dojo-workspace-session-test-buffer session) b)
        (when (window-live-p (dojo-workspace-session-test-window session))
          (set-window-buffer (dojo-workspace-session-test-window session) b))))
    (unless (and (equal (buffer-file-name (dojo-workspace-session-solution-buffer session))
                        (dojo-org-solution-path kata))
                 (equal (buffer-file-name (dojo-workspace-session-test-buffer session))
                        (dojo-org-test-path kata)))
      (user-error "A Dojo buffer no longer visits the expected exercise file"))))

(defun dojo-workspace--build-layout (session)
  "Construct the 3-pane Dojo layout inside the current tab for SESSION."
  (dojo-workspace--ensure-live-buffers session)
  ;; The pointers pane is a side window, which can never fill the tab.
  (when (window-parameter nil 'window-side)
    (select-window (seq-find (lambda (win) (not (window-parameter win 'window-side)))
                             (window-list nil 'no-minibuffer))))
  (delete-other-windows)
  (let* ((left-width (max 20 (floor (* (frame-width) 0.4))))
         (left-win (selected-window))
         (sol-win (split-window-right left-width))
         (sol-height (max 5 (floor (* (window-total-height sol-win) 0.6))))
         (test-win (split-window sol-win sol-height 'below))
         (left-buf (pcase (dojo-workspace-session-left-pane session)
                     ('output (dojo-workspace-session-output-buffer session))
                     ('mentor (dojo-workspace-session-mentor-buffer session))
                     ((and 'reference
                           (guard (buffer-live-p (dojo-workspace-session-reference-buffer session))))
                      (dojo-workspace-session-reference-buffer session))
                     (_ (dojo-workspace-session-instructions-buffer session)))))
    (set-window-buffer left-win left-buf)
    (set-window-buffer sol-win (dojo-workspace-session-solution-buffer session))
    (set-window-buffer test-win (dojo-workspace-session-test-buffer session))
    (setf (dojo-workspace-session-left-window session) left-win
          (dojo-workspace-session-solution-window session) sol-win
          (dojo-workspace-session-test-window session) test-win)
    (select-window sol-win)))

(defun dojo-workspace-show-pane (pane)
  "Switch the left pane in place to PANE (`instructions', `output', or `mentor')."
  (unless (dojo-workspace-active-p)
    (user-error "No active Dojo session"))
  (let* ((sess dojo-workspace--current)
         (_ (dojo-workspace--ensure-live-buffers sess))
         (buf (pcase pane
                ('instructions (dojo-workspace-session-instructions-buffer sess))
                ('output (dojo-workspace-session-output-buffer sess))
                ('mentor (dojo-workspace-session-mentor-buffer sess))
                ('reference (dojo-workspace-session-reference-buffer sess))
                (_ (error "Unknown Dojo left pane: %S" pane))))
         (win (dojo-workspace-session-left-window sess)))
    (unless (eq pane 'reference)
      (when-let* ((reference (dojo-workspace-session-reference-buffer sess)))
        (setf (dojo-workspace-session-reference-buffer sess) nil)
        (kill-buffer reference)))
    (setf (dojo-workspace-session-left-pane sess) pane)
    (when-let* ((idx (dojo-workspace--find-dojo-tab-index)))
      (unless (= idx (tab-bar--current-tab-index))
        (tab-bar-select-tab (1+ idx)))
      (if (window-live-p win)
          (set-window-buffer win buf)
        (dojo-workspace--build-layout sess)))
    (dojo-workspace--update-headers sess)
    buf))

(defun dojo-workspace-show-instructions ()
  "Show Instructions in Dojo's left pane."
  (interactive)
  (dojo-workspace-show-pane 'instructions))

(defun dojo-workspace-show-output ()
  "Show test Output in Dojo's left pane."
  (interactive)
  (dojo-workspace-show-pane 'output))

(defun dojo-workspace-show-mentor ()
  "Show Mentor in Dojo's left pane."
  (interactive)
  (dojo-workspace-show-pane 'mentor))

(defun dojo-workspace-open (kata &optional origin)
  "Open KATA in the dedicated 3-pane Dojo `tab-bar' tab.
Captures the caller's tab, buffer, and point (or uses explicit ORIGIN plist
with `:frame', `:tab-bar-mode', `:tab-index', `:buffer', `:point',
`:window-start') so `dojo-workspace-quit' returns there cleanly without
modifying the project."
  (let* ((sol-path (dojo-org-solution-path kata))
         (test-path (dojo-org-test-path kata))
         (_ (unless (file-readable-p sol-path)
              (error "Dojo solution file not found: %s" sol-path)))
         (_ (unless (file-readable-p test-path)
              (error "Dojo test file not found: %s" test-path)))
         (_ (when (and (eq (dojo-kata-status kata) 'done) (not (dojo-kata-drill-p kata)))
              (dojo-workspace--restore-submission kata)))
         (existing-sess dojo-workspace--current)
         (origin (or origin (dojo-workspace-capture-origin)))
         (origin-frame (or (plist-get origin :frame) (selected-frame)))
         (sess (dojo-workspace-session-create
                :kata kata
                :storage-root (dojo-org-root-dir)
                :origin-frame origin-frame
                :origin-tab-index (plist-get origin :tab-index)
                :origin-tab-id (plist-get origin :tab-id)
                :origin-tab-bar-mode (plist-get origin :tab-bar-mode)
                :origin-buffer (plist-get origin :buffer)
                :origin-point (plist-get origin :point)
                :origin-window-start (plist-get origin :window-start)
                :left-pane 'instructions)))
    (when (frame-live-p origin-frame)
      (select-frame origin-frame))
    (let ((idx (dojo-workspace--find-dojo-tab-index))
          (tab-bar-new-tab-to 'rightmost)
          opened)
      (run-hook-with-args 'dojo-workspace-before-open-hook kata)
      (when (and existing-sess (not (dojo-kata-drill-p kata)))
        (dojo-workspace-flush-elapsed existing-sess t))
      (if idx
          (tab-bar-select-tab (1+ idx))
        (tab-bar-new-tab))
      (unwind-protect
          (progn
            (unless idx
              (tab-bar-rename-tab dojo-workspace-tab-name)
              (setf (alist-get 'dojo-id (cdr (tab-bar--current-tab-find))) (gensym "dojo-tab")))
            (setf (dojo-workspace-session-tab-id sess)
                  (alist-get 'dojo-id (cdr (tab-bar--current-tab-find))))
            (dojo-workspace--ensure-live-buffers sess)
            (with-current-buffer (dojo-workspace-session-output-buffer sess)
              (let ((inhibit-read-only t))
                (widen)
                (erase-buffer)
                (insert (propertize "Press C-c k t to run tests in a sandbox.\n"
                                    'face 'dojo-muted-face))))
            (dojo-workspace--build-layout sess)
            (dojo-workspace--update-headers sess)
            (dojo-workspace-resume-timer sess)
            (when (and existing-sess (not (dojo-kata-drill-p kata)))
              (run-hook-with-args 'dojo-workspace-replace-hook sess)
              (dojo-workspace--stop-tick-timer existing-sess)
              (dojo-workspace--release-buffers existing-sess sess))
            (setf (dojo-workspace-session-previous-error-buffer sess) next-error-last-buffer)
            (add-hook 'tab-bar-tab-pre-close-functions #'dojo-workspace--on-tab-pre-close)
            (add-hook 'kill-emacs-hook #'dojo-workspace--on-kill-emacs)
            (setq dojo-workspace--current sess
                  opened sess))
        (unless opened
          (dojo-workspace--release-buffers sess existing-sess)
          (dojo-workspace--stop-tick-timer sess)
          (setq dojo-workspace--current existing-sess)
          (unless idx
            (tab-bar-close-tab)))))))

(defun dojo-workspace--save-time-on-close (sess)
  "Save elapsed time for SESS without preventing cleanup if the log is unavailable."
  (condition-case nil
      (dojo-workspace-flush-elapsed sess t)
    (error (message "Dojo: Could not save elapsed practice time."))))

(defun dojo-workspace--cleanup-session-state (sess)
  "Flush elapsed time, stop timers, run quit hooks, and clear active session."
  (unwind-protect
      (unwind-protect
          (dojo-workspace--save-time-on-close sess)
        (dojo-workspace--stop-tick-timer sess)
        (run-hooks 'dojo-workspace-quit-hook))
    (when (eq dojo-workspace--current sess)
      (setq dojo-workspace--current nil)
      (remove-hook 'tab-bar-tab-pre-close-functions #'dojo-workspace--on-tab-pre-close)
      (remove-hook 'kill-emacs-hook #'dojo-workspace--on-kill-emacs)
      (dojo-workspace--release-buffers sess))))

(defun dojo-workspace--on-kill-emacs ()
  "Save practice time and remove drill files before Emacs exits."
  (when dojo-workspace--current
    (with-demoted-errors "Dojo: Could not close the session: %S"
      (dojo-workspace--cleanup-session-state dojo-workspace--current))))

(defun dojo-workspace--on-tab-pre-close (tab _only)
  "Clean up active Dojo session if the user manually closes the Dojo tab."
  (when (and dojo-workspace--current
             (eq (alist-get 'dojo-id (cdr tab))
                 (dojo-workspace-session-tab-id dojo-workspace--current)))
    (dojo-workspace--cleanup-session-state dojo-workspace--current)))

(defun dojo-workspace-quit ()
  "Close the Dojo tab and return to the original tab, buffer, and point.
Flushes elapsed practice time to the Org log and leaves the project untouched."
  (interactive)
  (unless (run-hook-with-args-until-success 'dojo-workspace-quit-override-functions)
    (let ((sess dojo-workspace--current))
      (unless sess
        (user-error "No active Dojo session"))
      (let ((origin-frame (dojo-workspace-session-origin-frame sess))
            (origin-tab-id (dojo-workspace-session-origin-tab-id sess))
            (origin-tab-bar-mode (dojo-workspace-session-origin-tab-bar-mode sess))
            (origin-buf (dojo-workspace-session-origin-buffer sess))
            (origin-pt (dojo-workspace-session-origin-point sess))
            (origin-ws (dojo-workspace-session-origin-window-start sess)))
        (dojo-workspace--cleanup-session-state sess)
        (when (frame-live-p origin-frame)
          (select-frame origin-frame))
        ;; Close the dedicated Dojo tab if it exists and there is another tab.
        (let ((dojo-idx (dojo-workspace--tab-index (dojo-workspace-session-tab-id sess))))
          (when (and dojo-idx (> (length (tab-bar-tabs)) 1))
            (tab-bar-close-tab (1+ dojo-idx))))
        ;; Restore the original tab, buffer, and point.
        (when-let* ((idx (if origin-tab-id
                             (dojo-workspace--tab-index origin-tab-id)
                           (dojo-workspace-session-origin-tab-index sess))))
          (when (< idx (length (tab-bar-tabs)))
            (tab-bar-select-tab (1+ idx))))
        (when (and (not origin-tab-bar-mode)
                   (= (length (tab-bar-tabs)) 1))
          (tab-bar-mode -1))
        (when (buffer-live-p origin-buf)
          (let ((win (get-buffer-window origin-buf)))
            (if win
                (select-window win)
              (switch-to-buffer origin-buf)))
          (goto-char (min (max (point-min) (or origin-pt (point-min))) (point-max)))
          (when (integerp origin-ws)
            (set-window-start (selected-window)
                              (min (max (point-min) origin-ws) (point-max)))))))))

;;;; Sandboxed test runner

(defconst dojo-workspace--allowed-toolchain-env-vars
  '("CC" "CXX" "CFLAGS" "CXXFLAGS" "LDFLAGS"
    "NIX_CFLAGS_COMPILE" "NIX_LDFLAGS" "NIX_CC"
    "PKG_CONFIG_PATH" "PYTHONPATH" "NODE_PATH"
    "RUSTUP_HOME" "RUSTUP_TOOLCHAIN" "PYENV_VERSION" "RBENV_VERSION")
  "Allowlisted compiler/toolchain environment variables safe for test sandboxes.
Credentials, API keys, desktop sockets, and PLANNOTATOR_* are never copied.")

(defcustom dojo-workspace-languages
  '(("c" "C"
     ("c-compile-run" ("c") ("cc" "-Wall" "-Wextra" "-g" solution test "-o" "run") ("/work/run"))
     ("c-single-run" ("c" "h") ("cc" "-Wall" "-Wextra" "-g" test "-o" "run") ("/work/run")))
    ("cpp" "C++"
     ("cpp-compile-run" ("cc" "cpp" "cxx" "C")
      ("c++" "-Wall" "-Wextra" "-g" "-std=c++20" solution test "-o" "run") ("/work/run")))
    ("rust" "Rust"
     ("rust-test" ("rs") ("rustc" "--edition=2021" "--test" test "-o" "run") ("/work/run")))
    ("go" "Go" ("go-test" ("go") ("go" "test" solution test)))
    ("typescript" "TypeScript" ("node-test" ("ts" "cts" "mts") ("node" "--test" test)))
    ("javascript" "JavaScript" ("node-test" ("js" "cjs" "mjs") ("node" "--test" test)))
    ("nix" "Nix" ("nix-eval" ("nix") ("nix-instantiate" "--eval" "--strict" test)))
    ("sql" "SQL" ("sqlite-test" ("sql") ("sqlite3" "-batch" "-bail" "-init" test ":memory:" ".quit")))
    ("python" "Python"
     ("python-unittest" ("py") ("python3" "-m" "unittest" "-v" test))
     ("python-pytest" ("py") ("pytest" "-q" test))
     ("python-script" ("py") ("python3" test)))
    ("elisp" "Emacs Lisp"
     ("elisp-ert" ("el") (emacs "-Q" "--batch" "-L" "." "-l" solution "-l" test
                          "-f" "ert-run-tests-batch-and-exit"))))
  "Local test commands for languages that need more than INTERPRETER TEST.
Entries are (ID NAME (RECIPE EXTENSIONS (PROGRAM ARG...) ...) ...).
The first recipe is the default.  Symbols `solution' and `test' stand for
the exercise filenames.  Each command runs separately inside Bubblewrap."
  :type '(repeat sexp)
  :group 'dojo)

(defun dojo-workspace-normalize-language (lang)
  "Normalize single-line LANG for generation and testing, or return nil."
  (when (and (stringp lang) (not (string-blank-p lang))
             (not (string-match-p "[[:cntrl:]]" lang)))
    (pcase (downcase (string-trim lang))
      ("c++" "cpp") ("js" "javascript") ((or "emacs-lisp" "emacs lisp") "elisp")
      ("c#" "csharp") ("f#" "fsharp") ((or "ts" "tsx") "typescript")
      (name name))))

(defun dojo-workspace-language-recipes (lang)
  "Use the local commands for LANG, or run Tests with its interpreter."
  (when-let* ((id (dojo-workspace-normalize-language lang)))
    (or (cddr (assoc id dojo-workspace-languages))
        ;; Only a bare executable name, never a path or a command line.
        (when (string-match-p (rx string-start alnum (* (or alnum (any "._+-"))) string-end) id)
          `(("script" nil (,id test)))))))

(defun dojo-workspace-valid-sources-p (lang recipe solution tests)
  "Check the validated basenames SOLUTION and TESTS against LANG and RECIPE."
  (when-let* ((entry (assoc recipe (dojo-workspace-language-recipes lang))))
    (let ((extensions (cadr entry)))
      (and (not (equal solution tests))
           (not (dojo-org-credential-path-p solution))
           (not (dojo-org-credential-path-p tests))
           ;; Go otherwise exits successfully with no tests.
           (or (not (equal recipe "go-test")) (string-suffix-p "_test.go" tests))
           (if extensions
               (and (member (file-name-extension solution) extensions)
                    (member (file-name-extension tests) extensions)
                    (not (equal (file-name-extension tests) "h")))
             (seq-every-p (lambda (file)
                            (not (or (find-file-name-handler file 'insert-file-contents)
                                     (find-file-name-handler file 'write-region))))
                          (list solution tests)))))))

(defun dojo-workspace--project-env-alist (project-root)
  "Extract approved PATH and toolchain variables from PROJECT-ROOT if available.
Looks at an existing buffer visiting PROJECT-ROOT (which may have `envrc'
active) without invoking arbitrary project scripts."
  (let ((env-list (if (eq project-root :standalone)
                      (default-value 'process-environment)
                    process-environment)))
    ;; If a live buffer belongs to project-root and has a buffer-local
    ;; process-environment (e.g. from envrc), prefer its toolchain PATH.
    (when (stringp project-root)
      (let ((canon (file-name-as-directory (dojo-org-canonical-root project-root))))
        (catch 'found
          (dolist (buf (buffer-list))
            (with-current-buffer buf
              (when (and (local-variable-p 'process-environment)
                         default-directory
                         (not (file-remote-p default-directory))
                         (let ((dir (ignore-errors
                                      (file-name-as-directory
                                       (file-truename (expand-file-name default-directory))))))
                           (and dir (string-prefix-p canon dir))))
                (setq env-list process-environment)
                (throw 'found t)))))))
    env-list))

(defun dojo-workspace--build-test-env (project-root)
  "Build a clean, credential-free alist of (VAR . VAL) for the test sandbox."
  (let* ((source-env (dojo-workspace--project-env-alist project-root))
         (exec-path (if (eq project-root :standalone) (default-value 'exec-path) exec-path))
         (path-entries nil)
         (env-alist '(("HOME" . "/tmp")
                      ("TMPDIR" . "/tmp")
                      ("LANG" . "C.UTF-8")
                      ("LC_ALL" . "C.UTF-8"))))
    ;; Collect PATH from source-env plus Emacs's exec-path (e.g. NixOS emacs-tools).
    (let ((src-path (seq-some (lambda (e)
                                (when (string-prefix-p "PATH=" e)
                                  (substring e 5)))
                              source-env)))
      (dolist (dir (append (and src-path (split-string src-path path-separator t))
                           exec-path))
        (when (and (stringp dir)
                   (file-name-absolute-p dir)
                   (not (file-remote-p dir)))
          ;; Child tools (linkers, interpreters) also need to resolve inside
          ;; Bubblewrap.  A Nix profile itself isn't mounted, its store path is.
          (let ((real (ignore-errors (file-truename dir))))
            (cl-pushnew (if (and real (string-prefix-p "/nix/store/" real)) real
                          (directory-file-name (expand-file-name dir)))
                        path-entries :test #'equal)))))
    (push (cons "PATH" (string-join (nreverse path-entries) ":")) env-alist)
    ;; Copy only allowlisted toolchain variables from source-env.
    (dolist (var dojo-workspace--allowed-toolchain-env-vars)
      (let* ((prefix (concat var "="))
             (entry (seq-find (lambda (e) (string-prefix-p prefix e)) source-env)))
        (when entry
          (push (cons var (substring entry (length prefix))) env-alist))))
    ;; The sandbox has another home, so tell rustup where its toolchains are.
    (let ((rustup (expand-file-name "~/.rustup")))
      (when (and (not (assoc "RUSTUP_HOME" env-alist)) (file-directory-p rustup))
        (push (cons "RUSTUP_HOME" rustup) env-alist)))
    ;; The tail contains shared defaults.  Leave it intact for the next run.
    (reverse env-alist)))

(defun dojo-workspace--find-tool-in-env (tool env)
  "Find TOOL on the same PATH used by the sandbox, without running it."
  (let* ((exec-path (split-string (cdr (assoc "PATH" env)) path-separator t))
         (path (executable-find tool)))
    ;; Preserve the invoked name of multi-call binaries like rustup.
    (or (and path (expand-file-name path))
        (user-error "Dojo needs `%s' on PATH. Install it or add its directory to exec-path" tool))))

(defcustom dojo-sandbox-extra-directories nil
  "More directories that tests can read, for tools that Dojo does not find.
Dojo mounts them read-only.  Never add a directory that holds private files."
  :type '(repeat directory)
  :group 'dojo)

(defconst dojo-workspace--system-directories '("/nix/store" "/usr" "/bin" "/lib" "/lib64")
  "System directories that every test can read.")

(defun dojo-workspace--tool-mount (directory)
  "Return what to mount so that the programs in DIRECTORY can run, or nil.
That is their installation, such as ~/.pyenv or ~/.nvm/versions/node/v24.
It is only DIRECTORY itself when the parent can hold other files."
  (let* ((dir (directory-file-name (expand-file-name directory)))
         (parent (directory-file-name (file-name-directory dir)))
         (has (lambda (&rest names)
                (seq-some (lambda (name) (file-exists-p (expand-file-name name parent))) names))))
    (cond
     ((or (not (file-directory-p dir))
          (seq-some (lambda (system) (file-in-directory-p dir system))
                    dojo-workspace--system-directories))
      nil)
     ;; Version managers such as pyenv and rbenv.
     ((and (equal (file-name-nondirectory dir) "shims") (funcall has "versions")) parent)
     ((and (equal (file-name-nondirectory dir) "bin")
           (funcall has "lib" "libexec" "pkg")
           (not (funcall has ".git"))
           (not (file-in-directory-p "~" parent))
           (not (file-equal-p parent "~/.local")))
      parent)
     (t dir))))

(defun dojo-workspace--tool-mounts (env argv)
  "Return the directories outside the system that ENV and ARGV need."
  (let* ((path (split-string (or (cdr (assoc "PATH" env)) "") path-separator t))
         (program (car argv))
         (real (and (file-name-absolute-p program)
                    (not (string-prefix-p "/work/" program))
                    (file-exists-p program)
                    (file-truename program)))
         (rustup (cdr (assoc "RUSTUP_HOME" env))))
    (delete-dups
     (append (delq nil (mapcar #'dojo-workspace--tool-mount
                               (append path (and real (list (file-name-directory real))))))
             (and rustup (file-directory-p rustup) (list rustup))
             (mapcar #'expand-file-name
                     (seq-filter #'file-directory-p dojo-sandbox-extra-directories))))))

(defun dojo-workspace-test-commands (lang root &optional recipe env)
  "Check the tools for LANG in ROOT and return the local RECIPE commands.
Use the default recipe if none is specified.  Checking never runs a tool."
  (let* ((recipes (dojo-workspace-language-recipes lang))
         (entry (if recipe (assoc recipe recipes) (car recipes)))
         (env (or env (dojo-workspace--build-test-env root))))
    (unless (cddr entry)
      (user-error "No Dojo command for %s with recipe %S. Check dojo-workspace-languages"
                  lang recipe))
    (cl-loop for (tool . args) in (cddr entry)
             for exe = (pcase tool
                         ('emacs (expand-file-name invocation-name invocation-directory))
                         ("/work/run" tool)
                         (_ (dojo-workspace--find-tool-in-env tool env)))
             ;; rustc uses the system linker for the test binary.
             when (equal tool "rustc") do (dojo-workspace--find-tool-in-env "cc" env)
             collect (cons exe args))))

(defun dojo-workspace-resolve-recipe (kata &optional env)
  "Expand local test commands for KATA into (LABEL . ARGV) steps.
Never reads or evaluates `:test-cmd'."
  (let* ((sol (dojo-org-validate-basename (dojo-kata-solution-file kata)))
         (test (dojo-org-validate-basename (dojo-kata-test-file kata)))
         (lang (dojo-kata-lang kata))
         (recipe (or (and (not (string-empty-p (or (dojo-kata-recipe kata) "")))
                          (dojo-kata-recipe kata))
                     (caar (dojo-workspace-language-recipes lang)))))
    (unless (dojo-workspace-valid-sources-p lang recipe sol test)
      (error "Invalid Dojo test recipe or files for %s: %S" lang recipe))
    (cl-loop for cmd in (dojo-workspace-test-commands lang (dojo-kata-project-root kata) recipe env)
             for label = (if (equal (car cmd) "/work/run") "Run"
                           (if (member "-o" cmd) "Compile" "Test"))
             collect (cons label (mapcar (lambda (arg)
                                           (pcase arg ('solution sol) ('test test) (_ arg)))
                                         cmd)))))

(defun dojo-workspace--wrap-bwrap (abs-kata-dir env-alist argv)
  "Wrap explicit ARGV in Bubblewrap isolating ABS-KATA-DIR at `/work'."
  (let ((bwrap
         (seq-some
          (lambda (dir)
            (when (and dir (file-name-absolute-p dir) (not (file-remote-p dir)))
              (let ((path (expand-file-name "bwrap" dir)))
                (when (and (file-regular-p path) (file-executable-p path))
                  (let ((real (file-truename path)))
                    (when (or (member real '("/bin/bwrap" "/usr/bin/bwrap"))
                              (string-match-p
                               (rx string-start "/nix/store/" (+ alnum)
                                   "-bubblewrap-" (+ (not "/")) "/bin/bwrap" string-end)
                               real))
                      real))))))
          (default-value 'exec-path))))
    (unless bwrap
      (error "Bubblewrap (`bwrap') not found; refusing to run unsandboxed tests"))
    (let ((args (list bwrap
                      "--unshare-all"
                      "--die-with-parent"
                      "--new-session"
                      "--ro-bind-try" "/nix/store" "/nix/store"
                      "--ro-bind-try" "/usr" "/usr"
                      "--ro-bind-try" "/bin" "/bin"
                      "--ro-bind-try" "/lib" "/lib"
                      "--ro-bind-try" "/lib64" "/lib64"
                      ;; Debian links cc, c++ and java through this directory.
                      "--ro-bind-try" "/etc/alternatives" "/etc/alternatives"
                      "--ro-bind-try" "/etc/ld.so.cache" "/etc/ld.so.cache"
                      "--tmpfs" "/tmp"
                      "--proc" "/proc"
                      "--dev" "/dev"
                      "--bind" (directory-file-name abs-kata-dir) "/work"
                      "--chdir" "/work"
                      "--clearenv")))
      (dolist (dir (dojo-workspace--tool-mounts env-alist argv))
        (setq args (append args (list "--ro-bind" dir dir))))
      (dolist (pair env-alist)
        (setq args (append args (list "--setenv" (car pair) (cdr pair)))))
      (append args (list "--") argv))))

(defun dojo-workspace--exec-step (abs-kata-dir env-alist argv)
  "Run one explicit ARGV step in ABS-KATA-DIR with timeout.
Returns plist (:exit CODE-OR-SYM :output STRING :timed-out BOOL)."
  (unless (eq dojo-sandbox-test-runner 'bwrap)
    (error "Dojo requires Bubblewrap to run tests"))
  (let* ((cmd (dojo-workspace--wrap-bwrap abs-kata-dir env-alist argv))
         (default-directory (file-name-as-directory abs-kata-dir))
         (process-environment nil)
         (out-buf (generate-new-buffer " *dojo-step*"))
         (proc nil)
         (timed-out nil)
         (exit-status nil)
         (deadline (+ (float-time) dojo-test-timeout-seconds)))
    (unwind-protect
        (progn
          (setq proc (make-process
                      :name "dojo-test-step"
                      :buffer out-buf
                      :command cmd
                      :connection-type 'pipe
                      :sentinel #'ignore
                      :noquery t))
          (while (and (process-live-p proc) (< (float-time) deadline))
            (accept-process-output proc 0.05))
          (when (process-live-p proc)
            (setq timed-out t)
            (ignore-errors (kill-process proc))
            (accept-process-output proc 0.1))
          (setq exit-status (if timed-out 'timeout (process-exit-status proc)))
          (list :exit exit-status
                :timed-out timed-out
                :output (with-current-buffer out-buf (buffer-string))))
      (when (and proc (process-live-p proc))
        (ignore-errors (delete-process proc)))
      (when (buffer-live-p out-buf)
        (kill-buffer out-buf)))))

(defvar dojo-workspace--check nil
  "The exercise check in progress, a list (PROCESS TIMER DIRECTORY), or nil.")

(defun dojo-workspace-cancel-check ()
  "Stop checking a new exercise and remove its disposable files."
  (when-let* ((check dojo-workspace--check))
    (setq dojo-workspace--check nil)
    (pcase-let ((`(,process ,timer ,directory) check))
      (when timer (cancel-timer timer))
      (when (processp process)
        (let ((buffer (process-buffer process)))
          (delete-process process)
          (when (buffer-live-p buffer) (kill-buffer buffer))))
      (delete-directory directory t))))

(defun dojo-workspace--run-in-background (files steps env callback)
  "Write FILES to a new directory and run STEPS there with ENV.
Call CALLBACK with (PASSED OUTPUT TIMED-OUT) later.
FILES is an alist of (NAME . TEXT).  Emacs stays responsive.
`dojo-workspace-cancel-check' stops the run."
  (dojo-workspace-cancel-check)
  (let* ((work (make-temp-file "dojo-check-" t))
         (check (setq dojo-workspace--check (list nil nil work)))
         (output "") timed-out)
    (letrec ((finish (lambda (passed)
                       (dojo-workspace-cancel-check)
                       (funcall callback passed output timed-out)))
             (next
              (lambda ()
                (if (null steps)
                    (funcall finish t)
                  (let* ((default-directory (file-name-as-directory work))
                         (command (dojo-workspace--wrap-bwrap work env (cdr (pop steps))))
                         (process-environment nil)
                         (buffer (generate-new-buffer " *dojo-check*"))
                         (process
                          (make-process
                           :name "dojo-check" :buffer buffer :command command
                           :connection-type 'pipe :noquery t
                           :sentinel
                           (lambda (process _event)
                             (when (and (eq check dojo-workspace--check)
                                        (eq process (car check))
                                        (not (process-live-p process)))
                               (cancel-timer (cadr check))
                               (with-current-buffer buffer
                                 (setq output (concat output (buffer-string))))
                               (kill-buffer buffer)
                               (if (equal (process-exit-status process) 0)
                                   (funcall next)
                                 (funcall finish nil)))))))
                    (setcar check process)
                    (setcar (cdr check)
                            (run-at-time dojo-check-timeout-seconds nil
                                         (lambda ()
                                           (setq timed-out t
                                                 output
                                                 (format "%s\nTimed out after %ds.\n" output
                                                         dojo-check-timeout-seconds))
                                           (when (process-live-p process)
                                             (kill-process process))))))))))
      (condition-case err
          (progn
            (pcase-dolist (`(,name . ,text) files)
              (let ((coding-system-for-write 'utf-8-unix))
                (write-region text nil (expand-file-name name work) nil 'silent)))
            (funcall next))
        ((error quit)
         (when (eq check dojo-workspace--check)
           (dojo-workspace-cancel-check))
         (signal (car err) (cdr err)))))))

(defun dojo-workspace-check-exercise (spec callback)
  "Prove that the exercise in SPEC can be solved and is not solved yet.
The tests must pass with `:reference-code' and fail with `:solution-code'.
Call CALLBACK with nil, or with a description of the problem."
  (let* ((root (plist-get spec :project-root))
         (solution (plist-get spec :solution-file))
         (test (plist-get spec :test-file))
         (env (dojo-workspace--build-test-env root))
         (steps (dojo-workspace-resolve-recipe
                 (dojo-kata-create :lang (plist-get spec :lang) :recipe (plist-get spec :recipe)
                                   :project-root root :solution-file solution :test-file test)
                 env))
         (run (lambda (code then)
                (dojo-workspace--run-in-background
                 (list (cons solution code) (cons test (plist-get spec :test-code)))
                 steps env then))))
    (funcall
     run (plist-get spec :reference-code)
     (lambda (passed output _timed-out)
       (if (not passed)
           (funcall callback
                    (format "The tests fail with the reference solution:\n%s"
                            (string-trim (truncate-string-to-width output 3000 nil nil "…"))))
         (funcall run (plist-get spec :solution-code)
                  (lambda (passed _output timed-out)
                    (funcall callback
                             (cond (passed "The starter code already passes the tests.")
                                   ;; So nobody knows whether it would pass.
                                   (timed-out "The starter code does not finish. It must fail the tests quickly."))))))))))

(defun dojo-workspace--extract-first-failure (output)
  "Extract a concise first failure message from test OUTPUT."
  (let ((lines (split-string (or output "") "\n" t))
        (found nil))
    ;; Prefer explicit compiler errors, assertion failures, or ERT/Python failures.
    (setq found
          (seq-find
           (lambda (line)
             (or (string-match-p ":[0-9]+\\(?::[0-9]+\\)?: \\(?:fatal \\)?error:" line)
                 (string-match-p "Assertion .* failed" line)
                 (string-match-p "\\`FAIL:" line)
                 (string-match-p "\\`AssertionError" line)
                 (string-match-p "FAILED" line)
                 (string-match-p "Timed out" line)))
           lines))
    (let ((text (string-trim (or found (car lines) "Test failed"))))
      (if (> (length text) 90)
          (concat (substring text 0 87) "...")
        text))))

(defun dojo-workspace--buffer-content-hash (buf)
  "Return SHA-1 hash of BUF's full (widened) text."
  (with-current-buffer buf
    (save-restriction
      (widen)
      (sha1 (buffer-substring-no-properties (point-min) (point-max))))))

(defun dojo-workspace--file-content-hash (path)
  "Return SHA-1 hash of file contents on disk at PATH, or nil if unreadable."
  (when (and (stringp path) (file-readable-p path))
    (with-temp-buffer
      (insert-file-contents path)
      (sha1 (buffer-substring-no-properties (point-min) (point-max))))))

(defun dojo-workspace--matches-pass-p (session pass)
  "Return non-nil if SESSION's live Solution and Tests match PASS."
  (let ((sol-buf (dojo-workspace-session-solution-buffer session))
        (test-buf (dojo-workspace-session-test-buffer session)))
    (and pass (buffer-live-p sol-buf)
         (buffer-live-p test-buf)
         (equal (plist-get pass :sol-hash) (dojo-workspace--buffer-content-hash sol-buf))
         (equal (plist-get pass :test-hash) (dojo-workspace--buffer-content-hash test-buf)))))

(defun dojo-workspace-pass-current-p (&optional session)
  "Return non-nil if SESSION's last passing run matches current Solution and Tests."
  (when-let* ((sess (or session dojo-workspace--current)))
    (dojo-workspace--matches-pass-p sess (dojo-workspace-session-last-pass sess))))

(defun dojo-workspace--save-kata-buffers (session)
  "Save only Dojo's Solution and Tests buffers for SESSION."
  (dolist (buf (list (dojo-workspace-session-solution-buffer session)
                     (dojo-workspace-session-test-buffer session)))
    (when (and (buffer-live-p buf) (buffer-modified-p buf))
      (with-current-buffer buf
        (let ((inhibit-message t))
          (save-buffer))))))

(defun dojo-workspace--save-submission (kata)
  "Keep the submitted Solution and Tests of KATA apart from later edits."
  (copy-file (dojo-org-solution-path kata) (dojo-org-submitted-path kata 'solution) t)
  (copy-file (dojo-org-test-path kata) (dojo-org-submitted-path kata 'test) t))

(defun dojo-workspace--restore-submission (kata)
  "Show the cleared KATA as it was submitted.
Later edits move to files whose names start with \".later-\"."
  (pcase-dolist (`(,kind . ,path) (list (cons 'solution (dojo-org-solution-path kata))
                                        (cons 'test (dojo-org-test-path kata))))
    (let ((submitted (dojo-org-submitted-path kata kind))
          (buffer (find-buffer-visiting path)))
      (when (and (file-readable-p submitted)
                 (not (equal (dojo-workspace--file-content-hash submitted)
                             (if buffer (dojo-workspace--buffer-content-hash buffer)
                               (dojo-workspace--file-content-hash path)))))
        (if (and buffer (buffer-modified-p buffer))
            (with-current-buffer buffer
              (save-restriction
                (widen)
                (write-region nil nil (dojo-org-submitted-path kata kind t) nil 'silent)))
          (copy-file path (dojo-org-submitted-path kata kind t) t))
        (copy-file submitted path t)
        (when buffer
          (with-current-buffer buffer (revert-buffer t t t)))
        (message "Dojo: This is what you submitted.  Your later edits are in %s"
                 (abbreviate-file-name (dojo-org-submitted-path kata kind t)))))))

(defun dojo-workspace-run-tests ()
  "Run the active Kata's allowlisted test recipe in a sandbox.
Displays results in `*Dojo Output*' with `compilation-mode' error navigation
and updates the Output header line.  Returns non-nil on pass, nil on fail."
  (interactive)
  (unless (dojo-workspace-active-p)
    (user-error "No active Dojo session"))
  (let* ((sess dojo-workspace--current)
         (_ (dojo-workspace--ensure-live-buffers sess))
         (kata (dojo-workspace-session-kata sess))
         (abs-dir (dojo-org-kata-abs-dir kata))
         (sol-buf (dojo-workspace-session-solution-buffer sess))
         (test-buf (dojo-workspace-session-test-buffer sess)))
    (when (dojo-workspace-session-last-pass sess)
      (setf (dojo-workspace-session-last-pass sess) nil)
      (dojo-workspace--update-headers sess))
    ;; Save only Dojo-owned Solution and Tests buffers.
    (dojo-workspace--save-kata-buffers sess)
    (let* ((sol-hash (dojo-workspace--buffer-content-hash sol-buf))
           (test-hash (dojo-workspace--buffer-content-hash test-buf))
           (env-alist (dojo-workspace--build-test-env (dojo-kata-project-root kata)))
           (steps (dojo-workspace-resolve-recipe kata env-alist))
           (start-time (float-time))
           (passed t)
           (combined-output "")
           (step-results nil))
      (let ((work (make-temp-file "dojo-run-" t)))
        (unwind-protect
            (progn
              (dolist (source (list (cons (dojo-org-solution-path kata) sol-hash)
                                    (cons (dojo-org-test-path kata) test-hash)))
                (let ((copy (expand-file-name (file-name-nondirectory (car source)) work)))
                  (copy-file (car source) copy)
                  (unless (equal (cdr source) (dojo-workspace--file-content-hash copy))
                    (user-error "Exercise differs on disk, reconcile changes before testing"))))
              (dolist (step steps)
                (when passed
                  (let* ((label (car step))
                         (argv (cdr step))
                         (res (dojo-workspace--exec-step work env-alist argv)))
                    (unless (eq sess dojo-workspace--current)
                      (user-error "Dojo session changed during test run"))
                    (push (cons label res) step-results)
                    (let ((out (plist-get res :output)))
                      (when (and out (not (string-empty-p out)))
                        (setq combined-output (concat combined-output out))))
                    (when (plist-get res :timed-out)
                      (setq combined-output
                            (concat combined-output
                                    (format "\nTimed out after %ds during %s.\n"
                                            dojo-test-timeout-seconds label))))
                    (unless (equal (plist-get res :exit) 0)
                      (setq passed nil))))))
          (delete-directory work t)))
      (dojo-workspace--ensure-live-buffers sess)
      (let* ((out-buf (dojo-workspace-session-output-buffer sess))
             (duration (- (float-time) start-time))
             (failed-code (and (not passed)
                               (plist-get (cdar step-results) :exit)))
             (first-failure (unless passed
                              (if (and (string-empty-p (string-trim combined-output))
                                       failed-code)
                                  (format "Exited with code %s" failed-code)
                                (dojo-workspace--extract-first-failure combined-output)))))
        ;; Populate Output buffer in compilation-mode.
        (with-current-buffer out-buf
          (setq-local default-directory abs-dir)
          (unless (derived-mode-p 'dojo-output-mode)
            (dojo-output-mode))
          (let ((inhibit-read-only t))
            (widen)
            (erase-buffer)
            (insert (propertize
                     (format "Recipe: %s (sandboxed)\n"
                             (or (dojo-kata-recipe kata) "default"))
                     'face 'dojo-muted-face))
            (when (and (dojo-kata-test-cmd kata)
                       (not (string-empty-p (dojo-kata-test-cmd kata))))
              (insert (propertize (format "Display: %s\n" (dojo-kata-test-cmd kata))
                                  'face 'dojo-muted-face)))
            (insert "\n")
            (dolist (entry (nreverse step-results))
              (let* ((label (car entry))
                     (res (cdr entry))
                     (out (plist-get res :output))
                     (code (plist-get res :exit)))
                (insert (propertize (format "==> %s (exit %s)\n" label code)
                                    'face (if (equal code 0) 'dojo-muted-face 'dojo-fail-face)))
                (when (and out (not (string-empty-p out)))
                  (insert out)
                  (unless (string-suffix-p "\n" out)
                    (insert "\n")))
                (when (plist-get res :timed-out)
                  (insert (propertize (format "Timed out after %ds.\n" dojo-test-timeout-seconds)
                                      'face 'dojo-fail-face)))))
            (insert "\n")
            (if passed
                (insert (propertize (format "PASS in %s\n" (dojo-workspace--format-duration duration))
                                    'face 'dojo-pass-face))
              (insert (propertize (format "FAIL in %s\n" (dojo-workspace--format-duration duration))
                                  'face 'dojo-fail-face)))
            (goto-char (point-min)))
          ;; Make M-g n and M-g p work before Output is first displayed.
          (font-lock-ensure)
          (setq next-error-last-buffer out-buf))
        ;; Update session pass state.
        (setf (dojo-workspace-session-last-run-status sess) (if passed 'pass 'fail)
              (dojo-workspace-session-last-run-duration sess) duration
              (dojo-workspace-session-last-first-failure sess) first-failure
              (dojo-workspace-session-last-pass sess)
              (when passed
                (list :sol-hash sol-hash
                      :test-hash test-hash
                      :duration duration
                      :time (current-time))))
        (dojo-workspace-show-pane 'output)
        (dojo-workspace--update-headers sess)
        (if passed
            (message "Dojo: PASS (%s). Press C-c k s to submit."
                     (dojo-workspace--format-duration duration))
          (message "Dojo: FAIL (%s) — %s"
                   (dojo-workspace--format-duration duration)
                   first-failure))
        passed))))

;;;; Reset Solution

(defun dojo-workspace-reset-solution (&optional no-confirm)
  "Restore the active Solution from `.stub-snapshot' and leave Tests intact.
After submission, start a new Kata attempt with the original stub and tests.
With NO-CONFIRM, skip the reset prompt."
  (interactive)
  (unless (dojo-workspace-active-p)
    (user-error "No active Dojo session"))
  (let ((kata (dojo-workspace-current-kata))
        (cleared (dojo-workspace-cleared-p)))
    (when (and cleared (dojo-kata-drill-p kata))
      (user-error "Drill already cleared. Press C-c k q to leave it"))
    (when (or no-confirm (not dojo-confirm-reset)
              (y-or-n-p (if cleared
                            "Keep the submitted Kata and start a fresh attempt? "
                          "Reset Solution to original stub (Tests stay unchanged)? ")))
      (unless (and (eq kata (dojo-workspace-current-kata))
                   (eq cleared (dojo-workspace-cleared-p)))
        (user-error "The active attempt changed while confirming reset"))
      (if cleared
          (dojo-workspace-open (dojo-org-retrain-kata kata))
        (dojo-workspace--restore-stub dojo-workspace--current)))))

(defun dojo-workspace--restore-stub (sess)
  "Replace the active Solution in SESS with its original stub."
  (let* ((kata (dojo-workspace-session-kata sess))
         (_ (dojo-workspace--ensure-live-buffers sess))
         (stub-path (dojo-org-stub-snapshot-path kata))
         (sol-buf (dojo-workspace-session-solution-buffer sess)))
    (unless (file-readable-p stub-path)
      (user-error "Original stub snapshot not found: %s" stub-path))
    (let ((stub-text (dojo-org-read-file stub-path)))
      (with-current-buffer sol-buf
        (barf-if-buffer-read-only)
        (save-restriction
          (widen)
          (atomic-change-group
            (erase-buffer)
            (insert stub-text)
            (goto-char (point-min))))
        (let ((inhibit-message t)
              (require-final-newline nil))
          (save-buffer)))
      (setf (dojo-workspace-session-last-pass sess) nil)
      (dojo-workspace--update-headers sess)
      (message "Dojo: Solution reset to original stub."))))

;;;; Reading the reference solution

(defconst dojo-workspace-hints-before-solution 3
  "Number of Mentor hints before the learner can read the solution.")

(defun dojo-workspace--render-reference (session text lock)
  "Show solution TEXT in SESSION's left pane.
With LOCK, keep the editor read-only until the learner closes the text."
  (let ((buffer (generate-new-buffer "*Dojo Solution*"))
        (editor (dojo-workspace-session-solution-buffer session)))
    (with-current-buffer buffer
      (dojo-reference-mode)
      (setq header-line-format
            (concat " " (propertize (if lock "Solution to read" "Best solution") 'face 'dojo-header-active-face)
                    (propertize "  (q closes it)" 'face 'dojo-muted-face)))
      (let ((inhibit-read-only t)
            (mode (buffer-local-value 'major-mode editor)))
        (insert (or (ignore-errors
                      (with-temp-buffer
                        (insert text)
                        (delay-mode-hooks (funcall mode))
                        (font-lock-ensure)
                        (buffer-string)))
                    text)))
      (goto-char (point-min))
      (when lock
        (setq dojo-workspace--locks-editor t)
        (add-hook 'kill-buffer-hook
                  (lambda ()
                    ;; The learner may have closed and reopened the editor.
                    (let ((editor (dojo-workspace-session-solution-buffer session)))
                      (when (and (buffer-live-p editor)
                                 (not (eq 'done (dojo-kata-status (dojo-workspace-session-kata session)))))
                        (with-current-buffer editor (setq buffer-read-only nil)))))
                  nil t)))
    (when lock
      (with-current-buffer editor (setq buffer-read-only t)))
    (setf (dojo-workspace-session-reference-buffer session) buffer)
    (dojo-workspace-show-pane 'reference)
    (when (window-live-p (dojo-workspace-session-left-window session))
      (select-window (dojo-workspace-session-left-window session)))))

(defun dojo-workspace-show-solution ()
  "Read the reference solution, then write it from memory.
Available after the three Mentor hints.  This resets Solution to the
starter code, and the log records it.  The command works offline.
After you submit, it shows the best solution beside yours and changes
nothing."
  (interactive)
  (unless (dojo-workspace-active-p)
    (user-error "No active Dojo session"))
  (let* ((sess dojo-workspace--current)
         (kata (dojo-workspace-session-kata sess))
         (cleared (dojo-workspace-cleared-p))
         (hints (or (dojo-kata-hints kata) 0))
         (text (dojo-org-read-file (dojo-org-reference-path kata))))
    (dojo-workspace--ensure-live-buffers sess)
    (cond
     ((buffer-live-p (dojo-workspace-session-reference-buffer sess))
      (dojo-workspace-show-instructions))
     ((not text)
      (user-error "This Kata has no saved solution"))
     (cleared
      (dojo-workspace--render-reference sess text nil))
     ;; Without a provider there are no hints to ask for.
     ((and (fboundp 'dojo-ai-ready-p) (dojo-ai-ready-p) (not (dojo-kata-solution-seen kata))
           (< hints dojo-workspace-hints-before-solution))
      (user-error "Ask Mentor first (C-c k m). You used %d of %d hints"
                  hints dojo-workspace-hints-before-solution))
     ((y-or-n-p "Read the solution? Your code goes back to the starter code ")
      (dojo-org-update-kata kata 'solution-seen t)
      (dojo-workspace--restore-stub sess)
      (dojo-workspace--render-reference sess text t)
      (message "Dojo: Read the solution. Press q to close it, then write it from memory.")))))

;;;; Submit and record a clear

(defun dojo-workspace--tests-edited-p (kata)
  "Return non-nil if the learner changed the tests of KATA.
Space at the end of a line does not count, because editors remove it."
  (let ((clean (lambda (path)
                 (when-let* ((text (dojo-org-read-file path)))
                   (string-trim-right (replace-regexp-in-string "[ \t\r]+$" "" text)))))
        (original (dojo-org-test-snapshot-path kata)))
    (and (file-readable-p original)
         (not (equal (funcall clean original) (funcall clean (dojo-org-test-path kata)))))))

(defun dojo-workspace-submit (&optional note time)
  "Submit the active Kata if the latest passing run matches Solution and Tests.
Optionally records a one-line \"What clicked\" NOTE (press RET to skip).
TIME overrides the clear timestamp (used by tests).  Counts each attempt at
most once toward the total number of cleared Katas."
  (interactive)
  (unless (dojo-workspace-active-p)
    (user-error "No active Dojo session"))
  (let* ((sess dojo-workspace--current)
         (kata (dojo-workspace-session-kata sess)))
    (unless (dojo-workspace-pass-current-p sess)
      (user-error "Latest passing test run is missing or stale; run C-c k t first"))
    (let* ((already-done (eq (dojo-kata-status kata) 'done))
           (note-text (if (called-interactively-p 'any)
                          (read-string "What clicked (RET to skip): "
                                       (or (dojo-kata-what-clicked kata) ""))
                        (or note "")))
           (clean-note (string-trim note-text))
           (now (or time (current-time)))
           (pass (dojo-workspace-session-last-pass sess)))
      (unless (and (eq sess dojo-workspace--current)
                   (dojo-workspace-pass-current-p sess)
                   (equal (plist-get pass :sol-hash)
                          (dojo-workspace--file-content-hash (dojo-org-solution-path kata)))
                   (equal (plist-get pass :test-hash)
                          (dojo-workspace--file-content-hash (dojo-org-test-path kata))))
        (setf (dojo-workspace-session-last-pass sess) nil)
        (when (eq sess dojo-workspace--current)
          (dojo-workspace--update-headers sess))
        (user-error "Exercise changed since passing run; run C-c k t again"))
      (let* ((elapsed (dojo-workspace-flush-elapsed sess))
             (kind (if (dojo-kata-drill-p kata) 'drill 'kata))
             (previous (unless (eq kind 'drill)
                         (dojo-org-find-kata (dojo-kata-project-root kata) (dojo-kata-id kata))))
             (updated (dojo-kata-copy (or previous kata)))
             newly-counted total)
        (setf (dojo-kata-status updated) 'done
              (dojo-kata-tests-edited updated) (dojo-workspace--tests-edited-p kata)
              (dojo-kata-elapsed-sec updated) elapsed
              (dojo-kata-cleared-at updated) (or (dojo-kata-cleared-at updated)
                                                 (dojo-org-format-timestamp now))
              (dojo-kata-duration-min updated) (or (dojo-kata-duration-min updated)
                                                   (max 1 (round (/ elapsed 60.0)))))
        (unless (string-empty-p clean-note)
          (setf (dojo-kata-what-clicked updated) clean-note))
        (unless (eq kind 'drill)
          (dojo-workspace--save-submission kata)
          (dojo-org-save-kata updated))
        (condition-case err
            (setq newly-counted (dojo-org-record-clear updated now kind))
          ((error quit)
           (when previous (dojo-org-save-kata previous))
           (signal (car err) (cdr err))))
        (dojo-workspace-pause-timer sess)
        (setf (dojo-kata-status kata) 'done
              (dojo-kata-cleared-at kata) (dojo-kata-cleared-at updated)
              (dojo-kata-duration-min kata) (dojo-kata-duration-min updated)
              (dojo-kata-what-clicked kata) (dojo-kata-what-clicked updated)
              (dojo-kata-tests-edited kata) (dojo-kata-tests-edited updated)
              (dojo-kata-senior-peek kata) (dojo-kata-senior-peek updated)
              (dojo-kata-apply-pointers kata) (dojo-kata-apply-pointers updated)
              (dojo-workspace-session-submitted-pass sess) pass)
        (setq total (dojo-org-total-cleared))
        (dojo-workspace--render-instructions sess)
        (dojo-workspace--update-headers sess)
        (message "Dojo: %s (%dm) · Total cleared %d%s"
                 (if (or already-done (not newly-counted))
                     "Already cleared (updated)"
                   "Cleared!")
                 (dojo-kata-duration-min kata)
                 total
                 (if (file-readable-p (dojo-org-reference-path kata))
                     " · C-c k S shows the best solution" ""))
        (list :kata kata
              :newly-counted (and newly-counted t)
              :total total)))))

(provide 'dojo-workspace)
;;; dojo-workspace.el ends here
