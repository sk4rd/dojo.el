;;; dojo-activity.el --- Live request feedback in Mentor -*- lexical-binding: t; -*-

;; Copyright (C) 2026 dojo.el contributors

;;; Commentary:

;; Dojo runs one request at a time.  The activity belongs to that
;; attempt, so a late callback cannot change the next request's display.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'text-property-search)
(require 'dojo-preview)
(require 'dojo-workspace)

(declare-function dojo-workspace-cancel-check "dojo-workspace" ())
(declare-function dojo-ai--mentor-buffer "dojo-ai" (&optional background quiet))
(declare-function dojo-ai-cancel "dojo-ai" ())

(cl-defstruct (dojo-activity (:constructor dojo-activity--create))
  region indicator log timer started stage
  preview reader fields reply-stage (received 0))

(defvar dojo-activity--current nil
  "The active Mentor request, or nil.")

(defvar-local dojo-activity--temporary nil
  "Non-nil for the preview pane opened before the trainer exists.")

(defun dojo-activity--close-preview (_kata)
  "Restore the caller's layout before opening the dedicated trainer tab."
  (when-let* ((buf (dojo-workspace--display-buffer 'dojo-mentor-mode))
              ((buffer-local-value 'dojo-activity--temporary buf)))
    (if-let* ((win (get-buffer-window buf)))
        (quit-window t win)
      (kill-buffer buf))))

(add-hook 'dojo-workspace-before-open-hook #'dojo-activity--close-preview)

(defun dojo-activity--log-status (label)
  "Temporarily replace the empty log hint with LABEL while waiting."
  (when-let* ((buf (dojo-workspace--display-buffer 'dojo-dashboard-mode))
              ((get-buffer-window buf)))
    (with-current-buffer buf
      (save-excursion
        (goto-char (point-min))
        (when-let* ((match (text-property-search-forward 'dojo-empty-log t t)))
          (let ((overlay (make-overlay (prop-match-beginning match) (prop-match-end match))))
            (overlay-put overlay 'display (concat label "…"))
            overlay))))))

(defun dojo-activity-stop (activity &optional canceled)
  "Remove ACTIVITY's temporary lines, optionally marking it CANCELED."
  (when (and activity (eq activity dojo-activity--current))
    (setq dojo-activity--current nil)
    (when-let* ((timer (dojo-activity-timer activity))) (cancel-timer timer))
    (when-let* ((log (dojo-activity-log activity))) (delete-overlay log))
    (let ((region (dojo-activity-region activity)))
      (delete-overlay (dojo-activity-indicator activity))
      (when-let* ((buf (overlay-buffer region)))
        (with-current-buffer buf
          (save-restriction
            (widen)
            (save-excursion
              (let ((inhibit-read-only t))
                (goto-char (overlay-start region))
                (delete-region (point) (overlay-end region))
                (when canceled (insert "\nRequest canceled.\n")))))))
      (delete-overlay region))))

(defun dojo-activity-buffer (activity)
  "Return the buffer that shows ACTIVITY, or nil."
  (and activity (overlay-buffer (dojo-activity-indicator activity))))

(defun dojo-activity-cancel ()
  "Stop the pending request without closing the kata."
  (interactive)
  (dojo-activity-stop dojo-activity--current t)
  (dojo-ai-cancel))

(defun dojo-activity--tick (activity)
  "Update ACTIVITY's spinner and elapsed time without moving point."
  (when (eq activity dojo-activity--current)
    (let* ((indicator (dojo-activity-indicator activity))
           (elapsed (max 0 (- (float-time) (dojo-activity-started activity))))
           (frames (if (char-displayable-p ?⠋) "⠋⠙⠹⠸⠼⠴⠦⠧⠇⠏" "|/-\\")))
      (if (not (overlay-buffer indicator))
          (dojo-activity-stop activity)
        (overlay-put indicator 'display
                     (format "%c  %s  ·  %ds%s"
                             (aref frames (mod (floor (* elapsed 5)) (length frames)))
                             (dojo-activity-stage activity) (floor elapsed)
                             (cond
                              ((> (dojo-activity-received activity) 0)
                               (format "  ·  %d chars" (dojo-activity-received activity)))
                              ((and (>= elapsed 5)
                                    (equal (dojo-activity-stage activity) "Request sent"))
                               "  ·  No updates yet")
                              (t ""))))))))

(defun dojo-activity-update (activity stage)
  "Show STAGE for the current ACTIVITY."
  (when (and activity (eq activity dojo-activity--current)
             (not (equal stage (dojo-activity-stage activity))))
    (setf (dojo-activity-stage activity) stage)
    (dojo-activity--tick activity)))

(defun dojo-activity--summary (text)
  "Turn public TEXT into a short plain line, omitting paths and code blocks."
  (when (and (stringp text) (<= (length text) 2048))
    (let ((line (string-trim
                 (replace-regexp-in-string
                  (rx (+ (or space cntrl (any "\u202a-\u202e\u2066-\u2069"))))
                  " " (substring-no-properties text)))))
      (unless (or (string-empty-p line)
                  (string-match-p
                   (rx (or "```" "{\"" "://" "Bearer " "api_key" "api-key" "password="
                           (seq (or bol space (any "`'\"("))
                                (or "/" "~/" "./" "../" (seq alpha ":\\")))))
                   line))
        (truncate-string-to-width line 96 nil nil "…")))))

(defun dojo-activity--detail (activity label text)
  "Update the temporary line named LABEL with public TEXT for ACTIVITY."
  (setf (alist-get label (dojo-activity-fields activity) nil t #'equal) text)
  (overlay-put
   (dojo-activity-indicator activity) 'before-string
   (mapconcat (lambda (key)
                (when-let* ((value (cdr (assoc key (dojo-activity-fields activity)))))
                  (concat (propertize (format "%-10s" key) 'face 'bold) value "\n")))
              '("Draft" "Goal" "Checks" "Question") "")))

(defconst dojo-activity--stages
  '((exercise ("title" . "Naming the exercise") ("goal" . "Defining the goal")
              ("instructions" . "Writing instructions") ("primer" . "Explaining the concept")
              ("reference_solution" . "Writing a hidden solution")
              ("solution_code" . "Preparing starter code") ("checks" . "Outlining test cases")
              ("test_code" . "Writing tests") ("question" . "Drafting a question"))
    (audit ("verdict" . "Assessing the assertion") ("explanation" . "Explaining the result")
           ("corrected_assertion" . "Drafting a correction"))
    (pointers ("pointers" . "Writing project tips")))
  "Status labels keyed by response type and the field being streamed.")

(defun dojo-activity--field (activity field value)
  "Track FIELD for ACTIVITY, showing selected complete public VALUEs."
  (let ((stages (cdr (assq (dojo-activity-preview activity) dojo-activity--stages))))
    (if (null value)
        (when-let* ((stage (cdr (assoc field stages))))
          (setf (dojo-activity-reply-stage activity) stage))
      (when-let* (((eq (dojo-activity-preview activity) 'exercise))
                  (label (pcase field
                           ("title" "Draft") ("goal" "Goal") ("checks" "Checks")
                           ("question" "Question")
                           ;; An agent may omit the short goal.
                           ("instructions" (unless (assoc "Goal" (dojo-activity-fields activity))
                                             "Goal"))))
                  (line (dojo-activity--summary value)))
        (dojo-activity--detail activity label line)))))

(defun dojo-activity-receive (activity text)
  "Observe streamed reply TEXT without changing the final answer."
  (when (and activity (eq activity dojo-activity--current)
             (stringp text) (not (string-empty-p text)))
    (cl-incf (dojo-activity-received activity) (length text))
    (when-let* ((reader (dojo-activity-reader activity)))
      (save-match-data
        ;; A preview failure must never interrupt the real response handler.
        (condition-case nil
            (dojo-preview-feed reader text (apply-partially #'dojo-activity--field activity))
          (error (setf (dojo-activity-reader activity) nil)))))
    (dojo-activity-update activity (or (dojo-activity-reply-stage activity) "Receiving reply"))))

(defun dojo-activity-start (label input &optional preview quiet)
  "Show LABEL and learner INPUT in Mentor.  PREVIEW selects a reply type.
With QUIET, never take the learner to Mentor."
  (dojo-activity-stop dojo-activity--current)
  ;; A new request replaces an exercise that Dojo still checks.
  (dojo-workspace-cancel-check)
  (let* ((new (not (or dojo-workspace--current
                       (dojo-workspace--display-buffer 'dojo-mentor-mode))))
         (buf (dojo-ai--mentor-buffer t quiet)))
    (with-current-buffer buf
      (when new (setq dojo-activity--temporary t))
      (save-restriction
        (widen)
        (let ((inhibit-read-only t)
              (activity (dojo-activity--create :started (float-time) :stage "Connecting"
                                               :preview preview
                                               :reader (when preview (dojo-preview-create))
                                               :log (dojo-activity--log-status label))))
          (goto-char (point-max))
          (when input
            (unless (or (bobp) (eq (char-before (1- (point))) ?\n)) (insert "\n"))
            (insert (propertize "You" 'face 'bold) "\n"
                    (substring-no-properties input) "\n"))
          (let ((start (point)))
            (insert "\n" (propertize label 'face 'bold) "\n")
            (let ((pos (point)))
              (insert "Connecting…")
              (setf (dojo-activity-indicator activity) (make-overlay pos (point)))
              (overlay-put (dojo-activity-indicator activity) 'face 'font-lock-keyword-face))
            (insert "    ")
            (insert-text-button "[Cancel]"
                                'action (lambda (_)
                                          (when (eq activity dojo-activity--current)
                                            (dojo-activity-cancel)))
                                'follow-link t 'help-echo "Cancel this request")
            (insert "\n")
            (setf (dojo-activity-region activity) (make-overlay start (point))))
          (setq dojo-activity--current activity)
          (dojo-activity--tick activity)
          (setf (dojo-activity-timer activity)
                (run-at-time 0.2 0.2 #'dojo-activity--tick activity))
          (when-let* ((win (get-buffer-window buf)))
            (set-window-point win (point)))
          (redisplay)
          activity)))))

(provide 'dojo-activity)
;;; dojo-activity.el ends here
