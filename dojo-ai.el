;;; dojo-ai.el --- Ask the AI and show its progress -*- lexical-binding: t; -*-

;; Copyright (C) 2026 dojo.el contributors

;;; Commentary:

;; Clankers talks to the AI, keeps the accounts and lets the learner choose.
;; This file shows a request in Mentor and offers a way on if it fails.  Dojo
;; asks one question at a time, and each one brings all that the AI needs.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'clankers)
(require 'dojo-activity)
(require 'dojo-workspace)

(defvar dojo-ai--request nil
  "The latest request, or nil.")

(defun dojo-ai-settings ()
  "Choose the AI, account, model, effort and speed for Dojo."
  (interactive)
  (clankers-menu 'dojo))

(defun dojo-ai-ready-p ()
  "Return non-nil if an AI can answer."
  (clankers-ready-p 'dojo))

(defun dojo-ai-describe ()
  "Return the AI in use, for display."
  (clankers-describe 'dojo))

(defun dojo-ai--mentor-buffer (&optional background quiet)
  "Show and return Mentor.  With BACKGROUND, keep the caller's window selected.
With QUIET, do not show Mentor to a learner who works somewhere else."
  (if-let* ((session dojo-workspace--current))
      (progn
        (if (and quiet
                 (not (equal (dojo-workspace--find-dojo-tab-index) (tab-bar--current-tab-index))))
            (dojo-workspace--ensure-live-buffers session)
          (condition-case err
              (dojo-workspace-show-pane 'mentor)
            (user-error (message "%s" (error-message-string err)))))
        (dojo-workspace-session-mentor-buffer session))
    (let ((buf (or (dojo-workspace--display-buffer 'dojo-mentor-mode)
                   (generate-new-buffer dojo-workspace-mentor-buffer-name))))
      (with-current-buffer buf
        (unless (derived-mode-p 'dojo-mentor-mode)
          (dojo-mentor-mode))
        (setq-local header-line-format
                    (concat " " (propertize "3 Mentor" 'face 'dojo-header-active-face)
                            "  │  " (dojo-ai-describe))))
      (cond (quiet)
            (background (display-buffer buf))
            (t (pop-to-buffer buf)))
      buf)))

(defun dojo-ai--show-problem (problem continue)
  "Show PROBLEM in Mentor.  CONTINUE is what the button [Continue] calls."
  (let ((origin dojo-workspace--current) (buf (dojo-ai--mentor-buffer)))
    (with-current-buffer buf
      (save-restriction
        (widen)
        (let ((inhibit-read-only t))
          (goto-char (point-max))
          (unless (bolp) (insert "\n"))
          (insert "\n" (propertize "No answer from the AI\n" 'face 'dojo-fail-face) problem "\n")
          (when origin
            (insert (propertize "You can still test (C-c k t) and submit (C-c k s) your kata.\n"
                                'face 'dojo-muted-face)))
          (insert-text-button
           "[Continue]"
           'action (lambda (_)
                     (unless (eq origin dojo-workspace--current)
                       (user-error "This question belongs to another kata"))
                     (funcall continue))
           'follow-link t 'help-echo "Try again, sign in or ask another AI")
          (insert "  ")
          (insert-text-button "[AI settings]" 'action (lambda (_) (dojo-ai-settings)) 'follow-link t)
          (insert "\n"))))))

(defun dojo-ai-cancel ()
  "Stop the request in progress.  None of its functions run afterwards."
  (interactive)
  (dojo-workspace-cancel-check)
  (when-let* ((request dojo-ai--request))
    (setq dojo-ai--request nil)
    (when (clankers-active-p request)
      (dojo-activity-stop dojo-activity--current t)
      (clankers-cancel request))))

(add-hook 'dojo-workspace-quit-hook #'dojo-ai-cancel)
(add-hook 'dojo-workspace-before-open-hook (lambda (_kata) (dojo-ai-cancel)))

(defun dojo-ai--show-answering (request)
  "Show in Mentor which AI answers REQUEST, until the learner chooses another."
  (when-let* ((session dojo-workspace--current))
    (setf (dojo-workspace-session-mentor-header-info session)
          (cons (dojo-ai-describe) (clankers-describe-request request)))
    (dojo-workspace--update-headers session)))

(cl-defun dojo-ai-ask (&rest args &key prompt activity input preview quiet after
                             on-chunk on-done on-error)
  "Send PROMPT to the AI that the learner chose.
ACTIVITY labels live progress in Mentor.  INPUT is the learner's own text,
never the full prompt or project context.  PREVIEW is the expected reply type,
one of `exercise', `audit', `pointers' or nil.  With QUIET, do not take the
learner to Mentor.

With AFTER, an answered request, the same AI answers.

ON-CHUNK receives each new piece of text.  ON-DONE receives the whole answer
and the request, and ON-ERROR a message.  If the learner continues after an
error, they run again for the new answer."
  (dojo-ai-cancel)
  (let ((origin dojo-workspace--current) progress partial)
    (cl-labels
        ((start (text)
           (setq partial nil
                 progress (when activity (dojo-activity-start activity text preview quiet)))
           (dojo-activity-update progress "Request sent"))
         (fail (problem continue)
           (dojo-activity-stop progress)
           (when partial (funcall on-chunk " … (incomplete)\n"))
           (dojo-ai--show-problem problem continue)
           (when on-error (funcall on-error problem))))
      (start input)
      (condition-case err
          (progn
            (setq dojo-ai--request
                  (clankers-ask prompt
                    :app 'dojo
                    :system ""
                    ;; Closing Mentor stops the request, because nobody would see the answer.
                    :buffer (dojo-activity-buffer progress)
                    :provider (and after (clankers-request-provider after))
                    :model (and after (clankers-request-model after))
                    :effort (and after (clankers-request-effort after))
                    :tier (and after (or (clankers-request-tier after) 'normal))
                    :on-text (lambda (text)
                               (dojo-activity-receive progress text)
                               (when on-chunk
                                 (setq partial t)
                                 (funcall on-chunk text)))
                    :on-thinking (lambda () (dojo-activity-update progress "Thinking"))
                    :on-done (lambda (text request)
                               (dojo-activity-stop progress)
                               (when on-done (funcall on-done text request)))
                    :on-error (lambda (problem request)
                                (fail problem
                                      (lambda ()
                                        (clankers-recover
                                         request
                                         (lambda ()
                                           ;; A sign-in can end after the kata was closed.
                                           (unless (eq origin dojo-workspace--current)
                                             (user-error "This question belongs to another kata"))
                                           (dojo-ai-cancel)
                                           (setq dojo-ai--request request)
                                           (dojo-ai--show-answering request)
                                           (start nil))))))))
            (dojo-ai--show-answering dojo-ai--request))
        (quit (dojo-activity-stop progress t)
              (signal (car err) (cdr err)))
        (user-error
         (fail (error-message-string err)
               (lambda () (apply #'dojo-ai-ask (plist-put (copy-sequence args) :input nil)))))))))

(provide 'dojo-ai)
;;; dojo-ai.el ends here
