;;; dojo-drill.el --- Nested concept drills, pause stack, and restoration -*- lexical-binding: t; -*-

;; Copyright (C) 2026 dojo.el contributors

;; Author: dojo.el contributors
;; Keywords: tools, education

;;; Commentary:

;; Start a concept drill with C-c k p or a Learn button in Mentor.
;; Each drill pauses the current session and keeps its buffers on a stack,
;; so drills can nest without saving or sharing the paused Solution.
;; C-c k q removes the child exercise and restores the parent session.
;; Cleared drills still count toward practice statistics.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'tab-bar)
(require 'dojo-org)
(require 'dojo-workspace)
(require 'dojo-ai)
(require 'dojo-sensei)

(declare-function dojo-capture-context "dojo")

;;;; Pause stack state

(cl-defstruct (dojo-drill-frame (:constructor dojo-drill-frame-create))
  "Saved state for a paused parent Kata or outer drill."
  session            ; paused `dojo-workspace-session'
  points             ; buffer positions before entering the drill
  timer-was-running) ; non-nil if timer should resume on return

(defvar dojo-drill--stack nil
  "Stack of paused `dojo-drill-frame' structs (top = immediate parent).")

(defvar dojo-drill--parent nil
  "The session for which the latest drill was made.")

(defun dojo-drill--forget-ready ()
  "Forget a drill that waits if the kata it belongs to closes."
  (when (and dojo-workspace--ready
             (not (plist-get dojo-workspace--ready :kata))
             dojo-drill--parent
             (eq dojo-drill--parent dojo-workspace--current))
    (dojo-workspace--forget-ready)))

(add-hook 'dojo-workspace-quit-hook #'dojo-drill--forget-ready)

(defvar dojo-drill--hooks-installed nil
  "Non-nil once workspace lifecycle hooks for concept drills are installed.")

(defun dojo-drill-active-p ()
  "Return non-nil if a concept drill is currently active on top of the stack."
  (and dojo-drill--stack
       (dojo-workspace-active-p)
       (dojo-kata-drill-p (dojo-workspace-current-kata))
       t))

(defun dojo-drill-depth ()
  "Return current drill nesting depth (0 when in a normal Kata)."
  (length dojo-drill--stack))

;;;; Disposable drill files

(defun dojo-drill--drills-root ()
  "Return canonical `drills/' directory under `dojo-directory'."
  (dojo-org-storage-path "drills" t))

(defun dojo-drill--generate-id (concept &optional time)
  "Generate a unique disposable drill ID for CONCEPT.
Avoids colliding with both active directories under `drills/' and previously
cleared drill `:attempt-id's in `stats.eld'."
  (let* ((date (dojo-org-format-date time))
         (slug (dojo-org-slugify concept "drill"))
         (base (format "%s-%s" date slug))
         (root (dojo-drill--drills-root))
         (cleared-ids (mapcar (lambda (e) (plist-get e :attempt-id))
                              (plist-get (dojo-org-load-stats) :clears)))
         (candidate base)
         (n 2))
    (while (or (file-exists-p (expand-file-name candidate root))
               (member (concat "drill-" candidate) cleared-ids))
      (setq candidate (format "%s-%d" base n)
            n (1+ n)))
    candidate))

(defun dojo-drill--materialize (spec concept)
  "Create disposable exercise files strictly under `dojo-directory/drills/'.
Returns a `dojo-kata' with `:drill-p t'."
  (let* ((id (dojo-drill--generate-id concept))
         (rel-dir (format "drills/%s/" (dojo-org-validate-basename id)))
         (root (dojo-org-canonical-root (plist-get spec :project-root)))
         (sol-file (dojo-org-validate-basename (plist-get spec :solution-file)))
         (test-file (dojo-org-validate-basename (plist-get spec :test-file)))
         (kata (dojo-kata-create
                :id id
                :attempt-id (concat "drill-" id)
                :status 'active
                :title (plist-get spec :title)
                :project-root root
                :project-name (dojo-org-project-name root)
                :lang (plist-get spec :lang)
                :origin-file (unless (eq root :standalone)
                               (plist-get spec :origin-file))
                :prompt (format "Drill: %s" concept)
                :dir rel-dir
                :solution-file sol-file
                :test-file test-file
                :recipe (plist-get spec :recipe)
                :test-cmd (plist-get spec :test-cmd)
                :started-at (dojo-org-format-timestamp)
                :elapsed-sec 0
                :instructions (plist-get spec :instructions)
                :drill-p t)))
    (when (dojo-org-path-inside-p (dojo-org-root-dir) root)
      (error "Dojo storage must be outside the learner project"))
    (let ((abs-dir (dojo-org-kata-abs-dir kata))
          complete)
      (make-directory (dojo-drill--drills-root) t)
      (make-directory abs-dir)
      (unwind-protect
          (progn
            (dolist (file (dojo-org-exercise-files kata spec))
              (dojo-org--write-file-atomic (car file) (cdr file)))
            (setq complete kata))
        (unless complete
          (dojo-drill--cleanup-disposable-dir kata))))))

(defun dojo-drill--cleanup-disposable-dir (kata)
  "Remove KATA's drill sources and snapshots.  Preserve any other files."
  (when-let* (((dojo-kata-p kata))
              ((dojo-kata-drill-p kata))
              (dir (ignore-errors (dojo-org-kata-abs-dir kata)))
              ((file-directory-p dir)))
    (dolist (resolve '(dojo-org-solution-path dojo-org-test-path
                       dojo-org-stub-snapshot-path dojo-org-test-snapshot-path
                       dojo-org-reference-path))
      (when-let* ((file (ignore-errors (funcall resolve kata))))
        (when-let* ((buf (get-file-buffer file))
                    ((equal (buffer-file-name buf) file)))
          (with-current-buffer buf
            (set-buffer-modified-p nil))
          (kill-buffer buf))
        (ignore-errors (delete-file (dojo-org-storage-path file)))))
    (ignore-errors (delete-directory (dojo-org-storage-path dir t)))))

(defun dojo-drill--dispose (session)
  "Release SESSION's drill panes and disposable files."
  (dojo-workspace--stop-tick-timer session)
  (dojo-workspace--release-buffers session)
  (let ((dojo-directory (dojo-workspace-session-storage-root session)))
    (dojo-drill--cleanup-disposable-dir (dojo-workspace-session-kata session))))

;;;; Entering and unwinding drills

(defun dojo-drill--enter-drill (drill-kata &optional caller-origin)
  "Pause current workspace session onto `dojo-drill--stack' and open DRILL-KATA."
  (dojo-drill--install-quit-advice)
  (let* ((parent-sess dojo-workspace--current)
         (was-running (and parent-sess
                           (not (dojo-workspace-session-timer-paused-p parent-sess))
                           (dojo-workspace-session-timer-started-at parent-sess)
                           t))
         (frame (when parent-sess
                  (dojo-drill-frame-create
                   :session parent-sess
                   :points
                   (cl-loop for buf in (list (dojo-workspace-session-solution-buffer parent-sess)
                                            (dojo-workspace-session-test-buffer parent-sess)
                                            (dojo-workspace-session-instructions-buffer parent-sess)
                                            (dojo-workspace-session-output-buffer parent-sess)
                                            (dojo-workspace-session-mentor-buffer parent-sess))
                            when (buffer-live-p buf)
                            collect (cons buf (with-current-buffer buf (point))))
                   :timer-was-running was-running)))
         opened)
    (unwind-protect
        (progn
          (when parent-sess
            (dojo-workspace-pause-timer parent-sess))
          (dojo-workspace-open drill-kata caller-origin)
          (when frame
            (push frame dojo-drill--stack))
          (setq opened t))
      (unless opened
        (setq dojo-workspace--current parent-sess)
        (when was-running
          (dojo-workspace-resume-timer parent-sess))
        (dojo-drill--cleanup-disposable-dir drill-kata)))
    (message "Dojo: Drill \"%s\" started (depth %d). Press C-c k q to return."
             (dojo-kata-title drill-kata)
             (dojo-drill-depth))
    drill-kata))

;;;###autoload
(defun dojo-drill-return ()
  "Leave the current concept drill, delete only its files, and restore parent."
  (interactive)
  (unless (dojo-drill-active-p)
    (user-error "Not currently inside a concept drill"))
  (let* ((drill-sess dojo-workspace--current)
         (frame (car dojo-drill--stack))
         (parent-sess (dojo-drill-frame-session frame)))
    (when-let* ((idx (dojo-workspace--find-dojo-tab-index)))
      (tab-bar-select-tab (1+ idx)))
    (dojo-ai-cancel)
    (dojo-drill--dispose drill-sess)
    (pop dojo-drill--stack)
    (setq dojo-workspace--current parent-sess)
    (when parent-sess
      (when (dojo-drill-frame-timer-was-running frame)
        (dojo-workspace-resume-timer parent-sess))
      (dojo-workspace--build-layout parent-sess)
      (dolist (saved (dojo-drill-frame-points frame))
        (when (buffer-live-p (car saved))
          (with-current-buffer (car saved)
            (goto-char (cdr saved))
            (when-let* ((win (get-buffer-window (current-buffer))))
              (set-window-point win (point))))))
      (dojo-workspace--update-headers parent-sess)
      (message "Dojo: Returned to \"%s\" (unsaved work and timer restored)."
               (dojo-kata-title (dojo-workspace-session-kata parent-sess))))
    parent-sess))

(defun dojo-drill--cleanup-all-drills (&optional replacement)
  "Retire all drills, preserving any editors reused by REPLACEMENT."
  (when (and dojo-workspace--current (dojo-kata-drill-p (dojo-workspace-current-kata)))
    (dojo-drill--dispose dojo-workspace--current))
  (while dojo-drill--stack
    (let* ((frame (pop dojo-drill--stack))
           (session (dojo-drill-frame-session frame)))
      (if (dojo-kata-drill-p (dojo-workspace-session-kata session))
          (dojo-drill--dispose session)
        (dojo-workspace--release-buffers session replacement)
        (dojo-workspace--save-time-on-close session)))))

(defun dojo-drill--quit-override ()
  "Intercept `dojo-workspace-quit' to unwind active drill to its parent.
Returns non-nil when handled so the Dojo tab stays open."
  (when (dojo-drill-active-p)
    (dojo-drill-return)
    t))

(defun dojo-drill--install-quit-advice ()
  "Install workspace lifecycle hooks for concept drills."
  (unless dojo-drill--hooks-installed
    (add-hook 'dojo-workspace-quit-override-functions #'dojo-drill--quit-override)
    (add-hook 'dojo-workspace-replace-hook #'dojo-drill--cleanup-all-drills)
    (add-hook 'dojo-workspace-quit-hook #'dojo-drill--cleanup-all-drills)
    (setq dojo-drill--hooks-installed t)))

;;;; Starting a drill

(defun dojo-drill--default-concept ()
  "Suggest a concept name from active region or symbol at point."
  (let* ((file (buffer-file-name (or (buffer-base-buffer) (current-buffer))))
         (real (and file (not (file-remote-p file)) (file-truename file))))
    (cond
     ((and file (or (not real)
                    (not (eql (file-attribute-link-number (file-attributes real)) 1))
                    (dojo-org-credential-path-p file)
                    (dojo-org-credential-path-p real)))
      "")
     ((use-region-p)
      (string-trim (buffer-substring-no-properties (region-beginning) (region-end))))
     ((thing-at-point 'symbol t))
     (t ""))))

;;;###autoload
(defun dojo-drill-start (&optional concept on-complete)
  "Pause the current Kata (if any) and open a 5-10 minute drill on CONCEPT.
Connected to both `C-c k p' and clickable `[Learn <concept> first]' Mentor
buttons.  If generation fails or is canceled, no files are created and the
parent Kata stays untouched."
  (interactive)
  (let* ((topic (or concept
                    (read-string (if (dojo-workspace-current-kata)
                                     "Concept to drill: "
                                   "Concept and programming language to drill: ")
                                 (dojo-drill--default-concept))))
         (clean-topic (string-trim topic)))
    (when (string-empty-p clean-topic)
      (user-error "Concept cannot be empty"))
    (let* ((parent-session dojo-workspace--current)
           (parent-kata (dojo-workspace-current-kata))
           (caller-origin (dojo-workspace-capture-origin))
           (ctx (unless parent-kata (dojo-capture-context)))
           (root (or (and parent-kata (dojo-kata-project-root parent-kata))
                     (plist-get ctx :project-root)))
           (origin-file (unless (eq root :standalone)
                          (or (and parent-kata (dojo-kata-origin-file parent-kata))
                              (plist-get ctx :origin-file)))))
      (dojo-sensei-request-drill
       :concept clean-topic
       :lang (and parent-kata (dojo-kata-lang parent-kata))
       :project-root root
       :origin-file origin-file
       :on-complete
       (lambda (res)
         (when (eq parent-session dojo-workspace--current)
           (if (not (plist-get res :ok))
               (message "Dojo: Drill not started (%s)." (plist-get res :error))
             (setq dojo-drill--parent parent-session)
             (dojo-workspace-when-ready
              caller-origin (format "Drill \"%s\"" (plist-get (plist-get res :spec) :title)) nil
              (lambda ()
                (unless (eq parent-session dojo-workspace--current)
                  (user-error "The Kata for this drill is closed"))
                (let ((kata (dojo-drill--materialize (plist-get res :spec) clean-topic)))
                  (dojo-drill--enter-drill kata caller-origin)
                  (setq res (list :ok t :kata kata))))))
           (when (functionp on-complete)
             (funcall on-complete res))))))))

(provide 'dojo-drill)
;;; dojo-drill.el ends here
