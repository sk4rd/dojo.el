;;; dojo-dashboard.el --- Kata logs and Apply Pointers side view -*- lexical-binding: t; -*-

;; Copyright (C) 2026 dojo.el contributors

;; Author: dojo.el contributors
;; Keywords: tools, education

;;; Commentary:

;; One log shows the Katas from every project and from practice outside
;; a project.  Use TAB for notes and feedback, RET to resume or retrain,
;; n for a new Kata and e for the Org file.
;; C-c k w toggles Apply Pointers beside the project buffer.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'text-property-search)
(require 'dojo-org)
(require 'dojo-workspace)

(declare-function dojo-menu "dojo")
(declare-function dojo-new-kata "dojo")
(declare-function dojo-project-root "dojo")

(defconst dojo-dashboard-buffer-name "*Dojo Log*"
  "Buffer name for the Kata log.")

(defconst dojo-pointers-buffer-name "*Dojo Pointers*"
  "Buffer name for the Apply Pointers side view.")

(defvar-local dojo-dashboard--project-root nil
  "Project root or `:standalone' where the learner opened the log.
New Katas from the log belong to it.")

(defvar-local dojo-dashboard--expanded nil
  "Hash table of Kata keys currently expanded in this log.")

(defvar-local dojo-dashboard--origin nil
  "Origin context plist captured when the Kata log was opened.")

;;;; Kata log mode

(defvar-keymap dojo-dashboard-mode-map
  :parent special-mode-map
  :doc "Keymap for `dojo-dashboard-mode'."
  "RET" #'dojo-dashboard-activate
  "o" #'dojo-dashboard-reopen
  "TAB" #'dojo-dashboard-toggle-details
  "<tab>" #'dojo-dashboard-toggle-details
  "n" #'dojo-dashboard-new-kata
  "w" #'dojo-dashboard-toggle-pointers
  "e" #'dojo-dashboard-open-org
  "g" #'dojo-dashboard-refresh
  "M-n" #'dojo-dashboard-next-entry
  "M-p" #'dojo-dashboard-prev-entry
  "?" #'dojo-menu
  "q" #'quit-window)

(define-derived-mode dojo-dashboard-mode special-mode "Dojo-Log"
  "Read-only log of every Dojo Kata."
  (setq-local truncate-lines t
              dojo-dashboard--expanded (make-hash-table :test 'equal)))

;;;; Formatting helpers

(defun dojo-dashboard--kata-date (kata)
  "Return `YYYY-MM-DD' date string for KATA."
  (let ((ts (or (dojo-kata-cleared-at kata) (dojo-kata-started-at kata) "")))
    (if (>= (length ts) 10)
        (substring ts 0 10)
      "----------")))

(defun dojo-dashboard--key (kata)
  "Identify KATA across logs.  Two projects can use the same Kata ID."
  (cons (dojo-kata-project-root kata) (dojo-kata-id kata)))

(defun dojo-dashboard--project-label (kata)
  "Return the project name of KATA, or nil for practice outside a project."
  (and (stringp (dojo-kata-project-root kata))
       (dojo-kata-project-name kata)))

(defun dojo-dashboard--live-session (kata)
  "Return the current session when it belongs to KATA in this log."
  (when-let* ((current (dojo-workspace-current-kata)))
    (and (not (dojo-kata-drill-p current))
         (equal (dojo-kata-project-root current) (dojo-kata-project-root kata))
         (equal (dojo-kata-id current) (dojo-kata-id kata))
         (equal (dojo-workspace-session-storage-root dojo-workspace--current)
                (dojo-org-root-dir))
         dojo-workspace--current)))

(declare-function dojo-drill-return "dojo-drill" ())

(defun dojo-dashboard--paused-session (kata)
  "Return the session of KATA if it waits for a drill to end."
  (seq-some (lambda (session)
              (let ((dojo-workspace--current session)) (dojo-dashboard--live-session kata)))
            (dojo-workspace-paused-sessions)))

(defun dojo-dashboard--elapsed-label (kata)
  "Format elapsed or clear duration string for KATA."
  (if (eq (dojo-kata-status kata) 'done)
      (let ((mins (or (dojo-kata-duration-min kata)
                      (max 1 (round (/ (or (dojo-kata-elapsed-sec kata) 0) 60.0))))))
        (format "%dm" mins))
    (let* ((active-sess (or (dojo-dashboard--live-session kata) (dojo-dashboard--paused-session kata)))
           (secs (if active-sess
                     (dojo-workspace-elapsed-seconds active-sess)
                   (or (dojo-kata-elapsed-sec kata) 0)))
           (mins (floor (/ secs 60))))
      (format "%dm elapsed" mins))))

(defun dojo-dashboard--pad-right (left right width)
  "Join LEFT and RIGHT aligned within WIDTH columns."
  (let ((gap (max 2 (- width (string-width left) (string-width right)))))
    (concat left (make-string gap ?\s) right)))

(defun dojo-dashboard--pointers (kata)
  "Return KATA's Apply Pointers only for project exercises."
  (unless (eq (dojo-kata-project-root kata) :standalone)
    (dojo-kata-apply-pointers kata)))

(defun dojo-dashboard--insert-entry (kata width)
  "Insert formatted entry for KATA into the dashboard buffer using WIDTH."
  (let* ((key (dojo-dashboard--key kata))
         (expanded (gethash key dojo-dashboard--expanded))
         (start (point))
         (active-p (eq (dojo-kata-status kata) 'active)))
    (if active-p
        (let* ((left (concat "  "
                             (propertize "▶" 'face 'dojo-pass-face)
                             " "
                             (propertize (dojo-kata-title kata) 'face 'bold)))
               (right (propertize (dojo-dashboard--elapsed-label kata) 'face 'dojo-muted-face)))
          (insert (dojo-dashboard--pad-right left right width) "\n")
          (when (or (dojo-dashboard--project-label kata) (dojo-kata-prompt kata))
            (let ((sub (string-join
                        (delq nil
                              (list (dojo-dashboard--project-label kata)
                                    (dojo-kata-origin-file kata)
                                    (when (and (dojo-kata-prompt kata)
                                               (not (string-empty-p (dojo-kata-prompt kata))))
                                      (format "\"%s\"" (dojo-kata-prompt kata)))))
                        " · ")))
              (insert "    " (propertize sub 'face 'dojo-muted-face) "\n"))))
      (let* ((glyph (if expanded "▾" "▸"))
             (left (concat "  "
                           (propertize glyph 'face 'dojo-muted-face)
                           " "
                           (propertize (dojo-dashboard--kata-date kata) 'face 'dojo-muted-face)
                           "  "
                           (dojo-kata-title kata)))
             (right (propertize
                     (string-join (delq nil (list (dojo-dashboard--project-label kata)
                                                  (when (dojo-kata-solution-seen kata) "solution seen")
                                                  (when (dojo-kata-tests-edited kata) "tests edited")
                                                  (dojo-dashboard--elapsed-label kata)))
                                  " · ")
                     'face 'dojo-muted-face)))
        (insert (dojo-dashboard--pad-right left right width) "\n")))
    ;; Expanded details panel (TAB).
    (when expanded
      (when (dojo-kata-retrain-of kata)
        (insert "      "
                (propertize (format "Retrain of: %s" (dojo-kata-retrain-of kata))
                            'face 'dojo-muted-face)
                "\n"))
      (when (and (dojo-kata-what-clicked kata)
                 (not (string-empty-p (dojo-kata-what-clicked kata))))
        (insert "      " (propertize "What clicked: " 'face 'bold)
                (dojo-kata-what-clicked kata) "\n"))
      (when (and (dojo-kata-senior-peek kata)
                 (not (string-empty-p (dojo-kata-senior-peek kata))))
        (insert "      " (propertize "Senior Peek:\n" 'face 'bold))
        (dolist (line (split-string (dojo-kata-senior-peek kata) "\n"))
          (insert "        " line "\n")))
      (when-let* ((pointers (dojo-dashboard--pointers kata)))
        (insert "      " (propertize "Apply Pointers:\n" 'face 'bold))
        (dolist (ptr pointers)
          (insert "        - " ptr "\n")))
      (when (and (dojo-kata-instructions kata)
                 (not (string-empty-p (dojo-kata-instructions kata))))
        (insert "      " (propertize "Instructions:\n" 'face 'dojo-muted-face))
        (dolist (line (split-string (dojo-kata-instructions kata) "\n"))
          (insert "        " (propertize line 'face 'dojo-muted-face) "\n"))))
    (put-text-property start (point) 'dojo-kata-key key)
    (put-text-property start (point) 'dojo-kata-heading-start start)))

(defun dojo-dashboard--newest-first (katas)
  "Sort KATAS by their latest date, newest first."
  (let ((date (lambda (kata) (or (dojo-kata-cleared-at kata) (dojo-kata-started-at kata) ""))))
    (sort (copy-sequence katas)
          (lambda (a b) (string-greaterp (funcall date a) (funcall date b))))))

(defun dojo-dashboard--render ()
  "Render every Kata from every log."
  (let* ((loaded (dojo-org-load-all))
         (katas (dojo-dashboard--newest-first (car loaded)))
         (active (seq-filter (lambda (k) (eq (dojo-kata-status k) 'active)) katas))
         (done (seq-filter (lambda (k) (eq (dojo-kata-status k) 'done)) katas))
         (width (max 74 (min 100 (- (or (window-width) 80) 2))))
         (prev-key (get-text-property (point) 'dojo-kata-key))
         (inhibit-read-only t))
    (widen)
    (erase-buffer)
    (insert (dojo-dashboard--pad-right
             (propertize "Dojo · Kata Log" 'face 'bold)
             (propertize (format "Total cleared %d" (dojo-org-total-cleared))
                         'face 'dojo-muted-face)
             width)
            "\n\n")
    (dolist (problem (cdr loaded))
      (insert (propertize (format "Cannot read %s\n" problem) 'face 'dojo-fail-face)))
    ;; Active Katas.
    (insert (propertize "Active Katas\n" 'face 'bold))
    (if active
        (dolist (k active)
          (dojo-dashboard--insert-entry k width))
      (insert "  " (propertize "No active kata yet." 'dojo-empty-log t) "\n"))
    (insert "\n")
    ;; Past Katas.
    (insert (propertize "Past Katas\n" 'face 'bold))
    (if done
        (dolist (k done)
          (dojo-dashboard--insert-entry k width))
      (insert "  No cleared Katas yet.\n"))
    (insert "\n")
    (insert "RET resume or retrain   o reopen as submitted   n new   TAB details\n"
            "w pointers or notes   e Org   ? menu   q quit\n")
    ;; Restore point to previously focused entry or first entry.
    (goto-char (point-min))
    (let ((target (or (and prev-key
                           (when-let* ((match (text-property-search-forward 'dojo-kata-key prev-key t)))
                             (prop-match-beginning match)))
                      (next-single-property-change (point-min) 'dojo-kata-key))))
      (when (and target (< target (point-max)))
        (goto-char target)))))

;;;; Interactive commands in the Kata log

(defun dojo-dashboard--kata-at-point ()
  "Return the `dojo-kata' at point in the log, or nil."
  (when-let* ((key (get-text-property (point) 'dojo-kata-key)))
    (dojo-org-find-kata (car key) (cdr key))))

(defun dojo-dashboard-refresh ()
  "Reload the current Kata log from disk."
  (interactive)
  (unless (derived-mode-p 'dojo-dashboard-mode)
    (user-error "Not in a Dojo Kata log"))
  (dojo-dashboard--render))

(defun dojo-dashboard-toggle-details ()
  "Expand or collapse details for the Kata entry at point."
  (interactive)
  (let ((key (get-text-property (point) 'dojo-kata-key)))
    (unless key
      (user-error "No Kata entry at point"))
    (if (gethash key dojo-dashboard--expanded)
        (remhash key dojo-dashboard--expanded)
      (puthash key t dojo-dashboard--expanded))
    (dojo-dashboard--render)))

(defun dojo-dashboard-next-entry ()
  "Move point to the next Kata entry in the log."
  (interactive)
  (let* ((cur (get-text-property (point) 'dojo-kata-key))
         (pos (point)))
    (when cur
      (while (and (< pos (point-max))
                  (equal (get-text-property pos 'dojo-kata-key) cur))
        (setq pos (or (next-single-property-change pos 'dojo-kata-key) (point-max)))))
    (let ((next (if (get-text-property pos 'dojo-kata-key)
                    pos
                  (next-single-property-change pos 'dojo-kata-key))))
      (when (and next (< next (point-max)) (get-text-property next 'dojo-kata-key))
        (goto-char next)))))

(defun dojo-dashboard-prev-entry ()
  "Move point to the previous Kata entry in the log."
  (interactive)
  (let ((cur-start (or (get-text-property (point) 'dojo-kata-heading-start) (point))))
    (when (> cur-start (point-min))
      (let ((pos (1- cur-start)))
        (while (and (> pos (point-min))
                    (not (get-text-property pos 'dojo-kata-key)))
          (setq pos (or (previous-single-property-change pos 'dojo-kata-key) (point-min)))
          (when (> pos (point-min))
            (setq pos (1- pos))))
        (when-let* ((start (get-text-property pos 'dojo-kata-heading-start)))
          (goto-char start))))))

(defun dojo-dashboard--open (kata origin)
  "Open KATA, or go to its tab when it is open already.  Return to ORIGIN."
  ;; The disk entry can be older than the live timer and last test run.
  (when-let* ((paused (dojo-dashboard--paused-session kata)))
    (while (not (eq paused dojo-workspace--current)) (dojo-drill-return)))
  (if-let* ((session (dojo-dashboard--live-session kata))
            (idx (dojo-workspace--find-dojo-tab-index)))
      (progn
        (tab-bar-select-tab (1+ idx))
        (dojo-workspace--build-layout session)
        (dojo-workspace--update-headers session)
        session)
    (dojo-workspace-open kata origin)))

(defun dojo-dashboard-reopen ()
  "Open the cleared Kata at point as it was submitted.
Senior Peek, Apply Pointers and Follow-up are available there."
  (interactive)
  (let ((kata (or (dojo-dashboard--kata-at-point)
                  (user-error "No Kata entry at point"))))
    (dojo-dashboard--open kata dojo-dashboard--origin)))

(defun dojo-dashboard-activate ()
  "Resume an active Kata or retrain a completed Kata at point."
  (interactive)
  (let ((kata (dojo-dashboard--kata-at-point))
        (origin dojo-dashboard--origin))
    (unless kata
      (user-error "No Kata entry at point"))
    (if (eq (dojo-kata-status kata) 'active)
        (dojo-dashboard--open kata origin)
      ;; Retrain creates a fresh active attempt and keeps original DONE entry.
      (let ((fresh (dojo-org-retrain-kata kata)))
        (dojo-dashboard--render)
        (dojo-workspace-open fresh origin)
        (message "Dojo: Retraining \"%s\" as a fresh attempt (history preserved)."
                 (dojo-kata-title fresh))))))

(defun dojo-dashboard-open-org ()
  "Open the Org file that holds the Kata at point."
  (interactive)
  (unless dojo-dashboard--project-root
    (user-error "Not in a Dojo Kata log"))
  (let ((file (dojo-org-project-file (or (car (get-text-property (point) 'dojo-kata-key))
                                         dojo-dashboard--project-root))))
    (if (file-exists-p file)
        (find-file file)
      (user-error "No Org file exists yet for this log"))))

(defun dojo-dashboard-new-kata ()
  "Start a new Kata from the log."
  (interactive)
  (unless dojo-dashboard--project-root
    (user-error "Not in a Dojo Kata log"))
  (call-interactively #'dojo-new-kata))

(defun dojo-dashboard-toggle-pointers ()
  "Toggle pointers or notes for the Kata at point (or latest)."
  (interactive)
  (dojo-toggle-pointers dojo-dashboard--project-root (dojo-dashboard--kata-at-point)))

;;;###autoload
(defun dojo-dashboard (&optional project-root)
  "Open the log of every Kata.
New Katas from the log belong to PROJECT-ROOT, by default the current project."
  (interactive)
  (let* ((origin (unless (derived-mode-p 'dojo-dashboard-mode)
                   (dojo-workspace-capture-origin)))
         (root (dojo-org-canonical-root (or project-root (dojo-project-root))))
         (buf (or (dojo-workspace--display-buffer 'dojo-dashboard-mode)
                  (generate-new-buffer dojo-dashboard-buffer-name))))
    (with-current-buffer buf
      (unless (derived-mode-p 'dojo-dashboard-mode)
        (dojo-dashboard-mode))
      (setq dojo-dashboard--project-root root
            default-directory
            (if (eq root :standalone)
                (let ((storage (dojo-org-root-dir)))
                  (if (file-directory-p storage) storage (expand-file-name "~/")))
              (file-name-as-directory root)))
      (when origin
        (setq dojo-dashboard--origin origin))
      (dojo-dashboard--render))
    (pop-to-buffer-same-window buf)
    buf))

;;;; Apply Pointers side view

(defvar-keymap dojo-pointers-mode-map
  :parent special-mode-map
  :doc "Keymap for `dojo-pointers-mode'."
  "q" #'quit-window)

(define-derived-mode dojo-pointers-mode special-mode "Dojo-Pointers"
  "Read-only side buffer displaying Apply Pointers or the latest Kata note."
  (visual-line-mode 1)
  (setq-local truncate-lines nil))

(defun dojo-dashboard--find-pointers-kata (project-root)
  "Find the most recent Kata in PROJECT-ROOT with Apply Pointers or a note."
  (let ((katas (dojo-dashboard--newest-first
                (cdr (dojo-org-load-project project-root)))))
    (or (seq-find #'dojo-dashboard--pointers katas)
        (seq-find (lambda (k)
                    (and (dojo-kata-what-clicked k)
                         (not (string-empty-p (dojo-kata-what-clicked k)))))
                  katas))))

;;;###autoload
(defun dojo-toggle-pointers (&optional project-root kata)
  "Toggle Apply Pointers (or the last What-clicked note) beside your buffer.
Uses PROJECT-ROOT (default current project) and optional explicit KATA."
  (interactive)
  (let* ((buf (dojo-workspace--display-buffer 'dojo-pointers-mode))
         (win (and buf (get-buffer-window buf))))
    (if (window-live-p win)
        (progn
          (delete-window win)
          nil)
      (let* ((root (dojo-org-canonical-root
                    (or project-root
                        (and kata (dojo-kata-project-root kata))
                        (dojo-project-root))))
             (standalone (eq root :standalone))
             (target (or (and kata
                              (or (dojo-dashboard--pointers kata)
                                  (and (dojo-kata-what-clicked kata)
                                       (not (string-empty-p (dojo-kata-what-clicked kata)))))
                              kata)
                         (dojo-dashboard--find-pointers-kata root))))
        (if (not target)
            (progn
              (message "Dojo: No Apply Pointers or notes saved yet%s."
                       (if standalone "" (format " for %s" (dojo-org-project-name root))))
              nil)
          (let ((pbuf (or buf (generate-new-buffer dojo-pointers-buffer-name))))
            (with-current-buffer pbuf
              (dojo-pointers-mode)
              (let ((inhibit-read-only t))
                (widen)
                (erase-buffer)
                (insert (propertize (dojo-kata-title target) 'face 'bold) "\n")
                (insert (propertize (concat (when-let* ((name (dojo-dashboard--project-label target)))
                                              (concat name " · "))
                                            (dojo-dashboard--kata-date target) "\n\n")
                                    'face 'dojo-muted-face))
                (unless (eq :standalone (dojo-kata-project-root target))
                  (if (dojo-kata-apply-pointers target)
                      (progn
                        (insert (propertize "Apply Pointers\n" 'face 'bold))
                        (dolist (ptr (dojo-kata-apply-pointers target))
                          (insert "  • " ptr "\n"))
                        (insert "\n"))
                    (insert (propertize "No Apply Pointers saved for this Kata yet.\n\n"
                                        'face 'dojo-muted-face))))
                (when (and (dojo-kata-what-clicked target)
                           (not (string-empty-p (dojo-kata-what-clicked target))))
                  (insert (propertize "What clicked\n" 'face 'bold))
                  (insert "  " (dojo-kata-what-clicked target) "\n"))
                (goto-char (point-min)))
              (setq-local header-line-format
                          (concat " "
                                  (propertize (if standalone "Dojo · Notes" "Dojo · Apply Pointers")
                                              'face 'dojo-header-active-face)
                                  (propertize "  (C-c k w or q to close)"
                                              'face 'dojo-muted-face))))
            (display-buffer-in-side-window
             pbuf
             '((side . right)
               (slot . 0)
               (window-width . 0.35)))))))))

(provide 'dojo-dashboard)
;;; dojo-dashboard.el ends here
