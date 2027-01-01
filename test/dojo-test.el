;;; dojo-test.el --- Offline ERT suite for dojo.el trainer, state, and log -*- lexical-binding: t; -*-

;; Copyright (C) 2026 dojo.el contributors

;;; Commentary:

;; Exercise the trainer, Org log and dashboard without a provider.
;; Each fixture uses temporary project and state directories.  Test runs
;; use the same Bubblewrap sandbox as interactive practice.

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'flymake)
(require 'org-element)
(require 'subr-x)
(require 'dojo)

;;;; Test harness helpers

(defconst dojo-test--solved-c-code
  (string-join
   '("#include <stddef.h>"
     "#include <string.h>"
     ""
     "typedef struct {"
     "    const char *data;"
     "    size_t len;"
     "} StringView;"
     ""
     "typedef struct {"
     "    StringView name;"
     "    StringView value;"
     "    int has_value;"
     "} Option;"
     ""
     "Option split_option(const char *arg) {"
     "    const char *body = arg;"
     "    if (body[0] == '-' && body[1] == '-') {"
     "        body += 2;"
     "    }"
     "    const char *eq = strchr(body, '=');"
     "    Option opt;"
     "    if (eq != NULL) {"
     "        opt.name.data = body;"
     "        opt.name.len = (size_t)(eq - body);"
     "        opt.value.data = eq + 1;"
     "        opt.value.len = strlen(eq + 1);"
     "        opt.has_value = 1;"
     "    } else {"
     "        opt.name.data = body;"
     "        opt.name.len = strlen(body);"
     "        opt.value.data = NULL;"
     "        opt.value.len = 0;"
     "        opt.has_value = 0;"
     "    }"
     "    return opt;"
     "}")
   "\n")
  "Working C solution for the built-in `--port=8080' sample Kata.")

(defun dojo-test--dir-snapshot (dir)
  "Return a deterministic alist of (REL-PATH . SHA1) for all files under DIR."
  (let* ((root (file-name-as-directory (file-truename dir)))
         (files (directory-files-recursively root "" nil))
         (entries nil))
    (dolist (f (sort files #'string<))
      (when (file-regular-p f)
        (push (cons (file-relative-name f root)
                    (with-temp-buffer
                      (insert-file-contents-literally f)
                      (sha1 (buffer-string))))
              entries)))
    (nreverse entries)))

(defun dojo-test--cleanup-dojo-state ()
  "Tear down any active Dojo workspace, buffers, and extra tabs between tests."
  (when dojo-workspace--current
    (ignore-errors (dojo-workspace-quit)))
  (setq dojo-workspace--current nil)
  (dolist (name (list dojo-workspace-instructions-buffer-name
                      dojo-workspace-output-buffer-name
                      dojo-workspace-mentor-buffer-name
                      dojo-dashboard-buffer-name
                      dojo-pointers-buffer-name))
    (when-let* ((b (get-buffer name)))
      (kill-buffer b)))
  (while (> (length (tab-bar-tabs)) 1)
    (ignore-errors (tab-bar-close-tab)))
  (when (bound-and-true-p tab-bar-mode)
    (tab-bar-mode -1)))

(defmacro dojo-test--with-env (bindings &rest body)
  "Run BODY with isolated temporary `dojo-directory' and project root.
BINDINGS is a list (TMP-VAR DOJO-DIR-VAR PROJ-DIR-VAR)."
  (declare (indent 1))
  (let ((tmp (nth 0 bindings))
        (ddir (nth 1 bindings))
        (pdir (nth 2 bindings)))
    `(let* ((,tmp (make-temp-file "dojo-test-" t))
            (,ddir (expand-file-name "dojo-state" ,tmp))
            (,pdir (expand-file-name "c-shenanigans" ,tmp))
            (dojo-directory ,ddir)
            (dojo-confirm-reset nil))
       (make-directory (expand-file-name ".git" ,pdir) t)
       (make-directory (expand-file-name "src" ,pdir) t)
       (with-temp-file (expand-file-name "src/main.c" ,pdir)
         (insert "int main(void) {\n    return 0;\n}\n"))
       (unwind-protect
           (progn ,@body)
         (dojo-test--cleanup-dojo-state)
         ;; Kill any file-visiting buffers pointing inside TMP.
         (let ((canon-tmp (file-name-as-directory (file-truename ,tmp))))
           (dolist (buf (buffer-list))
             (when-let* ((f (buffer-file-name buf)))
               (when (string-prefix-p canon-tmp (file-truename f))
                 (with-current-buffer buf (set-buffer-modified-p nil))
                 (kill-buffer buf)))))
         (ignore-errors (delete-directory ,tmp t))))))

(defun dojo-test--goto-entry (root id)
  "Move point in the log to the Kata with ID that belongs to ROOT."
  (goto-char (point-min))
  (should (text-property-search-forward 'dojo-kata-key (cons root id) t))
  (backward-char))

(defun dojo-test--make-time (year month day &optional hour minute)
  "Construct an Emacs time value for YEAR-MONTH-DAY HOUR:MINUTE."
  (encode-time (list 0 (or minute 0) (or hour 12) day month year nil -1 nil)))

;;;; Storage and attempt ownership

(ert-deftest dojo-storage-log-links ()
  (dojo-test--with-env (tmp ddir pdir)
    (make-directory ddir)
    (make-symbolic-link pdir (expand-file-name "projects" ddir))
    (should-error (dojo-org-project-file pdir))))

(ert-deftest dojo-storage-stats-links ()
  (dojo-test--with-env (tmp ddir pdir)
    (make-directory ddir)
    (make-symbolic-link (expand-file-name "missing" tmp) (dojo-org-stats-file))
    (should-error (dojo-org-load-stats))))

(ert-deftest dojo-storage-private-log ()
  (dojo-test--with-env (tmp ddir pdir)
    (dojo-org-create-kata (dojo-sample-kata-spec pdir))
    (should (zerop (logand #o077 (file-modes (dojo-org-project-file pdir)))))))

(ert-deftest dojo-storage-credentials ()
  (dojo-test--with-env (tmp ddir pdir)
    (let ((kata (dojo-org-create-kata (dojo-sample-kata-spec pdir))))
      (dolist (name '("auth.json" "client.key" "user.pem" "API_KEY" "credentials.json"))
        (should-error (dojo-org-resolve-exercise-file kata name))))))

(ert-deftest dojo-storage-kata-ownership ()
  (dojo-test--with-env (tmp ddir pdir)
    (let ((kata (dojo-org-create-kata (dojo-sample-kata-spec pdir))))
      (dolist (dir '("auth/codex/" "." "katas/other/attempt/" "drills/unrelated/"))
        (setf (dojo-kata-dir kata) dir)
        (should-error (dojo-org-solution-path kata))))))

(ert-deftest dojo-storage-nonregular-and-aliased-files ()
  (dojo-test--with-env (tmp ddir pdir)
    (let* ((kata (dojo-org-create-kata (dojo-sample-kata-spec pdir)))
           (dir (dojo-org-kata-abs-dir kata)))
      (make-directory (expand-file-name "dir.c" dir))
      (make-symbolic-link "solution.c" (expand-file-name "link.c" dir))
      (add-name-to-file (dojo-org-test-path kata) (expand-file-name "hard.c" dir))
      (dolist (name '("dir.c" "link.c" "hard.c"))
        (should-error (dojo-org-resolve-exercise-file kata name)))
      (setf (dojo-kata-test-file kata) (dojo-kata-solution-file kata))
      (should-error (dojo-org-test-path kata)))))

(ert-deftest dojo-storage-dangling-parent ()
  (dojo-test--with-env (tmp ddir pdir)
    (make-directory ddir)
    (make-symbolic-link (expand-file-name "missing" tmp) (expand-file-name "katas" ddir))
    (should-not (dojo-org-path-inside-p (expand-file-name "katas/missing/file" ddir) ddir))))

(ert-deftest dojo-create-cannot-replace-attempt ()
  (dojo-test--with-env (tmp ddir pdir)
    (let* ((spec (plist-put (dojo-sample-kata-spec pdir) :id "same"))
           (kata (dojo-org-create-kata spec)))
      (with-temp-file (dojo-org-solution-path kata) (insert "progress"))
      (should-error (dojo-org-create-kata spec))
      (should (equal "progress" (with-temp-buffer
                                  (insert-file-contents (dojo-org-solution-path kata))
                                  (buffer-string)))))))

(ert-deftest dojo-create-rollback-on-quit ()
  (dojo-test--with-env (tmp ddir pdir)
    (let ((spec (plist-put (dojo-sample-kata-spec pdir) :id "interrupted")))
      (cl-letf (((symbol-function 'dojo-org-save-kata)
                 (lambda (&rest _) (signal 'quit nil))))
        (condition-case nil (dojo-org-create-kata spec) (quit nil)))
      (should-not (file-exists-p (expand-file-name "katas/c-shenanigans/interrupted" ddir))))))

(ert-deftest dojo-create-outside-project ()
  (dojo-test--with-env (tmp ddir pdir)
    (let ((dojo-directory (expand-file-name "state" pdir)))
      (should-error (dojo-org-create-kata (dojo-sample-kata-spec pdir)))
      (should-not (file-exists-p dojo-directory)))))

(ert-deftest dojo-create-secondary-key-collision ()
  (dojo-test--with-env (tmp ddir pdir)
    (let* ((other (expand-file-name "nested/c-shenanigans" tmp))
           (key (concat "c-shenanigans-" (substring (sha1 other) 0 8)))
           (third (expand-file-name key tmp)))
      (dolist (root (list pdir third other))
        (make-directory root t)
        (dojo-org-create-kata (dojo-sample-kata-spec root)))
      (should-not (equal (dojo-org-project-file other) (dojo-org-project-file third)))
      (should (= 1 (length (cdr (dojo-org-load-project third)))))
      (should (= 1 (length (cdr (dojo-org-load-project other))))))))

;;;; Project context and log selection

(ert-deftest dojo-context-private-region ()
  (dojo-test--with-env (tmp ddir pdir)
    (let ((file (expand-file-name ".env.local" pdir)))
      (with-temp-file file (insert "private example"))
      (with-current-buffer (find-file-noselect file)
        (goto-char (point-min))
        (push-mark (point-max) t t)
        (let ((transient-mark-mode t))
          (should (use-region-p))
          (let ((ctx (dojo-capture-context)))
            (should-not (plist-get ctx :region))
            (should-not (plist-get ctx :origin-file))))))))

(ert-deftest dojo-context-reject-remote-early ()
  (let ((default-directory "/ssh:unreachable.invalid:/etc/") contacted)
    (cl-letf (((symbol-function 'project-current)
               (lambda (&rest _) (setq contacted t) nil))
              ((symbol-function 'file-truename)
               (lambda (path &rest _) (setq contacted t) path)))
      (should-error (dojo-capture-context) :type 'user-error)
      (should-not contacted))))

(ert-deftest dojo-context-narrowed-source ()
  (dojo-test--with-env (tmp ddir pdir)
    (with-current-buffer (find-file-noselect (expand-file-name "src/main.c" pdir))
      (goto-char (point-min))
      (forward-line)
      (narrow-to-region (point) (point-max))
      (push-mark (line-end-position) t t)
      (let* ((transient-mark-mode t)
             (ctx (dojo-capture-context)))
        (should (= (plist-get (plist-get ctx :region) :start-line) 2))))))

(ert-deftest dojo-context-from-trainer ()
  (dojo-test--with-env (tmp ddir pdir)
    (dojo-workspace-open (dojo-org-create-kata (dojo-sample-kata-spec pdir)))
    (let ((ctx (dojo-capture-context)))
      (should (equal (plist-get ctx :project-root) pdir))
      (should-not (plist-get ctx :lang))
      (should (equal (plist-get ctx :origin-file) "src/main.c")))))

(ert-deftest dojo-log-keeps-origin-and-language-out-of-new-katas ()
  "Neither the originating file nor the log supplies a language."
  (dojo-test--with-env (tmp ddir pdir)
    (let ((file (expand-file-name "src/handler.py" pdir))
          (other (expand-file-name "other" tmp))
          (transient-mark-mode t)
          captured)
      (make-directory other)
      (dojo-org-create-kata (plist-put (dojo-sample-kata-spec pdir)
                                       :meta-updates '(:lang "c")))
      (with-temp-file file (insert "def f():\n    pass\n"))
      (switch-to-buffer (find-file-noselect file))
      (push-mark (point-max) t t)
      (dojo-dashboard pdir)
      (cl-letf (((symbol-function 'dojo-new-kata)
                 (lambda () (interactive) (setq captured (dojo-capture-context)))))
        (dojo-dashboard-new-kata))
      (should (equal (plist-get captured :project-root) pdir))
      (dolist (key '(:lang :region :origin-file))
        (should-not (plist-get captured key)))
      (dojo-dashboard other)
      (should-not (plist-get (dojo-capture-context) :lang))
      (kill-buffer (get-file-buffer file))
      (dojo-dashboard pdir)
      (should-not (plist-get (dojo-capture-context) :lang))
      (dojo-dashboard :standalone)
      (should-not (plist-get (dojo-capture-context) :lang)))))

(ert-deftest dojo-log-details-preserve-selection ()
  (dojo-test--with-env (tmp ddir pdir)
    (let ((first (dojo-org-create-kata (dojo-sample-kata-spec pdir))))
      (dojo-org-create-kata (dojo-sample-kata-spec pdir))
      (dojo-dashboard pdir)
      (dojo-dashboard-next-entry)
      (should (equal (cdr (get-text-property (point) 'dojo-kata-key)) (dojo-kata-id first)))
      (dojo-dashboard-toggle-details)
      (should (equal (cdr (get-text-property (point) 'dojo-kata-key)) (dojo-kata-id first))))))

(ert-deftest dojo-log-follows-project-outside-trainer ()
  (dojo-test--with-env (tmp ddir pdir)
    (let ((other (expand-file-name "other" tmp)))
      (make-directory (expand-file-name ".git" other) t)
      (dojo-workspace-open (dojo-org-create-kata (dojo-sample-kata-spec pdir)))
      (tab-bar-select-tab 1)
      (with-temp-buffer
        (setq default-directory (file-name-as-directory other))
        (let ((buf (dojo-dashboard)))
          (should (equal (buffer-local-value 'dojo-dashboard--project-root buf) other)))))))

(ert-deftest dojo-log-latest-clear-wins ()
  (dojo-test--with-env (tmp ddir pdir)
    (let ((first (dojo-org-create-kata (dojo-sample-kata-spec pdir)))
          (second (dojo-org-create-kata (dojo-sample-kata-spec pdir))))
      (setf (dojo-kata-status second) 'done
            (dojo-kata-apply-pointers second) '("older")
            (dojo-kata-cleared-at second) "2026-04-04T10:00:00"
            (dojo-kata-status first) 'done
            (dojo-kata-apply-pointers first) '("newer")
            (dojo-kata-cleared-at first) "2026-04-05T10:00:00")
      (dojo-org-save-kata second)
      (dojo-org-save-kata first)
      (should (equal (dojo-kata-apply-pointers (dojo-dashboard--find-pointers-kata pdir))
                     '("newer"))))))

(ert-deftest dojo-new-kata-without-providers-offers-sample-before-input ()
  (dojo-test--with-env (tmp ddir pdir)
    (let ((default-directory (file-name-as-directory pdir))
          offered)
      (cl-letf (((symbol-function 'dojo-ai-ready-p) #'ignore)
                ((symbol-function 'y-or-n-p)
                 (lambda (question) (setq offered question) t))
                ((symbol-function 'read-string)
                 (lambda (&rest _) (ert-fail "Unexpected obstacle prompt"))))
        (call-interactively #'dojo-new-kata))
      (should (string-match-p "offline sample" offered))
      (should (dojo-workspace-active-p)))))

(ert-deftest dojo-log-new-kata-return ()
  (dojo-test--with-env (tmp ddir pdir)
    (let ((origin (find-file-noselect (expand-file-name "src/main.c" pdir))))
      (switch-to-buffer origin)
      (goto-char 4)
      (dojo-dashboard pdir)
      (dojo-start-sample-kata)
      (dojo-workspace-quit)
      (should (eq (current-buffer) origin))
      (should (= (point) 4)))))

(ert-deftest dojo-exit-saves-practice-time ()
  "Closing Emacs from the trainer keeps the elapsed time."
  (dojo-test--with-env (tmp ddir pdir)
    (let ((kata (dojo-org-create-kata (dojo-sample-kata-spec pdir)))
          (kill-emacs-hook nil))
      (dojo-workspace-open kata)
      (setf (dojo-kata-elapsed-sec kata) 600)
      (run-hooks 'kill-emacs-hook)
      (should (>= (dojo-kata-elapsed-sec (dojo-org-find-kata pdir (dojo-kata-id kata))) 600))
      (should-not kill-emacs-hook))))

(ert-deftest dojo-layout-with-pointers-selected ()
  "Rebuilding the trainer works with the pointers pane selected."
  (dojo-test--with-env (tmp ddir pdir)
    (let ((kata (dojo-org-create-kata (dojo-sample-kata-spec pdir))))
      (setf (dojo-kata-apply-pointers kata) '("Try it in main"))
      (dojo-org-save-kata kata)
      (dojo-workspace-open kata)
      (dojo-toggle-pointers pdir)
      (select-window (get-buffer-window dojo-pointers-buffer-name))
      (dojo-workspace--build-layout dojo-workspace--current)
      (should (= 3 (length (window-list))))
      (should (eq (window-buffer) (dojo-workspace-session-solution-buffer
                                   dojo-workspace--current))))))

;;;; Kata check, ready exercises, reading the solution and reopening

(defun dojo-test--check (spec)
  "Check SPEC and return the problem, or nil."
  (let ((answer 'waiting) (deadline (+ (float-time) 20)))
    (dojo-workspace-check-exercise spec (lambda (problem) (setq answer problem)))
    (should (eq answer 'waiting))
    (while (and (eq answer 'waiting) (< (float-time) deadline))
      (accept-process-output nil 0.05))
    (should-not dojo-workspace--check)
    answer))

(ert-deftest dojo-check-proves-both-ways ()
  "Accept the sample only as it is, and leave no files behind."
  (dojo-test--with-env (tmp ddir pdir)
    (let* ((temporary-file-directory (file-name-as-directory tmp))
           (before (dojo-test--dir-snapshot tmp))
           (spec (dojo-sample-kata-spec :standalone))
           (with (lambda (key value) (plist-put (copy-sequence spec) key value))))
      (should-not (dojo-test--check spec))
      (should (string-search "already passes"
                             (dojo-test--check
                              (funcall with :solution-code (plist-get spec :reference-code)))))
      (should (string-search "fail with the reference solution"
                             (dojo-test--check
                              (funcall with :reference-code (plist-get spec :solution-code)))))
      (let ((dojo-check-timeout-seconds 1))
        (should (string-search "Timed out after 1s"
                               (dojo-test--check
                                (funcall with :test-code "int main(void) { for (;;) ; }")))))
      (dojo-workspace-check-exercise spec (lambda (_) (ert-fail "Canceled check answered")))
      (dojo-workspace-cancel-check)
      (accept-process-output nil 0.3)
      (should (equal before (dojo-test--dir-snapshot tmp))))))

(ert-deftest dojo-ready-waits-for-the-learner ()
  "Open at once at the same place or in the log, otherwise wait."
  (dojo-test--with-env (tmp ddir pdir)
    (let* ((code (generate-new-buffer "asked-here"))
           (other (generate-new-buffer "elsewhere"))
           (dojo-workspace--ready nil)
           (global-mode-string nil)
           (opened 0)
           (open (lambda () (cl-incf opened)))
           origin)
      (unwind-protect
          (progn
            (switch-to-buffer code)
            (setq origin (dojo-workspace-capture-origin))
            (dojo-workspace-when-ready origin "A" nil open)
            (should (= opened 1))
            (dojo-dashboard :standalone)
            (dojo-workspace-when-ready origin "A" nil open)
            (should (= opened 2))
            (switch-to-buffer other)
            (dojo-workspace-when-ready origin "A" nil open)
            (should (= opened 2))
            (should (eq (window-buffer) other))
            (should dojo-workspace--ready)
            (should (member dojo-workspace--ready-indicator global-mode-string))
            (dojo-open-ready)
            (should (= opened 3))
            (should-not dojo-workspace--ready)
            (should-error (dojo-open-ready) :type 'user-error)
            ;; Opening the same Kata from the log also ends the wait.
            (let ((kata (dojo-org-create-kata (dojo-sample-kata-spec pdir)))
                  (second (dojo-org-create-kata (dojo-sample-kata-spec pdir))))
              (dojo-workspace-when-ready origin "A" kata open)
              (dojo-workspace-open second)
              (should dojo-workspace--ready)
              (dojo-workspace-open kata)
              (should-not dojo-workspace--ready)))
        (when dojo-workspace--current (dojo-workspace-quit))
        (kill-buffer code)
        (kill-buffer other)))))

(ert-deftest dojo-show-solution-then-write-from-memory ()
  "Lock the editor while the learner reads, and record it in the log."
  (dojo-test--with-env (tmp ddir pdir)
    (cl-letf* (((symbol-function 'dojo-ai-ready-p) #'always)
               (spec (dojo-sample-kata-spec pdir))
           (kata (dojo-org-create-kata spec)))
      (dojo-workspace-open kata)
      (let ((editor (dojo-workspace-session-solution-buffer dojo-workspace--current)))
        (should-error (dojo-workspace-show-solution) :type 'user-error)
        (dojo-org-update-kata kata 'hints 2)
        (dojo-workspace-quit)
        (setq kata (dojo-org-find-kata pdir (dojo-kata-id kata)))
        (should (= 2 (dojo-kata-hints kata)))
        (dojo-workspace-open kata)
        (setq editor (dojo-workspace-session-solution-buffer dojo-workspace--current))
        (should-error (dojo-workspace-show-solution) :type 'user-error)
        (dojo-org-update-kata kata 'hints 3)
        (with-current-buffer editor (insert "/* mine */"))
        (cl-letf (((symbol-function 'y-or-n-p) #'ignore))
          (dojo-workspace-show-solution))
        (should (string-search "mine" (with-current-buffer editor (buffer-string))))
        (dolist (close (list #'dojo-workspace-show-instructions #'kill-current-buffer
                             #'dojo-workspace-show-mentor))
          (cl-letf (((symbol-function 'y-or-n-p) #'always))
            (dojo-workspace-show-solution))
          (let ((reading (window-buffer)))
            (should (string-search "strchr" (with-current-buffer reading (buffer-string))))
            (with-current-buffer editor
              (should buffer-read-only)
              (should (equal (buffer-string) (plist-get spec :solution-code))))
            (funcall close)
            (should-not (buffer-live-p reading))
            (should-not (buffer-local-value 'buffer-read-only editor))))
        (should (dojo-kata-solution-seen (dojo-org-find-kata pdir (dojo-kata-id kata))))
        ;; The learner writes it again, submits and can compare afterward.
        (with-current-buffer editor
          (erase-buffer)
          (insert (plist-get spec :reference-code)))
        (should (dojo-workspace-run-tests))
        (should (plist-get (dojo-workspace-submit "") :newly-counted))
        (should (string-search "C-c k S Best solution"
                               (with-current-buffer
                                   (dojo-workspace-session-instructions-buffer dojo-workspace--current)
                                 (buffer-string))))
        (dojo-workspace-show-solution)
        (should (string-search "Best solution" (buffer-local-value 'header-line-format
                                                                   (window-buffer))))
        (should (string-search "strchr" (with-current-buffer (window-buffer) (buffer-string))))
        (should (string-search "return opt" (with-current-buffer editor (buffer-string))))
        (dojo-workspace-quit)
        (dojo-dashboard pdir)
        (should (string-search "solution seen" (buffer-string)))
        (should-not (string-search "tests edited" (buffer-string)))))))

(ert-deftest dojo-reopen-cleared-kata-as-submitted ()
  "Reopen without a fresh attempt, and mark tests that the learner changed."
  (dojo-test--with-env (tmp ddir pdir)
    (let* ((spec (dojo-sample-kata-spec pdir))
           (kata (dojo-org-create-kata spec))
           (solved (plist-get spec :reference-code)))
      (dojo-workspace-open kata)
      (with-current-buffer (dojo-workspace-session-solution-buffer dojo-workspace--current)
        (erase-buffer)
        (insert solved))
      (with-current-buffer (dojo-workspace-session-test-buffer dojo-workspace--current)
        (goto-char (point-max))
        (insert "/* my change */\n"))
      (should (dojo-workspace-run-tests))
      (should (plist-get (dojo-workspace-submit "") :newly-counted))
      (dojo-workspace-quit)
      (should (= 1 (dojo-org-total-cleared)))
      (dojo-dashboard pdir)
      (should (string-search "tests edited" (buffer-string)))
      (dojo-dashboard-reopen)
      (should (equal (dojo-kata-id (dojo-workspace-current-kata)) (dojo-kata-id kata)))
      (should (dojo-workspace-cleared-p))
      (with-current-buffer (dojo-workspace-session-solution-buffer dojo-workspace--current)
        (should buffer-read-only)
        (should (equal (string-trim-right (buffer-string)) solved)))
      (dojo-workspace-quit)
      (should (= 1 (length (car (dojo-org-load-all)))))
      (should (= 1 (dojo-org-total-cleared))))))

;;;; Practice outside a project and the shared log

(ert-deftest dojo-root-without-project ()
  "Practice from any directory, even when the home directory is a repository."
  (dojo-test--with-env (tmp ddir pdir)
    (with-temp-buffer
      (setq default-directory (file-name-as-directory tmp))
      (should (eq (dojo-project-root) :standalone))
      (make-directory (expand-file-name ".git" tmp))
      (should (eq (dojo-project-root) :standalone))
      (let ((kata (dojo-start-sample-kata)))
        (should (eq (dojo-kata-project-root kata) :standalone))))))

(ert-deftest dojo-root-without-project-sends-selection ()
  (dojo-test--with-env (tmp ddir pdir)
    (let ((transient-mark-mode t))
      (dolist (case '(("loose.c" . "int x;") (".env" . nil) (nil . "int x;")))
        (let ((file (and (car case) (expand-file-name (car case) tmp))))
          (when file (with-temp-file file (insert "int x;")))
          (with-current-buffer (if file (find-file-noselect file) (generate-new-buffer "notes"))
            (setq default-directory (file-name-as-directory tmp))
            (unless file (insert "int x;"))
            (push-mark (point-min) t t)
            (goto-char (point-max))
            (should (equal (cdr case)
                           (plist-get (plist-get (dojo-capture-context) :region) :text)))
            (unless file (kill-buffer))))))))

(ert-deftest dojo-log-shows-every-project ()
  "One log lists all Katas, and a damaged file does not hide the others."
  (dojo-test--with-env (tmp ddir pdir)
    (let* ((other (expand-file-name "other" tmp))
           (spec (lambda (root title)
                   (plist-put (plist-put (dojo-sample-kata-spec root) :id "same") :title title)))
           (first (dojo-org-create-kata (funcall spec pdir "From shenanigans"))))
      (make-directory other)
      (dojo-org-create-kata (funcall spec other "From other"))
      (dojo-org-create-kata (funcall spec :standalone "From nowhere"))
      (with-temp-file (expand-file-name "projects/broken.org" ddir) (insert "* ACTIVE No owner\n"))
      (setf (dojo-kata-status first) 'done
            (dojo-kata-what-clicked first) "Only this one")
      (dojo-org-save-kata first)
      (dojo-dashboard other)
      (dolist (text '("From shenanigans" "From other" "From nowhere" "c-shenanigans · "
                      "other · src/main.c" "Cannot read broken.org"))
        (should (string-search text (buffer-string))))
      (should-not (string-search "Standalone" (buffer-string)))
      ;; The IDs are equal, so only the project tells the entries apart.
      (goto-char (point-min))
      (search-forward "From shenanigans")
      (dojo-dashboard-toggle-details)
      (should (= 1 (how-many "Only this one" (point-min))))
      (should (equal (dojo-kata-title (dojo-dashboard--kata-at-point)) "From shenanigans"))
      (dojo-dashboard-open-org)
      (should (equal buffer-file-name (dojo-org-project-file pdir))))))

(ert-deftest dojo-standalone-log-resume-submit-and-retrain ()
  "Standalone attempts share stats but never share files with a project."
  (dojo-test--with-env (tmp ddir pdir)
    (let* ((other (expand-file-name "_standalone" tmp))
           (origin (find-file-noselect (expand-file-name "src/main.c" pdir)))
           (spec (dojo-sample-kata-spec :standalone))
           (kata (dojo-org-create-kata (plist-put spec :origin-file "src/main.c")))
           (id (dojo-kata-id kata)))
      (make-directory other)
      (let ((project-kata (dojo-org-create-kata
                           (plist-put (dojo-sample-kata-spec other) :id id))))
        (should-not (equal (dojo-org-solution-path kata)
                           (dojo-org-solution-path project-kata)))
        (dojo-org-record-clear project-kata))
      (switch-to-buffer origin)
      (goto-char 4)
      (dojo-dashboard :standalone)
      (dojo-test--goto-entry :standalone id)
      (should (eq dojo-dashboard--project-root :standalone))
      (dojo-dashboard-activate)
      (should (eq (dojo-project-root) :standalone))
      (should-not (dojo-kata-origin-file (dojo-workspace-current-kata)))
      (should-not (plist-get (dojo-capture-context) :origin-file))
      (with-current-buffer (dojo-workspace-session-solution-buffer dojo-workspace--current)
        (erase-buffer)
        (insert dojo-test--solved-c-code))
      (should (dojo-workspace-run-tests))
      (setf (dojo-kata-elapsed-sec (dojo-workspace-current-kata)) 600)
      (dojo-dashboard :standalone)
      (dojo-test--goto-entry :standalone id)
      (dojo-dashboard-activate)
      (should (>= (dojo-workspace-elapsed-seconds) 600))
      (should (dojo-workspace-pass-current-p))
      (dojo-workspace-submit "My standalone note")
      (dojo-workspace-quit)
      (should (eq (current-buffer) origin))
      (should (= (point) 4))
      (should (= (dojo-org-total-cleared) 2))
      (should-not (file-exists-p (dojo-org-project-file pdir)))
      (with-temp-buffer
        (insert-file-contents (dojo-org-project-file :standalone))
        (should-not (string-search "PROPERTY: REPO" (buffer-string)))
        (should-not (string-search "ORIGIN_FILE" (buffer-string))))
      (dojo-dashboard :standalone)
      (dojo-test--goto-entry :standalone id)
      (dojo-dashboard-toggle-details)
      (should (string-search "My standalone note" (buffer-string)))
      (dojo-dashboard-activate)
      (let ((retry (dojo-workspace-current-kata)))
        (should (eq (dojo-kata-project-root retry) :standalone))
        (should (equal (dojo-kata-retrain-of retry) id))
        (should (eq (dojo-kata-status (dojo-org-find-kata :standalone id)) 'done))))))

(ert-deftest dojo-standalone-ignores-project-toolchain ()
  (with-temp-buffer
    (setq-local exec-path (cons "/project/bin" exec-path)
                process-environment (append '("PATH=/project/bin" "CFLAGS=-DPROJECT")
                                            process-environment))
    (dojo-workspace--build-test-env nil)
    (let ((env (dojo-workspace--build-test-env :standalone)))
      (should-not (string-search "/project/bin" (cdr (assoc "PATH" env))))
      (should-not (equal "-DPROJECT" (cdr (assoc "CFLAGS" env)))))))

;;;; Clear history

(ert-deftest dojo-total-counts-attempts-once-without-drills ()
  (dojo-test--with-env (tmp ddir pdir)
    (let ((one (dojo-kata-create :id "one" :project-root pdir))
          (two (dojo-kata-create :id "one" :project-root :standalone))
          (drill (dojo-kata-create :id "drill" :project-root pdir)))
      (should (dojo-org-record-clear one))
      (should-not (dojo-org-record-clear one))
      (should (dojo-org-record-clear two))
      (should (dojo-org-record-clear drill nil 'drill))
      (let ((stats (dojo-org-load-stats)))
        (push (copy-sequence (car (last (plist-get stats :clears)))) (plist-get stats :clears))
        (dojo-org-save-stats stats))
      (should (= (dojo-org-total-cleared) 2)))))

(ert-deftest dojo-stats-invalid-records ()
  (dojo-test--with-env (tmp ddir pdir)
    (dojo-org-save-stats '(:version 1 :clears ((:date "2026-02-31") junk)))
    (should (zerop (dojo-org-total-cleared)))
    (dojo-org-save-stats '(:version 1 :clears (nil . broken)))
    (should (zerop (dojo-org-total-cleared)))))

;;;; Storage paths and Org annotations

(ert-deftest dojo-path-storage-root-replacement ()
  (dojo-test--with-env (tmp ddir pdir)
    (let ((dojo-directory (file-name-as-directory ddir)))
      (make-symbolic-link pdir ddir)
      (should-error (dojo-org-stats-file))
      (delete-file ddir)
      (with-temp-file ddir (insert "file"))
      (should-error (dojo-org-project-file pdir)))))

(ert-deftest dojo-path-storage-credential-aliases ()
  (dojo-test--with-env (tmp ddir pdir)
    (let ((kata (dojo-org-create-kata (dojo-sample-kata-spec pdir))))
      (dolist (name '("api-key.txt" "private_key" "token.json" "password" "oauth_creds.json"))
        (should-error (dojo-org-resolve-exercise-file kata name))))))

(ert-deftest dojo-path-unsafe-org-header ()
  (dojo-test--with-env (tmp ddir pdir)
    (let ((spec (plist-put (dojo-sample-kata-spec pdir) :lang "c\n* DONE inserted")))
      (should-error (dojo-org-create-kata spec))
      (should-not (file-exists-p (dojo-org-project-file pdir))))))

(ert-deftest dojo-org-keeps-learner-annotations ()
  (dojo-test--with-env (tmp ddir pdir)
    (let ((kata (dojo-org-create-kata (dojo-sample-kata-spec pdir)))
          (path (dojo-org-project-file pdir)))
      (with-temp-buffer
        (insert-file-contents path)
        (insert "#+STARTUP: overview\n")
        (search-forward ":PROPERTIES:\n")
        (insert ":MY_NOTE: a reminder\n")
        (goto-char (point-max))
        (insert "** Reading list\n- Chapter 3\n")
        (write-region nil nil path nil 'silent))
      (dojo-org-update-elapsed kata 61)
      (dojo-org-create-kata (dojo-sample-kata-spec pdir))
      (with-temp-buffer
        (insert-file-contents path)
        (should (search-forward "#+STARTUP: overview" nil t))
        (should (search-forward ":MY_NOTE: a reminder" nil t))
        (should (search-forward "** Reading list\n- Chapter 3" nil t))))))

(ert-deftest dojo-org-keeps-live-log-edits ()
  (dojo-test--with-env (tmp ddir pdir)
    (let* ((org-element-use-cache nil)
           (kata (dojo-org-create-kata (dojo-sample-kata-spec pdir)))
           (path (dojo-org-project-file pdir))
           (buf (find-file-noselect path)))
      (with-current-buffer buf
        (goto-char (point-max))
        (insert "** Editing\n"))
      (should-error (dojo-org-update-elapsed kata 61) :type 'user-error)
      (should (verify-visited-file-modtime buf)))))

(ert-deftest dojo-org-skip-lock-files ()
  (dojo-test--with-env (tmp ddir pdir)
    (let ((kata (dojo-org-create-kata (dojo-sample-kata-spec pdir))))
      (make-symbolic-link "missing" (expand-file-name ".#other.org" (dojo-org-projects-dir)))
      (should (dojo-org-find-kata pdir (dojo-kata-id kata))))))

(ert-deftest dojo-protect-personal-log-and-side-buffers ()
  (dojo-test--with-env (tmp ddir pdir)
    (let ((log (get-buffer-create dojo-dashboard-buffer-name))
          (side (get-buffer-create dojo-pointers-buffer-name))
          (kata (dojo-org-create-kata (dojo-sample-kata-spec pdir))))
      (dolist (buf (list log side))
        (with-current-buffer buf (insert "personal notes")))
      (setf (dojo-kata-what-clicked kata) "practice")
      (dojo-dashboard pdir)
      (dojo-toggle-pointers pdir kata)
      (dolist (buf (list log side))
        (should (equal "personal notes" (with-current-buffer buf (buffer-string)))))
      (should-not (dojo-toggle-pointers pdir kata))
      (dolist (buf (buffer-list))
        (when (with-current-buffer buf (derived-mode-p 'dojo-dashboard-mode 'dojo-pointers-mode))
          (kill-buffer buf))))))

(ert-deftest dojo-protect-hardlinked-region ()
  (dojo-test--with-env (tmp ddir pdir)
    (let ((source (expand-file-name "src/main.c" pdir)))
      (add-name-to-file source (expand-file-name "auth.json" pdir))
      (with-current-buffer (find-file-noselect source)
        (goto-char (point-min))
        (push-mark (point-max) t t)
        (let ((transient-mark-mode t))
          (should-not (plist-get (dojo-capture-context) :region)))))))

;;;; Kata persistence and project identity

(ert-deftest dojo-store-and-reload-c-fixture ()
  "Save and reload an active C Kata in a temporary `dojo-directory'."
  (dojo-test--with-env (tmp ddir pdir)
    (let* ((before (dojo-test--dir-snapshot pdir))
           (spec (dojo-sample-kata-spec pdir "src/main.c"))
           (created (dojo-org-create-kata spec))
           (reloaded (dojo-org-find-kata pdir (dojo-kata-id created))))
      (should reloaded)
      (should (eq (dojo-kata-status reloaded) 'active))
      (should (equal (dojo-kata-title reloaded)
                     "Split a long option into two string views"))
      (should (equal (dojo-kata-lang reloaded) "c"))
      (should-not (dojo-project-meta-lang (car (dojo-org-load-project pdir))))
      (should (equal (dojo-kata-origin-file reloaded) "src/main.c"))
      (should (equal (dojo-kata-recipe reloaded) "c-compile-run"))
      (should (not (file-name-absolute-p (dojo-kata-dir reloaded))))
      (should (string-prefix-p "katas/" (dojo-kata-dir reloaded)))
      (should (file-readable-p (dojo-org-solution-path reloaded)))
      (should (file-readable-p (dojo-org-test-path reloaded)))
      (should (file-readable-p (dojo-org-stub-snapshot-path reloaded)))
      (should (string-match-p "Split a long CLI option" (dojo-kata-instructions reloaded)))
      (should (equal (dojo-test--dir-snapshot pdir) before)))))

(ert-deftest dojo-distinguish-same-basename-projects ()
  "Two projects sharing the same basename keep distinct logs and Kata dirs."
  (dojo-test--with-env (tmp ddir pdir)
    (let ((proj-a (expand-file-name "work-a/shared-name" tmp))
          (proj-b (expand-file-name "work-b/shared-name" tmp)))
      (make-directory proj-a t)
      (make-directory proj-b t)
      (let* ((kata-a (dojo-org-create-kata
                      (plist-put (copy-sequence (dojo-sample-kata-spec proj-a))
                                 :title "Kata in project A")))
             (kata-b (dojo-org-create-kata
                      (plist-put (copy-sequence (dojo-sample-kata-spec proj-b))
                                 :title "Kata in project B"))))
        (should-not (equal (dojo-org-project-file proj-a)
                           (dojo-org-project-file proj-b)))
        (should-not (equal (dojo-org-kata-abs-dir kata-a)
                           (dojo-org-kata-abs-dir kata-b)))
        (let ((list-a (cdr (dojo-org-load-project proj-a)))
              (list-b (cdr (dojo-org-load-project proj-b))))
          (should (= (length list-a) 1))
          (should (= (length list-b) 1))
          (should (equal (dojo-kata-title (car list-a)) "Kata in project A"))
          (should (equal (dojo-kata-title (car list-b)) "Kata in project B")))))))

(ert-deftest dojo-org-escaping-and-path-guards ()
  "Org round-trip preserves leading stars and rejects path/symlink escapes."
  (dojo-test--with-env (tmp ddir pdir)
    (let* ((spec (copy-sequence (dojo-sample-kata-spec pdir)))
           (_ (plist-put spec :instructions "Line 1\n* Bullet looking like heading\n** Sub"))
           (kata (dojo-org-create-kata spec))
           (reloaded (dojo-org-find-kata pdir (dojo-kata-id kata))))
      (should (equal (dojo-kata-instructions reloaded)
                     "Line 1\n* Bullet looking like heading\n** Sub"))
      ;; Reject traversal, absolute paths, and leading-dash option injection.
      (should-error (dojo-org-validate-basename "../escape.c"))
      (should-error (dojo-org-validate-basename "/etc/passwd"))
      (should-error (dojo-org-validate-basename "-rf"))
      (should-error (dojo-org-resolve-exercise-file reloaded "../escape.c"))
      ;; Reject symlink pointing outside Kata directory.
      (let* ((outside (expand-file-name "secret.txt" tmp))
             (link (expand-file-name "sneaky.c" (dojo-org-kata-abs-dir reloaded))))
        (with-temp-file outside (insert "top-secret"))
        (make-symbolic-link outside link)
        (should-error (dojo-org-resolve-exercise-file reloaded "sneaky.c"))))))

;;;; Trainer layout and navigation

(define-minor-mode dojo-test-fake-ai-mode
  "Dummy AI completion mode for verifying Solution disables AI completion."
  :lighter " FakeAI")

(ert-deftest dojo-open-switch-panes-and-quit-to-origin ()
  "Open fixture in 3 panes, switch left pane in place, and return to origin."
  (dojo-test--with-env (tmp ddir pdir)
    (let* ((before (dojo-test--dir-snapshot pdir))
           (proj-file (expand-file-name "src/main.c" pdir))
           (proj-buf (find-file-noselect proj-file))
           (dojo-inhibit-ai-completion-modes (cons 'dojo-test-fake-ai-mode
                                                   dojo-inhibit-ai-completion-modes))
           (kata (dojo-org-create-kata (dojo-sample-kata-spec pdir "src/main.c"))))
      (switch-to-buffer proj-buf)
      (goto-char 18)
      (let ((orig-pt (point))
            (orig-tabs (length (tab-bar-tabs))))
        ;; Enable completion in both buffers before Dojo configures Solution.
        (let ((find-file-hook (cons (lambda () (dojo-test-fake-ai-mode 1)) find-file-hook)))
          (let ((sess (dojo-workspace-open kata)))
            (should (dojo-workspace-active-p))
            (should (= (length (tab-bar-tabs)) (1+ orig-tabs)))
            ;; Instructions on the left, Solution above Tests on the right.
            (should (= (length (window-list)) 3))
            (should (eq (window-buffer (dojo-workspace-session-left-window sess))
                        (dojo-workspace-session-instructions-buffer sess)))
            (should (eq (window-buffer (dojo-workspace-session-solution-window sess))
                        (dojo-workspace-session-solution-buffer sess)))
            (should (eq (window-buffer (dojo-workspace-session-test-window sess))
                        (dojo-workspace-session-test-buffer sess)))
            ;; AI completion disabled in Solution, preserved in Tests.
            (with-current-buffer (dojo-workspace-session-solution-buffer sess)
              (should dojo-inhibit-ai-completion)
              (should-not dojo-test-fake-ai-mode))
            (with-current-buffer (dojo-workspace-session-test-buffer sess)
              (should-not dojo-inhibit-ai-completion)
              (should dojo-test-fake-ai-mode))
            ;; Switch left pane in place without disturbing right panes.
            (let ((sol-win (dojo-workspace-session-solution-window sess))
                  (test-win (dojo-workspace-session-test-window sess))
                  (left-win (dojo-workspace-session-left-window sess)))
              (dojo-workspace-show-output)
              (should (eq (window-buffer left-win)
                          (dojo-workspace-session-output-buffer sess)))
              (should (eq (window-buffer sol-win)
                          (dojo-workspace-session-solution-buffer sess)))
              (should (eq (window-buffer test-win)
                          (dojo-workspace-session-test-buffer sess)))
              (dojo-workspace-show-mentor)
              (should (eq (window-buffer left-win)
                          (dojo-workspace-session-mentor-buffer sess)))
              (dojo-workspace-show-instructions)
              (should (eq (window-buffer left-win)
                          (dojo-workspace-session-instructions-buffer sess))))
            ;; Quit returns to exact origin tab, buffer, and point.
            (dojo-workspace-quit)
            (should-not (dojo-workspace-active-p))
            (should (= (length (tab-bar-tabs)) orig-tabs))
            (should (eq (current-buffer) proj-buf))
            (should (= (point) orig-pt))
            (should (equal (dojo-test--dir-snapshot pdir) before))))))))

;;;; Sandboxed recipes, error navigation and reset

(ert-deftest dojo-test-rust-native ()
  "Compile a Rust test crate against Solution and run it without Cargo."
  (skip-unless (executable-find "rustc"))
  (dojo-test--with-env (tmp ddir pdir)
    (let* ((kata (dojo-org-create-kata
                  '(:project-root :standalone :title "Double" :lang "rust"
                    :recipe "rust-test" :solution-file "solution.rs" :test-file "tests.rs"
                    :instructions "Double n." :solution-code "pub fn twice(n: i32) -> i32 { n }"
                    :test-code "mod solution;
#[test] fn doubles() { assert_eq!(solution::twice(3), 6); }")))
           (sess (dojo-workspace-open kata)))
      (should-not (dojo-workspace-run-tests))
      (with-current-buffer (dojo-workspace-session-output-buffer sess)
        (should (string-search "doubles ... FAILED" (buffer-string))))
      (with-current-buffer (dojo-workspace-session-solution-buffer sess)
        (erase-buffer)
        (insert "pub fn twice(n: i32) -> i32 { n * 2 }"))
      (should (dojo-workspace-run-tests))
      (should (dojo-workspace-pass-current-p))
      (should-not (file-exists-p (expand-file-name "run" (dojo-org-kata-abs-dir kata)))))))

(ert-deftest dojo-test-sql-native ()
  "Run SQLite tests from a saved kata and a fresh attempt."
  (skip-unless (executable-find "sqlite3"))
  (dojo-test--with-env (tmp ddir pdir)
    (let* ((kata (dojo-org-create-kata
                  (list :project-root pdir :title "Count" :lang "sql"
                        :recipe "sqlite-test" :solution-file "answer.sql" :test-file "tests.sql"
                        :test-cmd "exit 0" :instructions "Return two."
                        :solution-code "CREATE VIEW answer AS SELECT 1;"
                        :test-code ".read answer.sql
CREATE TABLE result(n INTEGER CHECK(n=2));
INSERT INTO result SELECT * FROM answer;")))
           (sess (dojo-workspace-open (dojo-org-find-kata pdir (dojo-kata-id kata)))))
      (should-not (dojo-workspace-run-tests))
      (with-current-buffer (dojo-workspace-session-output-buffer sess)
        (should (string-search "CHECK constraint failed" (buffer-string))))
      (with-current-buffer (dojo-workspace-session-solution-buffer sess)
        (erase-buffer)
        (insert "CREATE VIEW answer AS SELECT 2;"))
      (should (dojo-workspace-run-tests))
      (dojo-workspace-submit "Counted")
      (dojo-workspace-reset-solution t)
      (should (equal "sqlite-test" (dojo-kata-recipe (dojo-workspace-current-kata))))
      (should-not (dojo-workspace-run-tests)))))

(ert-deftest dojo-test-tool-check-respects-project-environment ()
  "A compiler available only in the project cannot enable standalone practice."
  (dojo-test--with-env (tmp ddir pdir)
    (let ((dojo-workspace-languages
           '(("example" "Example" ("example-test" ("ex") ("dojo-example-compiler" test))))))
      (make-symbolic-link (executable-find "cc") (expand-file-name "dojo-example-compiler" tmp))
      (with-temp-buffer
        (setq default-directory (file-name-as-directory pdir))
        (setq-local process-environment (cons (concat "PATH=" tmp) process-environment))
        (should (dojo-workspace-test-commands "example" pdir))
        (should-error (dojo-workspace-test-commands "example" :standalone) :type 'user-error)))))

(ert-deftest dojo-test-recipes-check-saved-metadata-and-missing-tools ()
  (let ((kata (dojo-kata-create :lang "rust" :recipe "rust-test"
                                :solution-file "solution.rs" :test-file "tests.rs")))
    (cl-letf (((symbol-function 'executable-find) (lambda (&rest _) nil)))
      (let ((err (should-error (dojo-workspace-resolve-recipe kata) :type 'user-error)))
        (should (string-search "rustc" (error-message-string err)))))
    (setf (dojo-kata-recipe kata) "script")
    (should-error (dojo-workspace-resolve-recipe kata))
    (setf (dojo-kata-lang kata) "../fake-tool")
    (should-error (dojo-workspace-resolve-recipe kata))))

(ert-deftest dojo-test-fail-error-nav-pass-and-reset ()
  "Run C recipe in bwrap, navigate errors, pass, and Reset only Solution."
  (dojo-test--with-env (tmp ddir pdir)
    (let* ((before (dojo-test--dir-snapshot pdir))
           (spec (copy-sequence (dojo-sample-kata-spec pdir "src/main.c")))
           (marker (expand-file-name "pwned-by-test-cmd" tmp)))
      ;; The marker would exist if the runner executed the display command.
      (plist-put spec :test-cmd (format "touch %s && true" marker))
      (let* ((kata (dojo-org-create-kata spec))
             (sess (dojo-workspace-open kata)))
        (should-not (dojo-workspace-run-tests))
        (should-not (file-exists-p marker))
        (should (eq (dojo-workspace-session-last-run-status sess) 'fail))
        (should-not (dojo-workspace-pass-current-p sess))
        (with-current-buffer (dojo-workspace-session-output-buffer sess)
          (should (string-match-p "FAIL" (format "%s" header-line-format)))
          (should (string-match-p "Assertion" (buffer-string))))
        ;; The failing assertion is on line 27 of test_solution.c.
        (save-window-excursion
          (let ((pop-up-windows nil))
            (next-error 1 t)
            (let ((win (selected-window)))
              (with-current-buffer (window-buffer win)
                (should (equal (file-truename (buffer-file-name))
                               (file-truename (dojo-org-test-path kata))))
                (should (= (line-number-at-pos (window-point win)) 27))))))
        ;; Check both directions of error navigation in Solution.
        (with-current-buffer (dojo-workspace-session-solution-buffer sess)
          (goto-char (point-max))
          (insert "\nTHIS_IS_SYNTAX_ERROR_1;\nTHIS_IS_SYNTAX_ERROR_2;\n"))
        (should-not (dojo-workspace-run-tests))
        (save-window-excursion
          (let ((pop-up-windows nil))
            (next-error 1 t)
            (let* ((win1 (selected-window))
                   (line1 (with-current-buffer (window-buffer win1)
                            (should (equal (file-truename (buffer-file-name))
                                           (file-truename (dojo-org-solution-path kata))))
                            (line-number-at-pos (window-point win1)))))
              (next-error 1)
              (let* ((win2 (selected-window))
                     (line2 (with-current-buffer (window-buffer win2)
                              (line-number-at-pos (window-point win2)))))
                (should (> line2 line1))
                (previous-error 1)
                (let* ((win3 (selected-window))
                       (line3 (with-current-buffer (window-buffer win3)
                                (line-number-at-pos (window-point win3)))))
                  (should (= line3 line1)))))))
        (with-current-buffer (dojo-workspace-session-solution-buffer sess)
          (erase-buffer)
          (insert dojo-test--solved-c-code))
        (should (dojo-workspace-run-tests))
        (should (eq (dojo-workspace-session-last-run-status sess) 'pass))
        (should (dojo-workspace-pass-current-p sess))
        (with-current-buffer (dojo-workspace-session-output-buffer sess)
          (should (string-match-p "PASS" (format "%s" header-line-format))))
        ;; Reset must preserve the edit in Tests and invalidate the pass.
        (with-current-buffer (dojo-workspace-session-test-buffer sess)
          (goto-char (point-max))
          (insert "\n/* learner note in tests */\n")
          (save-buffer))
        (dojo-workspace-reset-solution t)
        (should-not (dojo-workspace-pass-current-p sess))
        (with-current-buffer (dojo-workspace-session-solution-buffer sess)
          (should (string-match-p "TODO:" (buffer-string)))
          (should-not (string-match-p "strchr" (buffer-string))))
        (with-current-buffer (dojo-workspace-session-test-buffer sess)
          (should (string-match-p "learner note in tests" (buffer-string))))
        (should (equal (dojo-test--dir-snapshot pdir) before))))))

(ert-deftest dojo-sandbox-hides-project-and-credentials ()
  "Bubblewrap test sandbox excludes the project repository and credentials."
  (dojo-test--with-env (tmp ddir pdir)
    (let* ((secret-file (expand-file-name "src/secret.txt" pdir))
           (_ (with-temp-file secret-file (insert "PROJECT_SECRET")))
           (process-environment (append '("OPENAI_API_KEY=sk-secret-value"
                                          "PLANNOTATOR_INBOX_TOOL=1")
                                        process-environment))
           (spec (list
                  :project-root pdir
                  :title "Verify sandbox isolation"
                  :lang "c"
                  :solution-file "solution.c"
                  :test-file "test_solution.c"
                  :recipe "c-compile-run"
                  :instructions "Ensure test sandbox cannot read project or secrets."
                  :solution-code "int ok(void) { return 1; }\n"
                  :test-code
                  (format
                   (string-join
                    '("#include <assert.h>"
                      "#include <stdio.h>"
                      "#include <stdlib.h>"
                      "extern int ok(void);"
                      "int main(void) {"
                      "    assert(ok() == 1);"
                      "    assert(fopen(%S, \"r\") == NULL);"
                      "    assert(getenv(\"OPENAI_API_KEY\") == NULL);"
                      "    assert(getenv(\"PLANNOTATOR_INBOX_TOOL\") == NULL);"
                      "    return 0;"
                      "}")
                    "\n")
                   secret-file)))
           (kata (dojo-org-create-kata spec)))
      (dojo-workspace-open kata)
      (should (dojo-workspace-run-tests)))))

(ert-deftest dojo-reject-unsupported-recipe ()
  "Unsupported recipe raises an error and never falls back to :test-cmd."
  (dojo-test--with-env (tmp ddir pdir)
    (let* ((spec (copy-sequence (dojo-sample-kata-spec pdir)))
           (_ (plist-put spec :recipe "arbitrary-shell-eval"))
           (kata (dojo-org-create-kata spec)))
      (should-error (dojo-workspace-resolve-recipe kata)))))

;;;; Practice time and submission

(ert-deftest dojo-timer-counts-only-active-practice ()
  "Sleep, other tabs, idle time and pauses never count as practice."
  (dojo-test--with-env (tmp ddir pdir)
    (let* ((sess (dojo-workspace-open (dojo-org-create-kata (dojo-sample-kata-spec pdir))))
           (age (lambda (seconds)
                  (setf (dojo-kata-elapsed-sec (dojo-workspace-session-kata sess)) 0
                        (dojo-workspace-session-timer-started-at sess) (- (float-time) seconds))
                  (dojo-workspace-flush-elapsed sess))))
      (should (= 5 (funcall age 5.5)))
      (should (= 10 (funcall age (* 8 3600))))
      (cl-letf (((symbol-function 'current-idle-time) (lambda () '(0 290 0 0))))
        (should (= 5 (funcall age 5.5))))
      (cl-letf (((symbol-function 'current-idle-time) (lambda () '(0 310 0 0))))
        (should (= 0 (funcall age 5.5)))
        (let ((dojo-idle-minutes nil))
          (should (= 5 (funcall age 5.5)))))
      (tab-bar-select-tab 1)
      (should (= 0 (funcall age 5.5)))
      (tab-bar-select-tab 2)
      (should (= 5 (funcall age 5.5)))
      (dojo-workspace-pause-timer sess)
      (should-not (dojo-workspace-session-tick-timer sess))
      (setf (dojo-workspace-session-timer-started-at sess) (- (float-time) 5.5))
      (should (= 5 (dojo-workspace-flush-elapsed sess))))))

(ert-deftest dojo-submit-stale-invalidation-and-deduplicated-stats ()
  "Edits invalidate a passing run; repeated Submit counts one clear."
  (dojo-test--with-env (tmp ddir pdir)
    (let* ((kata (dojo-org-create-kata (dojo-sample-kata-spec pdir "src/main.c")))
           (sess (dojo-workspace-open kata))
           (day1 (dojo-test--make-time 2026 12 31 18 30)))
      ;; Timer stays out of mode-line-format.
      (should-not (string-match-p "elapsed\\|Dojo.*min"
                                  (format "%S" mode-line-format)))
      ;; Cannot submit before tests pass.
      (should-error (dojo-workspace-submit "too early" day1) :type 'user-error)
      (with-current-buffer (dojo-workspace-session-solution-buffer sess)
        (erase-buffer)
        (insert dojo-test--solved-c-code))
      (should (dojo-workspace-run-tests))
      (should (dojo-workspace-pass-current-p sess))
      ;; Editing Solution invalidates the passing run.
      (with-current-buffer (dojo-workspace-session-solution-buffer sess)
        (goto-char (point-max))
        (insert "\n/* trailing comment */\n"))
      (should-not (dojo-workspace-pass-current-p sess))
      (should-error (dojo-workspace-submit "stale sol" day1) :type 'user-error)
      ;; An edit to Tests invalidates the run independently of Solution.
      (should (dojo-workspace-run-tests))
      (with-current-buffer (dojo-workspace-session-test-buffer sess)
        (goto-char (point-max))
        (insert "\n/* extra test comment */\n"))
      (should-not (dojo-workspace-pass-current-p sess))
      (should-error (dojo-workspace-submit "stale test" day1) :type 'user-error)
      ;; Simulate twelve minutes of practice.
      (should (dojo-workspace-run-tests))
      (setf (dojo-kata-elapsed-sec (dojo-workspace-session-kata sess)) 720)
      (let ((res1 (dojo-workspace-submit "Pointer + len views borrow one buffer." day1)))
        (should (plist-get res1 :newly-counted))
        (should (= (plist-get res1 :total) 1)))
      ;; Submitting a new note must not count another clear.
      (let ((res2 (dojo-workspace-submit "Updated reflection note." day1)))
        (should-not (plist-get res2 :newly-counted))
        (should (= (plist-get res2 :total) 1)))
      ;; Reload from Org and confirm Instructions, What clicked, and timing persisted.
      (let ((reloaded (dojo-org-find-kata pdir (dojo-kata-id kata))))
        (should (eq (dojo-kata-status reloaded) 'done))
        (should (equal (dojo-kata-what-clicked reloaded) "Updated reflection note."))
        (should (string-match-p "Split a long CLI option" (dojo-kata-instructions reloaded)))
        (should (>= (dojo-kata-duration-min reloaded) 12))))))

;;;; Project Kata Log, retraining and Apply Pointers

(ert-deftest dojo-dashboard-resume-after-restart-and-retrain ()
  "Resume after simulated Emacs restart and retrain without losing history."
  (dojo-test--with-env (tmp ddir pdir)
    (let* ((before (dojo-test--dir-snapshot pdir))
           (proj-buf (find-file-noselect (expand-file-name "src/main.c" pdir)))
           (kata (dojo-org-create-kata (dojo-sample-kata-spec pdir "src/main.c")))
           (orig-id (dojo-kata-id kata)))
      (switch-to-buffer proj-buf)
      (goto-char 10)
      (let ((sess (dojo-workspace-open kata)))
        (with-current-buffer (dojo-workspace-session-solution-buffer sess)
          (goto-char (point-max))
          (insert "\n/* work in progress */\n")
          (save-buffer))
        (setf (dojo-kata-elapsed-sec (dojo-workspace-session-kata sess)) 300)
        (dojo-workspace-quit))
      ;; Discard live state so that resume must read the saved files.
      (dojo-test--cleanup-dojo-state)
      (dolist (p (list (dojo-org-solution-path kata) (dojo-org-test-path kata)))
        (when-let* ((b (find-buffer-visiting p)))
          (kill-buffer b)))
      (switch-to-buffer proj-buf)
      (goto-char 10)
      (let ((dash (dojo-dashboard pdir)))
        (with-current-buffer dash
          (should (string-match-p "Active Kata" (buffer-string)))
          (should (string-match-p "5m elapsed" (buffer-string)))
          ;; Toggle inline details with TAB.
          (dojo-dashboard-toggle-details)
          (should (string-match-p "Instructions:" (buffer-string)))
          (dojo-dashboard-toggle-details)
          (dojo-dashboard-activate)))
      (should (dojo-workspace-active-p))
      (with-current-buffer (dojo-workspace-session-solution-buffer dojo-workspace--current)
        (should (string-match-p "work in progress" (buffer-string))))
      (with-current-buffer (dojo-workspace-session-solution-buffer dojo-workspace--current)
        (erase-buffer)
        (insert dojo-test--solved-c-code))
      (should (dojo-workspace-run-tests))
      (dojo-workspace-submit "Borrowed slices avoid malloc.")
      ;; Use saved feedback to check both the side view and log details.
      (let ((done-kata (dojo-org-find-kata pdir orig-id)))
        (setf (dojo-kata-apply-pointers done-kata)
              '("Inspect where src/main.c splits option names from values."
                "Verify which buffer owns argv text across option parsing."))
        (dojo-org-save-kata done-kata))
      (dojo-workspace-quit)
      (should (eq (current-buffer) proj-buf))
      (should (= (point) 10))
      (let ((pwin (dojo-toggle-pointers pdir)))
        (should (window-live-p pwin))
        (with-current-buffer (window-buffer pwin)
          (should (string-match-p "src/main.c" (buffer-string))))
        (should-not (dojo-toggle-pointers pdir))
        (should-not (window-live-p pwin)))
      ;; Re-open Dashboard and press RET on the DONE entry to retrain.
      (let ((dash (dojo-dashboard pdir)))
        (with-current-buffer dash
          (should (string-match-p "Past Katas" (buffer-string)))
          (dojo-dashboard-toggle-details)
          (should (string-match-p "Borrowed slices avoid malloc." (buffer-string)))
          (should (string-match-p "Apply Pointers:" (buffer-string)))
          (dojo-dashboard-activate)))
      ;; Retraining starts fresh and preserves the original clear.
      (should (dojo-workspace-active-p))
      (let* ((retrained (dojo-workspace-current-kata))
             (orig-after (dojo-org-find-kata pdir orig-id)))
        (should-not (equal (dojo-kata-id retrained) orig-id))
        (should (eq (dojo-kata-status retrained) 'active))
        (should (equal (dojo-kata-retrain-of retrained) orig-id))
        (should (eq (dojo-kata-status orig-after) 'done))
        (should (equal (dojo-kata-what-clicked orig-after)
                       "Borrowed slices avoid malloc."))
        (with-current-buffer (dojo-workspace-session-solution-buffer dojo-workspace--current)
          (should (string-match-p "TODO:" (buffer-string)))
          (should-not (string-match-p "strchr" (buffer-string)))))
      (dojo-workspace-quit)
      (should (equal (dojo-test--dir-snapshot pdir) before)))))

(ert-deftest dojo-transient-and-context-capture ()
  "Verify `dojo-menu' Transient definition and project context capture."
  (dojo-test--with-env (tmp ddir pdir)
    (should (get 'dojo-menu 'transient--prefix))
    (should (stringp (dojo--menu-header)))
    (let ((buf (find-file-noselect (expand-file-name "src/main.c" pdir))))
      (with-current-buffer buf
        (let ((ctx (dojo-capture-context)))
          (should (equal (plist-get ctx :project-root)
                         (dojo-org-canonical-root pdir)))
          (should (equal (plist-get ctx :origin-file) "src/main.c"))
          (should-not (plist-get ctx :lang))
          (fundamental-mode)
          (should-not (plist-get (dojo-capture-context) :lang)))))))

(ert-deftest dojo-multitab-return-skip-note-and-no-agent-process ()
  "Verify multi-tab return, skipping note, valid Org load, and zero agent processes."
  (dojo-test--with-env (tmp ddir pdir)
    (let* ((before (dojo-test--dir-snapshot pdir))
           (b1 (generate-new-buffer "tab1"))
           (b2 (find-file-noselect (expand-file-name "src/main.c" pdir)))
           (b3 (generate-new-buffer "tab3")))
      (unwind-protect
          (progn
            (tab-bar-mode 1)
            (switch-to-buffer b1)
            (tab-bar-new-tab)
            (switch-to-buffer b2)
            (goto-char 15)
            (tab-bar-new-tab)
            (switch-to-buffer b3)
            ;; Return to middle tab (tab 2) and start sample Kata.
            (tab-bar-select-tab 2)
            (should (= (tab-bar--current-tab-index) 1))
            (let ((kata (dojo-start-sample-kata pdir)))
              (should (= (length (tab-bar-tabs)) 4))
              (should (stringp (dojo--menu-header)))
              ;; Solve, pass, and submit with empty note (RET to skip).
              (with-current-buffer (dojo-workspace-session-solution-buffer dojo-workspace--current)
                (erase-buffer)
                (insert dojo-test--solved-c-code))
              (should (dojo-workspace-run-tests))
              (dojo-workspace-submit "")
              (let ((reloaded (dojo-org-find-kata pdir (dojo-kata-id kata))))
                (should (eq (dojo-kata-status reloaded) 'done))
                (should-not (dojo-kata-what-clicked reloaded)))
              (let ((org-file (dojo-org-project-file pdir)))
                (with-temp-buffer
                  (insert-file-contents org-file)
                  (org-mode)
                  (should (string-match-p "^\\* DONE Split a long option" (buffer-string)))
                  (should-not (string-match-p "^\\*\\* What clicked" (buffer-string)))))
              ;; Quit returns to exact middle tab (index 1), buffer b2, point 15.
              (dojo-workspace-quit)
              (should (= (length (tab-bar-tabs)) 3))
              (should (= (tab-bar--current-tab-index) 1))
              (should (eq (current-buffer) b2))
              (should (= (point) 15))
              (should-not (process-list))
              (should (equal (dojo-test--dir-snapshot pdir) before))))
        (tab-bar-close-other-tabs)
        (dolist (b (list b1 b3))
          (when (buffer-live-p b) (kill-buffer b)))))))

;;;; Buffer, file and tab lifecycle

(ert-deftest dojo-dangling-symlink-rejected-by-path-inside-p ()
  "Dangling symlink pointing outside parent must be rejected by `dojo-org-path-inside-p'."
  (dojo-test--with-env (tmp ddir pdir)
    (let* ((kata (dojo-org-create-kata (dojo-sample-kata-spec pdir "src/main.c")))
           (kdir (dojo-org-kata-abs-dir kata))
           (link (expand-file-name "dangle.c" kdir))
           (outside-missing (expand-file-name "does-not-exist-outside.c" tmp)))
      (make-symbolic-link outside-missing link)
      (should-not (dojo-org-path-inside-p link kdir)))))

(ert-deftest dojo-narrowed-buffers-hash-reset-and-submit ()
  "Narrowing Solution must not break Submit hashing or corrupt files on Reset."
  (dojo-test--with-env (tmp ddir pdir)
    (let* ((kata (dojo-org-create-kata (dojo-sample-kata-spec pdir "src/main.c")))
           (sess (dojo-workspace-open kata))
           (sol-buf (dojo-workspace-session-solution-buffer sess))
           (stub-text (with-temp-buffer
                        (insert-file-contents (dojo-org-stub-snapshot-path kata))
                        (buffer-string))))
      ;; An active reset must replace the entire file even when narrowed.
      (with-current-buffer sol-buf
        (insert "unsaved edit\n")
        (goto-char (point-min))
        (narrow-to-region (point-min) (line-end-position 2)))
      (dojo-workspace-reset-solution t)
      (with-current-buffer sol-buf
        (widen)
        (should (equal (buffer-string) stub-text))
        (erase-buffer)
        (insert dojo-test--solved-c-code)
        (goto-char (point-min))
        (narrow-to-region (point-min) (line-end-position 3)))
      (should (dojo-workspace-run-tests))
      (should (dojo-workspace-pass-current-p sess))
      (should (plist-get (dojo-workspace-submit "Narrowed submit") :newly-counted)))))

(ert-deftest dojo-reset-submitted-kata-preserves-solution ()
  "A reset after submission retrains without overwriting history."
  (dojo-test--with-env (tmp ddir pdir)
    (let* ((kata (dojo-org-create-kata (dojo-sample-kata-spec pdir)))
           (sess (dojo-workspace-open kata))
           (id (dojo-kata-id kata)))
      (with-current-buffer (dojo-workspace-session-solution-buffer sess)
        (erase-buffer)
        (insert dojo-test--solved-c-code))
      (should (dojo-workspace-run-tests))
      (dojo-workspace-submit "Keep this note")
      (let ((dojo-confirm-reset t))
        (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) nil)))
          (dojo-workspace-reset-solution))
        (should (eq sess dojo-workspace--current)))
      (dojo-workspace-reset-solution t)
      (let ((retry (dojo-workspace-current-kata))
            (original (dojo-org-find-kata pdir id)))
        (should (= (length (cdr (dojo-org-load-project pdir))) 2))
        (should (eq (dojo-kata-status original) 'done))
        (should (equal (dojo-kata-what-clicked original) "Keep this note"))
        (should (equal (dojo-kata-retrain-of retry) id))
        (should (eq (dojo-kata-status retry) 'active))
        (should-not (dojo-workspace-pass-current-p))
        (should (equal (dojo-workspace--file-content-hash (dojo-org-solution-path retry))
                       (dojo-workspace--file-content-hash (dojo-org-stub-snapshot-path original))))
        (with-temp-buffer
          (insert-file-contents (dojo-org-solution-path original))
          (should (equal (string-trim (buffer-string)) dojo-test--solved-c-code)))))))

(ert-deftest dojo-killed-buffers-recover-cleanly ()
  "Killing Dojo buffers mid-session must not crash test, pane switch, or reset."
  (dojo-test--with-env (tmp ddir pdir)
    (let* ((kata (dojo-org-create-kata (dojo-sample-kata-spec pdir "src/main.c")))
           (sess (dojo-workspace-open kata)))
      (kill-buffer (dojo-workspace-session-solution-buffer sess))
      (kill-buffer (dojo-workspace-session-test-buffer sess))
      (kill-buffer (dojo-workspace-session-output-buffer sess))
      (kill-buffer (dojo-workspace-session-instructions-buffer sess))
      (should (buffer-live-p (dojo-workspace-show-instructions)))
      (should (buffer-live-p (dojo-workspace-show-output)))
      (should-not (dojo-workspace-run-tests))
      (dojo-workspace-reset-solution t)
      (should (buffer-live-p (dojo-workspace-session-solution-buffer sess))))))

(ert-deftest dojo-tramp-buffer-and-dashboard-nil-guards ()
  "Open remote TRAMP buffer does not break local test env; dashboard guards nil root."
  (dojo-test--with-env (tmp ddir pdir)
    (let ((tramp-buf (generate-new-buffer " *fake-tramp*")))
      (unwind-protect
          (progn
            (with-current-buffer tramp-buf
              (setq-local default-directory "/ssh:unreachable.invalid:/etc/")
              (setq-local process-environment (cons "FOO=bar" process-environment)))
            (should (listp (dojo-workspace--project-env-alist pdir))))
        (when (buffer-live-p tramp-buf) (kill-buffer tramp-buf))))
    (with-temp-buffer
      (should-error (dojo-dashboard-new-kata) :type 'user-error))))

(ert-deftest dojo-manual-tab-close-cleans-timer-and-session ()
  "Manually closing the Dojo tab cleans up session, timer, and quit hook."
  (dojo-test--with-env (tmp ddir pdir)
    (let* ((kata (dojo-org-create-kata (dojo-sample-kata-spec pdir "src/main.c")))
           (proj-buf (find-file-noselect (expand-file-name "src/main.c" pdir)))
           (hook-ran nil)
           (cleanup-fn (lambda () (setq hook-ran t))))
      (switch-to-buffer proj-buf)
      (let ((sess (dojo-workspace-open kata)))
        (let ((tm (dojo-workspace-session-tick-timer sess)))
          (should (timerp tm))
          (add-hook 'dojo-workspace-quit-hook cleanup-fn)
          (unwind-protect
              (progn
                ;; Close the Dojo tab directly via tab-bar instead of C-c k q.
                (tab-bar-close-tab)
                (should-not (dojo-workspace-active-p))
                (should hook-ran)
                (should-not (memq tm timer-list)))
            (remove-hook 'dojo-workspace-quit-hook cleanup-fn)))))))

(ert-deftest dojo-match-data-preserved-in-change-hook ()
  "Editing Solution after pass must not clobber caller's `match-data'."
  (dojo-test--with-env (tmp ddir pdir)
    (let* ((kata (dojo-org-create-kata (dojo-sample-kata-spec pdir "src/main.c")))
           (sess (dojo-workspace-open kata)))
      (with-current-buffer (dojo-workspace-session-solution-buffer sess)
        (erase-buffer)
        (insert dojo-test--solved-c-code))
      (should (dojo-workspace-run-tests))
      (let ((sample "alpha=42"))
        (should (string-match "\\([a-z]+\\)=\\([0-9]+\\)" sample))
        (with-current-buffer (dojo-workspace-session-solution-buffer sess)
          (goto-char (point-max))
          (insert " "))
        (should (equal (match-string 1 sample) "alpha"))
        (should (equal (match-string 2 sample) "42"))))))

(ert-deftest dojo-org-escaping-pointers-and-match-data ()
  "Org round-trip preserves `,* ' lines, sanitizes multi-line pointers, and preserves match-data."
  (dojo-test--with-env (tmp ddir pdir)
    (let* ((spec (copy-sequence (dojo-sample-kata-spec pdir "src/main.c")))
           (inst "Line 1\n,* literal comma-star\n** fake subheading\nLine 4"))
      (setq spec (plist-put spec :instructions inst))
      (let ((kata (dojo-org-create-kata spec)))
        (setf (dojo-kata-apply-pointers kata)
              '("First pointer\n** Injected heading\nSecond line"))
        (dojo-org-save-kata kata)
        ;; Match data must survive load/stats calls.
        (let ((sample "key=99"))
          (should (string-match "\\([a-z]+\\)=\\([0-9]+\\)" sample))
          (let ((reloaded (dojo-org-find-kata pdir (dojo-kata-id kata))))
            (should (equal (match-string 1 sample) "key"))
            (should (equal (match-string 2 sample) "99"))
            (should (equal (dojo-kata-instructions reloaded) inst))
            (should (= (length (dojo-kata-apply-pointers reloaded)) 1))
            (should (string-match-p "Injected heading"
                                    (car (dojo-kata-apply-pointers reloaded))))))))))

(ert-deftest dojo-output-widen-on-open-and-deleted-file-submit ()
  "Opening a new Kata widens narrowed Output; deleted disk file gives clean user-error on Submit."
  (dojo-test--with-env (tmp ddir pdir)
    (let* ((k1 (dojo-org-create-kata (dojo-sample-kata-spec pdir "src/main.c")))
           (k2 (dojo-org-create-kata (dojo-sample-kata-spec pdir "src/main.c")))
           (sess (dojo-workspace-open k1))
           (out-buf (dojo-workspace-session-output-buffer sess)))
      ;; The next attempt needs a clean Output buffer.
      (with-current-buffer out-buf
        (let ((inhibit-read-only t))
          (erase-buffer)
          (insert "STALE_BEFORE\nINNER\nSTALE_AFTER\n")
          (goto-char (point-min))
          (forward-line 1)
          (narrow-to-region (point) (line-end-position))))
      (let ((sess2 (dojo-workspace-open k2)))
        (with-current-buffer (dojo-workspace-session-output-buffer sess2)
          (save-restriction
            (widen)
            (should-not (string-match-p "STALE_BEFORE" (buffer-string)))
            (should-not (string-match-p "STALE_AFTER" (buffer-string)))))
        ;; A missing file invalidates an otherwise fresh pass.
        (with-current-buffer (dojo-workspace-session-solution-buffer sess2)
          (erase-buffer)
          (insert dojo-test--solved-c-code))
        (should (dojo-workspace-run-tests))
        (delete-file (dojo-org-solution-path k2))
        (should-error (dojo-workspace-submit "deleted") :type 'user-error)))))

;;;; Sandbox and editor boundaries

(ert-deftest dojo-sandbox-mounts-home-tools-only ()
  "Mount the installation of a tool, never the files beside it."
  (dojo-test--with-env (tmp ddir pdir)
    (let* ((home (expand-file-name "home" tmp))
           (process-environment (cons (concat "HOME=" home) process-environment))
           (make (lambda (path)
                   (let ((file (expand-file-name path home)))
                     (make-directory (file-name-directory file) t)
                     (with-temp-file file)
                     (directory-file-name (file-name-directory file)))))
           (expect (lambda (dir mount)
                     (should (equal (dojo-workspace--tool-mount dir)
                                    (and mount (expand-file-name mount home)))))))
      (dolist (path '(".nvm/v24/lib/x" ".local/lib/x" "work/.git/x" "work/lib/x" "lib/x"
                      ".pyenv/.git/x" ".pyenv/versions/x"))
        (funcall make path))
      (funcall expect (funcall make ".nvm/v24/bin/node") ".nvm/v24")
      (funcall expect (funcall make ".pyenv/shims/python3") ".pyenv")
      (funcall expect (funcall make ".cargo/bin/rustc") ".cargo/bin")
      (funcall expect (funcall make ".local/bin/uv") ".local/bin")
      (funcall expect (funcall make "work/bin/run") "work/bin")
      (funcall expect (funcall make "bin/run") "bin")
      (funcall expect "/usr/bin" nil)
      (funcall expect (expand-file-name "missing/bin" home) nil))))

(ert-deftest dojo-sandbox-runs-tool-from-home ()
  "Run an interpreter below the home directory without showing its neighbors."
  (dojo-test--with-env (tmp ddir pdir)
    (let* ((home (expand-file-name "home" tmp))
           (bin (expand-file-name "tools/demo/bin" home))
           (private (expand-file-name "private.txt" home))
           (shell (file-truename (executable-find "bash")))
           (process-environment (cons (concat "HOME=" home) process-environment)))
      (make-directory bin t)
      (make-directory (expand-file-name "tools/demo/lib" home))
      (with-temp-file (expand-file-name "tools/demo/lib/prelude" home) (insert "want=42\n"))
      (with-temp-file private (insert "private"))
      (with-temp-file (expand-file-name "demolang" bin)
        (insert "#!" shell "\n. \"${0%/bin/*}/lib/prelude\"\n. \"$1\"\n"))
      (set-file-modes (expand-file-name "demolang" bin) #o755)
      (let ((old (default-value 'exec-path)))
        (unwind-protect
            (progn
              (setq-default exec-path (cons bin old))
              (should-not
               (dojo-test--check
                (list :project-root :standalone :lang "demolang" :recipe "script"
                      :solution-file "solution.demo" :test-file "test.demo"
                      :reference-code "answer=42\n" :solution-code "answer=0\n"
                      :test-code (format ". ./solution.demo\ntest ! -e %s && test $answer = $want\n"
                                         private)))))
          (setq-default exec-path old))))))

(ert-deftest dojo-sandbox-disposable-exercise ()
  "The recipe sees only the two source files, without access to live Kata data."
  (dojo-test--with-env (tmp ddir pdir)
    (let* ((spec (dojo-sample-kata-spec pdir))
           (_ (plist-put spec :test-code
                         "#include <stdio.h>
int main(void) {
    if (fopen(\".stub-snapshot\", \"r\")) return 1;
    return !fopen(\"scratch\", \"w\");
}\n"))
           (kata (dojo-org-create-kata spec))
           (dir (dojo-org-kata-abs-dir kata))
           (before (dojo-test--dir-snapshot dir)))
      (dojo-workspace-open kata)
      (should (dojo-workspace-run-tests))
      (should (equal before (dojo-test--dir-snapshot dir))))))

(ert-deftest dojo-sandbox-fails-closed ()
  "An unknown runner value must not fall through to direct execution."
  (let ((dojo-sandbox-test-runner 'unknown))
    (should-error (dojo-workspace--exec-step temporary-file-directory nil
                                             (list (executable-find "true"))))))

(ert-deftest dojo-workspace-retargeted-buffer ()
  "Reset and Test never save a buffer retargeted to a different file."
  (dojo-test--with-env (tmp ddir pdir)
    (let* ((sess (dojo-workspace-open (dojo-org-create-kata (dojo-sample-kata-spec pdir))))
           (other (expand-file-name "unrelated.c" tmp)))
      (with-current-buffer (dojo-workspace-session-solution-buffer sess)
        (set-visited-file-name other t)
        (insert "/* unrelated */\n")
        (should-error (dojo-workspace-reset-solution t))
        (should-error (dojo-workspace-run-tests))
        (should (string-prefix-p "/* unrelated */" (buffer-string)))
        (should-not (file-exists-p other))))))

(ert-deftest dojo-workspace-read-only-reset ()
  "Reset respects read-only buffers and leaves their contents unchanged."
  (dojo-test--with-env (tmp ddir pdir)
    (let ((sess (dojo-workspace-open (dojo-org-create-kata (dojo-sample-kata-spec pdir)))))
      (with-current-buffer (dojo-workspace-session-solution-buffer sess)
        (insert "/* my work */\n")
        (let ((buffer-read-only t))
          (should-error (dojo-workspace-reset-solution t) :type 'buffer-read-only))
        (should (string-prefix-p "/* my work */" (buffer-string)))))))

(ert-deftest dojo-workspace-stale-disk-before-run ()
  "Do not credit an unedited buffer for a different file currently on disk."
  (dojo-test--with-env (tmp ddir pdir)
    (let ((kata (dojo-org-create-kata (dojo-sample-kata-spec pdir))))
      (dojo-workspace-open kata)
      (with-temp-file (dojo-org-solution-path kata)
        (insert dojo-test--solved-c-code))
      (should-error (dojo-workspace-run-tests) :type 'user-error)
      (should-not (dojo-workspace-pass-current-p)))))

(ert-deftest dojo-workspace-aborted-rerun ()
  "An interrupted test run invalidates the previous passing result."
  (dojo-test--with-env (tmp ddir pdir)
    (let* ((kata (dojo-org-create-kata (dojo-sample-kata-spec pdir)))
           (sess (dojo-workspace-open kata)))
      (with-current-buffer (dojo-workspace-session-solution-buffer sess)
        (erase-buffer)
        (insert dojo-test--solved-c-code))
      (should (dojo-workspace-run-tests))
      (cl-letf (((symbol-function 'dojo-workspace--exec-step)
                 (lambda (&rest _) (signal 'quit nil))))
        (condition-case nil (dojo-workspace-run-tests) (quit nil)))
      (should-not (dojo-workspace-pass-current-p)))))

(ert-deftest dojo-workspace-generated-file-variables ()
  "Opening generated source must not apply file-local settings to the editor."
  (dojo-test--with-env (tmp ddir pdir)
    (let ((spec (dojo-sample-kata-spec pdir))
          (enable-local-variables :safe))
      (plist-put spec :solution-code "/* -*- mode: text; fill-column: 57 -*- */\n")
      (let ((sess (dojo-workspace-open (dojo-org-create-kata spec))))
        (with-current-buffer (dojo-workspace-session-solution-buffer sess)
          (should (derived-mode-p 'c-mode 'c-ts-mode))
          (should-not (= fill-column 57)))))))

;;;; Tab identity and recovery

(ert-deftest dojo-tab-name-collision ()
  "A tab named Dojo by the user is not owned by the trainer."
  (dojo-test--with-env (tmp ddir pdir)
    (unwind-protect
        (progn
          (tab-bar-rename-tab "Dojo")
          (dojo-start-sample-kata pdir)
          (should (= (length (tab-bar-tabs)) 2))
          (dojo-workspace-quit)
          (should (= (length (tab-bar-tabs)) 1))
          (should (equal "Dojo" (alist-get 'name (tab-bar--current-tab-find)))))
      (tab-bar-rename-tab ""))))

(ert-deftest dojo-tab-renamed-manual-close ()
  "Manual close still cancels work after the trainer tab is renamed."
  (dojo-test--with-env (tmp ddir pdir)
    (dojo-start-sample-kata pdir)
    (let ((tm (dojo-workspace-session-tick-timer dojo-workspace--current)))
      (tab-bar-rename-tab "Practice")
      (tab-bar-close-tab)
      (should-not (memq tm timer-list))
      (should-not (dojo-workspace-active-p)))))

(ert-deftest dojo-tab-reordered-origin ()
  "Moving the Dojo tab does not change the return tab."
  (dojo-test--with-env (tmp ddir pdir)
    (tab-bar-new-tab)
    (tab-bar-rename-tab "Origin")
    (dojo-start-sample-kata pdir)
    (tab-bar-move-tab-to 2 1)
    (dojo-workspace-quit)
    (should (equal "Origin" (alist-get 'name (tab-bar--current-tab-find))))))

(ert-deftest dojo-tab-cleanup-on-persistence-error ()
  "An unavailable log cannot leak the timer or prevent cancellation."
  (dojo-test--with-env (tmp ddir pdir)
    (let (cleaned)
      (dojo-start-sample-kata pdir)
      (let ((tm (dojo-workspace-session-tick-timer dojo-workspace--current))
            (dojo-workspace-quit-hook (list (lambda () (setq cleaned t)))))
        (cl-letf (((symbol-function 'dojo-org-update-elapsed)
                   (lambda (&rest _) (error "Log unavailable"))))
          (ignore-errors (dojo-workspace-quit)))
        (should cleaned)
        (should-not (memq tm timer-list))
        (should-not (dojo-workspace-active-p))))))

(ert-deftest dojo-tab-setup-interrupted ()
  "An interrupted setup leaves no orphaned Dojo tab or running timer."
  (dojo-test--with-env (tmp ddir pdir)
    (let ((dojo-solution-setup-hook (list (lambda () (signal 'quit nil)))))
      (condition-case nil (dojo-start-sample-kata pdir) (quit nil))
      (should (= (length (tab-bar-tabs)) 1))
      (should-not (dojo-workspace-active-p)))))

(ert-deftest dojo-tab-pane-from-another-tab ()
  "A Mentor update never creates panes in a project tab."
  (dojo-test--with-env (tmp ddir pdir)
    (dojo-start-sample-kata pdir)
    (tab-bar-select-tab 1)
    (dojo-workspace-show-mentor)
    (tab-bar-select-tab 1)
    (should (= (length (window-list)) 1))))

(ert-deftest dojo-tab-reopen-killed-editor ()
  "Recovered editable buffers must be displayed again in the proper windows."
  (dojo-test--with-env (tmp ddir pdir)
    (let ((sess (dojo-workspace-open (dojo-org-create-kata (dojo-sample-kata-spec pdir)))))
      (kill-buffer (dojo-workspace-session-solution-buffer sess))
      (dojo-workspace-show-mentor)
      (should (eq (window-buffer (dojo-workspace-session-solution-window sess))
                  (dojo-workspace-session-solution-buffer sess))))))

;;;; Compilation and session changes

(ert-deftest dojo-run-isolates-diagnostic-paths ()
  "Sandbox diagnostics must navigate only to the active editor files."
  (dojo-test--with-env (tmp ddir pdir)
    (let* ((other (expand-file-name "unrelated.c" tmp))
           (kata (dojo-org-create-kata (dojo-sample-kata-spec pdir))))
      (with-temp-file other (insert "/* unrelated */\n"))
      (dojo-workspace-open kata)
      (cl-letf (((symbol-function 'dojo-workspace--exec-step)
                 (lambda (&rest _)
                   (list :exit 1 :output (concat other ":1:1: error: unrelated\n"
                                                 "/work/solution.c:2:1: error: expected\n")))))
        (should-not (dojo-workspace-run-tests)))
      (let ((pop-up-windows nil))
        (next-error 1 t)
        (should (equal (buffer-file-name (window-buffer))
                       (dojo-org-solution-path kata)))
        (should-not (find-buffer-visiting other))))))

(ert-deftest dojo-run-switch-drops-old-results ()
  "Switching Katas during a test step cannot update the new Kata's Output."
  (dojo-test--with-env (tmp ddir pdir)
    (let* ((spec (dojo-sample-kata-spec pdir))
           (first (dojo-org-create-kata spec))
           (second (dojo-org-create-kata spec)))
      (dojo-workspace-open first)
      (cl-letf (((symbol-function 'dojo-workspace--exec-step)
                 (lambda (&rest _)
                   (dojo-workspace-open second)
                   (list :exit 1 :output "stale-result\n"))))
        (ignore-errors (dojo-workspace-run-tests)))
      (should (eq (dojo-workspace-session-left-pane dojo-workspace--current)
                  'instructions))
      (with-current-buffer (dojo-workspace-session-output-buffer dojo-workspace--current)
        (should-not (string-match-p "stale-result" (buffer-string)))))))

(ert-deftest dojo-run-output-killed ()
  "Killing Output mid-run recreates it safely when the run finishes."
  (dojo-test--with-env (tmp ddir pdir)
    (let ((sess (dojo-workspace-open (dojo-org-create-kata (dojo-sample-kata-spec pdir)))))
      (cl-letf (((symbol-function 'dojo-workspace--exec-step)
                 (lambda (&rest _)
                   (kill-buffer (dojo-workspace-session-output-buffer sess))
                   (list :exit 1 :output "expected-result\n"))))
        (should-not (dojo-workspace-run-tests)))
      (with-current-buffer (dojo-workspace-session-output-buffer sess)
        (should (string-match-p "expected-result" (buffer-string)))))))

;;;; Clear persistence and error recovery

(ert-deftest dojo-submit-after-note-edit ()
  "An edit while typing a reflection invalidates the run before the clear."
  (dojo-test--with-env (tmp ddir pdir)
    (let* ((sess (dojo-workspace-open (dojo-org-create-kata (dojo-sample-kata-spec pdir))))
           (solution (dojo-workspace-session-solution-buffer sess)))
      (with-current-buffer solution
        (erase-buffer)
        (insert dojo-test--solved-c-code))
      (should (dojo-workspace-run-tests))
      (cl-letf (((symbol-function 'read-string)
                 (lambda (&rest _)
                   (with-current-buffer solution (insert " /* changed */"))
                   "note")))
        (should-error (call-interactively #'dojo-workspace-submit) :type 'user-error))
      (should-not (dojo-workspace-cleared-p))
      (should-not (plist-get (dojo-org-load-stats) :clears)))))

(ert-deftest dojo-submit-failed-log-write ()
  "A failed log save cannot mark a Kata done, pause practice or count a clear."
  (dojo-test--with-env (tmp ddir pdir)
    (let* ((kata (dojo-org-create-kata (dojo-sample-kata-spec pdir)))
           (sess (dojo-workspace-open kata)))
      (with-current-buffer (dojo-workspace-session-solution-buffer sess)
        (erase-buffer)
        (insert dojo-test--solved-c-code))
      (should (dojo-workspace-run-tests))
      (cl-letf (((symbol-function 'dojo-org-save-kata)
                 (lambda (&rest _) (error "Log unavailable"))))
        (should-error (dojo-workspace-submit "note")))
      (should-not (dojo-workspace-cleared-p))
      (should-not (dojo-kata-cleared-at kata))
      (should-not (dojo-workspace-session-timer-paused-p sess))
      (should-not (plist-get (dojo-org-load-stats) :clears)))))

(ert-deftest dojo-submit-preserves-feedback-on-disk ()
  "Resubmitting a note never overwrites feedback saved in the project log."
  (dojo-test--with-env (tmp ddir pdir)
    (let* ((kata (dojo-org-create-kata (dojo-sample-kata-spec pdir)))
           (sess (dojo-workspace-open kata)))
      (with-current-buffer (dojo-workspace-session-solution-buffer sess)
        (erase-buffer)
        (insert dojo-test--solved-c-code))
      (should (dojo-workspace-run-tests))
      (dojo-workspace-submit "note")
      (let ((saved (dojo-org-find-kata pdir (dojo-kata-id kata))))
        (setf (dojo-kata-apply-pointers saved) '("feedback"))
        (dojo-org-save-kata saved))
      (dojo-workspace-submit "new note")
      (should (equal (dojo-kata-apply-pointers (dojo-org-find-kata pdir (dojo-kata-id kata)))
                     '("feedback"))))))

(ert-deftest dojo-submit-failed-stat-write ()
  "A failed statistics write must not leave the attempt done without credit."
  (dojo-test--with-env (tmp ddir pdir)
    (let* ((kata (dojo-org-create-kata (dojo-sample-kata-spec pdir)))
           (sess (dojo-workspace-open kata)))
      (with-current-buffer (dojo-workspace-session-solution-buffer sess)
        (erase-buffer)
        (insert dojo-test--solved-c-code))
      (should (dojo-workspace-run-tests))
      (cl-letf (((symbol-function 'dojo-org-save-stats)
                 (lambda (&rest _) (error "Stats unavailable"))))
        (should-error (dojo-workspace-submit "note")))
      (should (eq (dojo-kata-status (dojo-org-find-kata pdir (dojo-kata-id kata))) 'active))
      (should-not (dojo-workspace-cleared-p))
      (should-not (dojo-workspace-session-timer-paused-p sess)))))

;;;; Editor integration and cleanup

(ert-deftest dojo-lifecycle-flymake-bindings ()
  "The desktop Flymake bindings cannot shadow the trainer's error navigation."
  (dojo-test--with-env (tmp ddir pdir)
    (let* ((flymake-map (define-keymap "M-g n" #'flymake-goto-next-error
                                       "M-g p" #'flymake-goto-prev-error))
           (minor-mode-map-alist (cons (cons 'flymake-mode flymake-map)
                                       minor-mode-map-alist))
           (sess (dojo-workspace-open (dojo-org-create-kata (dojo-sample-kata-spec pdir)))))
      (dolist (buf (list (dojo-workspace-session-solution-buffer sess)
                         (dojo-workspace-session-test-buffer sess)))
        (with-current-buffer buf
          (setq-local flymake-mode t)
          (should (eq (key-binding (kbd "M-g n")) 'next-error))
          (should (eq (key-binding (kbd "M-g p")) 'previous-error))
          (should flymake-mode))))))

(ert-deftest dojo-lifecycle-quit-releases-ui ()
  "Quit retires all transient UI but preserves unsaved code and previous navigation."
  (dojo-test--with-env (tmp ddir pdir)
    (let* ((previous (current-buffer))
           (next-error-last-buffer previous)
           (sess (dojo-workspace-open (dojo-org-create-kata (dojo-sample-kata-spec pdir))))
           (solution (dojo-workspace-session-solution-buffer sess)))
      (should-not (dojo-workspace-run-tests))
      (with-current-buffer solution (insert "/* Unsaved */"))
      (dojo-workspace-quit)
      (with-current-buffer solution
        (should (buffer-modified-p))
        (should (string-prefix-p "/* Unsaved */" (buffer-string)))
        (should-not dojo-workspace-mode)
        (should-not (memq #'dojo-workspace--on-buffer-change after-change-functions)))
      (should (eq next-error-last-buffer previous))
      (should-not (buffer-live-p (dojo-workspace-session-instructions-buffer sess)))
      (should-not (buffer-live-p (dojo-workspace-session-output-buffer sess)))
      (should-not (buffer-live-p (dojo-workspace-session-mentor-buffer sess))))))

(ert-deftest dojo-lifecycle-switch-retires-previous-editors ()
  "Old Kata editors retain unsaved edits without retaining active trainer hooks."
  (dojo-test--with-env (tmp ddir pdir)
    (let* ((spec (dojo-sample-kata-spec pdir))
           (first (dojo-workspace-open (dojo-org-create-kata spec)))
           (tests (dojo-workspace-session-test-buffer first)))
      (with-current-buffer tests (insert "/* Unsaved */"))
      (dojo-workspace-open (dojo-org-create-kata spec))
      (with-current-buffer tests
        (should (buffer-modified-p))
        (should-not dojo-workspace-mode)
        (should-not (memq #'dojo-workspace--on-buffer-change after-change-functions))))))

(ert-deftest dojo-lifecycle-preserves-unrelated-display-name ()
  "A matching buffer name does not authorize clearing a user's scratch buffer."
  (dojo-test--with-env (tmp ddir pdir)
    (let ((other (get-buffer-create dojo-workspace-output-buffer-name)))
      (with-current-buffer other (insert "personal notes"))
      (dojo-start-sample-kata pdir)
      (dojo-workspace-quit)
      (should (buffer-live-p other))
      (with-current-buffer other (should (equal "personal notes" (buffer-string)))))))

(ert-deftest dojo-sandbox-rejects-project-bwrap ()
  "A buffer-local toolchain must not choose the host sandbox executable."
  (dojo-test--with-env (tmp ddir pdir)
    (let ((fake (expand-file-name "bwrap" tmp))
          (expected (file-truename (executable-find "bwrap"))))
      (with-temp-file fake (insert "not a sandbox"))
      (set-file-modes fake #o700)
      (with-temp-buffer
        (setq-local exec-path (cons tmp exec-path))
        (let ((cmd (dojo-workspace--wrap-bwrap tmp nil '("cc"))))
          (should (equal (file-truename (car cmd)) expected)))))))

(ert-deftest dojo-org-keeps-planning-and-entry-notes ()
  "Org edits survive adding an attempt and saving a stale workspace record."
  (require 'org)
  (dojo-test--with-env (tmp ddir pdir)
    (dolist (root (list pdir :standalone))
      (let* ((spec (dojo-sample-kata-spec root))
             (first (dojo-org-create-kata spec))
             (path (dojo-org-project-file root))
             (notes "Repeat this before the next exercise.\n\n  Check empty input.\n")
             planning)
        (with-current-buffer (find-file-noselect path)
          (goto-char (point-min))
          (re-search-forward "^\\* ACTIVE")
          (org-schedule nil "2027-01-03")
          (org-deadline nil "2027-01-05")
          (goto-char (point-min))
          (re-search-forward "^\\* ACTIVE")
          (forward-line 1)
          (setq planning (buffer-substring-no-properties (point) (line-end-position)))
          (should (string-search "SCHEDULED:" planning))
          (should (string-search "DEADLINE:" planning))
          (search-forward ":PROPERTIES:\n")
          (insert ":MY_NOTE: a reminder\n")
          (search-forward ":END:\n")
          (insert notes)
          (goto-char (point-max))
          (insert "** Reading list\n- Chapter 3\n")
          (save-buffer))
        (dojo-org-create-kata spec)
        (let ((saved (dojo-org-find-kata root (dojo-kata-id first))))
          (should saved)
          (should (equal (dojo-org-solution-path first)
                         (dojo-org-solution-path saved))))
        (dojo-org-save-kata first)
        (dojo-org-update-elapsed first 61)
        (with-temp-buffer
          (insert-file-contents path)
          (should (search-forward (concat planning "\n:PROPERTIES:\n") nil t))
          (should (search-forward ":ELAPSED_SEC: 61\n" nil t))
          (should (search-forward ":MY_NOTE: a reminder\n" nil t))
          (should (search-forward (concat ":END:\n" notes "** Instructions\n") nil t))
          (should (search-forward "** Reading list\n- Chapter 3\n" nil t)))))))

(ert-deftest dojo-org-refuses-incomplete-drawer ()
  "Missing IDs or drawer delimiters must leave the entire log untouched."
  (dojo-test--with-env (tmp ddir pdir)
    (let* ((spec (dojo-sample-kata-spec pdir))
           (kata (dojo-org-create-kata spec))
           (path (dojo-org-project-file pdir))
           (log (with-temp-buffer (insert-file-contents path) (buffer-string))))
      (let ((invalid (dojo-kata-copy kata)))
        (setf (dojo-kata-id invalid) " ")
        (should-error (dojo-org-save-kata invalid) :type 'user-error)
        (with-temp-buffer
          (insert-file-contents path)
          (should (equal log (buffer-string)))))
      (dolist (pattern '("^:ID: .*\n" "^:PROPERTIES:\n" "^:END:\n"))
        ;; A later subheading's drawer cannot close the damaged one.
        (let ((broken (concat (replace-regexp-in-string pattern "" log)
                              "** Notes\n:PROPERTIES:\n:MY_NOTE: reminder\n:END:\n")))
          (with-temp-file path (insert broken))
          (should-error (dojo-org-save-kata kata) :type 'user-error)
          (should-error (dojo-org-create-kata spec) :type 'user-error)
          (with-temp-buffer
            (insert-file-contents path)
            (should (equal broken (buffer-string)))))))))

(provide 'dojo-test)
;;; dojo-test.el ends here
