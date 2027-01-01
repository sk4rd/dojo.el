;;; dojo.el --- Practice one skill in a focused Kata, then return -*- lexical-binding: t; -*-

;; Copyright (C) 2026 dojo.el contributors

;; Author: dojo.el contributors
;; Version: 0.1.0
;; Package-Requires: ((emacs "29.4") (transient "0.7.2"))
;; Keywords: tools, education

;;; Commentary:

;; Run M-x dojo-start-sample-kata for the offline C exercise.  Call
;; `dojo-bind-default-keys' to open the Dojo menu with C-c k.

;;; Code:

(require 'cl-lib)
(require 'project)
(require 'subr-x)
(require 'transient)
(require 'dojo-org)
(require 'dojo-workspace)
(require 'dojo-dashboard)
(declare-function dojo-activity-cancel "dojo-activity" ())
(defvar dojo-exercise-size)
(declare-function dojo-ai-ready-p "dojo-ai" ())
(declare-function dojo-ai-describe "dojo-ai" ())
(declare-function dojo-ai-settings "dojo-ai" ())
(defun dojo--load-ai ()
  "Load the parts of Dojo that need the package `clankers'."
  (require 'dojo-ai)
  (require 'dojo-sensei)
  (require 'dojo-drill))

;; The offline exercise works without it.
(if (locate-library "clankers")
    (dojo--load-ai)
  (with-eval-after-load 'clankers (dojo--load-ai)))

(defun dojo--ai (function &rest args)
  "Call FUNCTION with ARGS, interactively if there are none.
Explain what is missing if Dojo has no AI."
  (unless (fboundp function)
    (user-error "Install the package `clankers' to use an AI"))
  (if args (apply function args) (call-interactively function)))

;;;; Project context capture (project root stays local to Emacs)

(defun dojo-project-root ()
  "Return the local project root, or :standalone outside any project."
  (or dojo-dashboard--project-root
      (and (dojo-workspace-active-p)
           (equal (dojo-workspace--find-dojo-tab-index) (tab-bar--current-tab-index))
           (dojo-kata-project-root (dojo-workspace-current-kata)))
      (progn
        (when (file-remote-p default-directory)
          (user-error "Dojo requires a local project directory"))
        (if-let* ((project (ignore-errors (project-current nil)))
                  (root (dojo-org-canonical-root (project-root project)))
                  ;; A home directory under version control holds the practice files.
                  ((not (dojo-org-path-inside-p (dojo-org-root-dir) root))))
            root
          :standalone))))

(defun dojo-capture-context ()
  "Capture current project context without modifying the project.
The returned plist keeps `:project-root' local to Emacs and stores
`:origin-file' strictly relative to `:project-root'."
  (let* ((root (dojo-project-root))
         (kata (and dojo-workspace--buffer-role (dojo-workspace-active-p)
                    (equal root (dojo-kata-project-root (dojo-workspace-current-kata)))
                    (dojo-workspace-current-kata)))
         (file (buffer-file-name (or (buffer-base-buffer) (current-buffer))))
         (rel (cond
               (kata (dojo-kata-origin-file kata))
               ((and (stringp root) file (dojo-org-path-inside-p file root)
                     (not (dojo-org-credential-path-p file)))
                (file-relative-name (file-truename file) (file-name-as-directory root)))))
         (origin (dojo-org-context-file root rel))
         (selected (and (not kata) (not dojo-dashboard--project-root)
                        (or (not file)
                            (and (or origin
                                     (and (eq root :standalone)
                                          (dojo-org-context-file (file-name-directory file)
                                                                 (file-name-nondirectory file))))
                                 (not (dojo-org-credential-path-p file)))))))
    (list :project-root root
          :project-name (dojo-org-project-name root)
          :origin-file origin
          :region (when (and selected (use-region-p))
                    (let ((beg (region-beginning))
                          (end (region-end)))
                      (list :start-line (line-number-at-pos beg t)
                            :end-line (line-number-at-pos end t)
                            :text (buffer-substring-no-properties beg end)))))))

;;;; Offline C sample

(defun dojo-sample-kata-spec (project-root &optional origin-file prompt)
  "Return a complete C Kata spec for splitting a long CLI option into views.
Uses PROJECT-ROOT, optional ORIGIN-FILE, and optional PROMPT."
  (list
   :project-root (dojo-org-canonical-root project-root)
   :title "Split a long option into two string views"
   :lang "c"
   :origin-file (and (stringp project-root) (or origin-file "src/main.c"))
   :prompt (or prompt "Parse --port=8080 and -vh in C without leaking memory.")
   :solution-file "solution.c"
   :test-file "test_solution.c"
   :recipe "c-compile-run"
   :test-cmd "cc -Wall -Wextra -g solution.c test_solution.c -o run && ./run"
   :instructions
   (string-join
    '("Split a long CLI option (starting with \"--\") at the first equals sign."
      "Both views must borrow slices of the original input string without allocating."
      ""
      "Rules:"
      "- Strip the leading \"--\" prefix from `name`."
      "- If '=' is present, set `has_value = 1`, `name` to the slice before the first '=',"
      "  and `value` to the slice after the first '=' (even if empty or containing '=')."
      "- If '=' is absent, set `has_value = 0`, `name` to everything after \"--\","
      "  and `value` to an empty view (`{NULL, 0}`)."
      ""
      "Examples:"
      "  \"--port=8080\"  -> name \"port\" (len 4), value \"8080\" (len 4), has_value 1"
      "  \"--verbose\"    -> name \"verbose\" (len 7), value empty, has_value 0"
      "  \"--kv=a=b\"     -> name \"kv\" (len 2), value \"a=b\" (len 3), has_value 1")
    "\n")
   :solution-code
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
      "    /* TODO: Borrow `name` (after \"--\") and optional `value` (after first '='). */"
      "    (void)arg;"
      "    Option opt = {{NULL, 0}, {NULL, 0}, 0};"
      "    return opt;"
      "}")
    "\n")
   :reference-code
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
      "    const char *name = arg + 2;"
      "    const char *eq = strchr(name, '=');"
      "    Option opt = {{name, 0}, {NULL, 0}, 0};"
      "    if (eq == NULL) {"
      "        opt.name.len = strlen(name);"
      "        return opt;"
      "    }"
      "    opt.name.len = (size_t)(eq - name);"
      "    opt.value.data = eq + 1;"
      "    opt.value.len = strlen(eq + 1);"
      "    opt.has_value = 1;"
      "    return opt;"
      "}")
    "\n")
   :test-code
   (string-join
    '("#include <assert.h>"
      "#include <stddef.h>"
      "#include <stdio.h>"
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
      "extern Option split_option(const char *arg);"
      ""
      "static int sv_eq(StringView sv, const char *lit) {"
      "    size_t n = strlen(lit);"
      "    return sv.len == n && (n == 0 || (sv.data != NULL && memcmp(sv.data, lit, n) == 0));"
      "}"
      ""
      "int main(void) {"
      "    const char *s1 = \"--port=8080\";"
      "    Option o1 = split_option(s1);"
      "    assert(o1.has_value == 1);"
      "    assert(sv_eq(o1.name, \"port\"));"
      "    assert(sv_eq(o1.value, \"8080\"));"
      "    assert(o1.name.data == s1 + 2);"
      "    assert(o1.value.data == s1 + 7);"
      ""
      "    const char *s2 = \"--verbose\";"
      "    Option o2 = split_option(s2);"
      "    assert(o2.has_value == 0);"
      "    assert(sv_eq(o2.name, \"verbose\"));"
      "    assert(o2.value.len == 0);"
      "    assert(o2.name.data == s2 + 2);"
      ""
      "    const char *s3 = \"--empty=\";"
      "    Option o3 = split_option(s3);"
      "    assert(o3.has_value == 1);"
      "    assert(sv_eq(o3.name, \"empty\"));"
      "    assert(o3.value.len == 0);"
      ""
      "    const char *s4 = \"--kv=a=b\";"
      "    Option o4 = split_option(s4);"
      "    assert(o4.has_value == 1);"
      "    assert(sv_eq(o4.name, \"kv\"));"
      "    assert(sv_eq(o4.value, \"a=b\"));"
      ""
      "    puts(\"All 4 cases passed.\");"
      "    return 0;"
      "}")
    "\n")))

;;;###autoload
(defun dojo-start-sample-kata (&optional project-root)
  "Create and open the built-in offline C sample Kata for PROJECT-ROOT."
  (interactive)
  (let* ((ctx (dojo-capture-context))
         (root (dojo-org-canonical-root (or project-root (plist-get ctx :project-root))))
         (spec (dojo-sample-kata-spec root (plist-get ctx :origin-file)))
         (kata (dojo-org-create-kata spec)))
    (dojo-workspace-open kata dojo-dashboard--origin)
    (message "Dojo: Sample Kata ready. Edit Solution, press C-c k t to test, C-c k s to submit.")
    kata))

;;;; Sensei / Drill entry points

;;;###autoload
(defun dojo-new-kata ()
  "Ask what to practice and start a new Kata, from any buffer.
Selected code goes along with the request.  Nothing else does.
Without an AI, offer the offline C sample."
  (interactive)
  (if (and (fboundp 'dojo-sensei-generate-kata) (dojo-ai-ready-p))
      (call-interactively #'dojo-sensei-generate-kata)
    (dojo--offer-sample-kata (called-interactively-p 'any))))

(defun dojo--offer-sample-kata (ask)
  "Offer the built-in sample if ASK, otherwise start it directly."
  (if (or (not ask)
          (y-or-n-p (concat (if (fboundp 'dojo-ai-settings)
                                "Choose an AI with C-c k -a first. "
                              "Install the package `clankers' to use an AI. ")
                            "Start the offline sample C Kata? ")))
      (dojo-start-sample-kata)
    (message (if (fboundp 'dojo-ai-settings)
                 "Dojo: choose an AI with C-c k -a, then start a New Kata"
               "Dojo: install the package `clankers', then start a New Kata"))))

(defun dojo-ask-mentor ()
  "Ask Mentor for a spoiler-free hint."
  (interactive)
  (dojo--ai 'dojo-sensei-ask-mentor))

(defun dojo-challenge-test ()
  "Audit a disputed assertion in Tests against the instructions."
  (interactive)
  (dojo--ai 'dojo-sensei-challenge-test))

(defun dojo-learn-concept (&optional concept)
  "Pause the current Kata and start a 5-10 minute drill on CONCEPT."
  (interactive)
  (apply #'dojo--ai 'dojo-drill-start (when concept (list concept))))

(defun dojo-senior-peek ()
  "Request Senior Peek feedback after a clear."
  (interactive)
  (dojo--ai 'dojo-sensei-senior-peek))

(defun dojo-apply-pointers ()
  "Generate plain-English Apply Pointers after a clear."
  (interactive)
  (dojo--ai 'dojo-sensei-apply-pointers))

(defun dojo-follow-up ()
  "Generate a follow-up Kata after a clear."
  (interactive)
  (dojo--ai 'dojo-sensei-follow-up))

(defun dojo-easier ()
  "Replace a Kata that is too hard with a smaller one."
  (interactive)
  (dojo--ai 'dojo-sensei-easier))

(defun dojo-cycle-size ()
  "Change the size of new exercises in this Emacs session."
  (interactive)
  (setq dojo-exercise-size
        (pcase dojo-exercise-size ('small 'medium) ('medium 'large) (_ 'small))))

;;;; Transient menu (`C-c k`)

(defun dojo--menu-header ()
  "Build dynamic status banner for the `dojo-menu' Transient."
  (let* ((kata (dojo-workspace-current-kata))
         (ai (and (fboundp 'dojo-ai-describe) (dojo-ai-describe))))
    (concat
     (propertize "Dojo" 'face 'bold)
     (if kata
         (format " · %s" (dojo-kata-title kata))
       (when-let* (((not (file-remote-p default-directory)))
                   (root (dojo-project-root))
                   ((stringp root)))
         (format " · %s" (dojo-org-project-name root))))
     (propertize
      (format "   [Total cleared %d%s]"
              (dojo-org-total-cleared)
              (if ai "" " · offline"))
      'face 'dojo-muted-face)
     (when ai
       (concat "\n" (propertize "AI" 'face 'bold) "   · " ai)))))

;;;###autoload (autoload 'dojo-menu "dojo" nil t)
(transient-define-prefix dojo-menu ()
  "Dojo command menu (bind globally to `C-c k')."
  :refresh-suffixes t
  [:description dojo--menu-header
   ["Dojo"
    ("k" "Kata Log" dojo-dashboard)
    ("n" "New Kata" dojo-new-kata)
    ("o" "Open the exercise that is ready" dojo-open-ready
     :if (lambda () dojo-workspace--ready))
    ("x" "Cancel request" dojo-activity-cancel
     :if (lambda () (bound-and-true-p dojo-activity--current)))
    ("w" "Pointers or Notes" dojo-toggle-pointers)]
   ["Panes"
    :if dojo-workspace-active-p
    ("1" "Instructions" dojo-workspace-show-instructions)
    ("2" "Output" dojo-workspace-show-output)
    ("3" "Mentor" dojo-workspace-show-mentor)]
   ["Practice"
    :if dojo-workspace-active-p
    ("t" "Test" dojo-workspace-run-tests)
    ("s" "Submit" dojo-workspace-submit)
    ("e" "Too hard, make it smaller" dojo-easier
     :if-not dojo-workspace-cleared-p)
    ("R" "Reset Solution" dojo-workspace-reset-solution)
    ("q" "Return to previous tab" dojo-workspace-quit)]]
  [["Mentor & Drills"
    :if dojo-workspace-active-p
    ("m" "Ask Mentor" dojo-ask-mentor)
    ("S" "Show me the solution" dojo-workspace-show-solution
     :if-not dojo-workspace-cleared-p)
    ("!" "Challenge the Test" dojo-challenge-test)
    ("p" "Learn a Concept First" dojo-learn-concept)]
   ["After Clear"
    :if dojo-workspace-cleared-p
    ("S" "Best solution" dojo-workspace-show-solution)
    ("P" "Senior Peek" dojo-senior-peek)
    ("a" "Apply Pointers" dojo-apply-pointers
     :if-not (lambda () (eq (dojo-kata-project-root (dojo-workspace-current-kata))
                            :standalone)))
    ("f" "Follow-up" dojo-follow-up)]
   ["Settings"
    ("-s" dojo-cycle-size :transient t
     :if (lambda () (boundp 'dojo-exercise-size))
     :description (lambda () (format "Exercise size: %s" dojo-exercise-size)))
    ("-a" "AI settings" dojo-ai-settings
     :if (lambda () (fboundp 'dojo-ai-settings)))]])

;;;###autoload
(defun dojo-bind-default-keys ()
  "Bind `C-c k' globally to `dojo-menu'."
  (interactive)
  (keymap-global-set "C-c k" #'dojo-menu))

(provide 'dojo)
;;; dojo.el ends here
