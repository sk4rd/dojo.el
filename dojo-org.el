;;; dojo-org.el --- Project Org logs, attempt history, and stats for Dojo -*- lexical-binding: t; -*-

;; Copyright (C) 2026 dojo.el contributors

;; Author: dojo.el contributors
;; Keywords: tools, education, org

;;; Commentary:

;; Each project has an Org log under `dojo-directory'.  The canonical
;; project root identifies the log even when several repositories share
;; a name.  Practice outside a project goes to standalone.org, which has no
;; repository path.  Dojo shows all these files as a single log.  The separate stats.eld file tracks clears across logs.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)

(defgroup dojo nil
  "Practice one skill in a focused Kata, then return to your project."
  :group 'tools
  :prefix "dojo-")

(defcustom dojo-directory
  (expand-file-name
   "emacs/dojo"
   (or (let ((xdg (getenv "XDG_STATE_HOME")))
         (and xdg (not (string-empty-p xdg)) xdg))
       (expand-file-name "~/.local/state")))
  "Root directory for Dojo logs, exercise files, and statistics.
Practice data is always kept under this directory and outside project
repositories."
  :type 'directory
  :group 'dojo)

;;;; Data structures

(cl-defstruct (dojo-project-meta (:constructor dojo-project-meta-create)
                                 (:copier dojo-project-meta-copy))
  "Header metadata stored at the top of a project's Dojo Org log."
  title
  repo
  lang
  provider
  model
  effort
  extra-lines)

(cl-defstruct (dojo-kata (:constructor dojo-kata-create)
                         (:copier dojo-kata-copy))
  "A single Kata (or drill) attempt tracked by Dojo."
  id
  attempt-id
  status           ; symbol: active or done
  title
  project-root     ; canonical project root directory or :standalone
  project-name     ; human display name (e.g. "c-shenanigans")
  lang             ; language identifier (e.g. "c", "python", "elisp")
  origin-file      ; relative file path inside project-root, or nil
  prompt           ; learner's obstacle description
  dir              ; relative path under `dojo-directory' (trailing slash)
  solution-file    ; basename of solution file inside `dir'
  test-file        ; basename of test file inside `dir'
  recipe           ; allowlisted recipe identifier string/symbol
  test-cmd         ; display-only command string (never evaluated by shell)
  started-at       ; ISO-8601 local timestamp string
  cleared-at       ; ISO-8601 local timestamp string, or nil
  elapsed-sec      ; integer accumulated active seconds
  duration-min     ; integer minutes at clear, or nil
  retrain-of       ; original kata id when created via retrain, or nil
  instructions     ; exercise prompt and examples
  what-clicked     ; optional learner reflection note on clear
  senior-peek      ; optional Senior Peek feedback text
  apply-pointers   ; list of plain-English pointer strings
  planning-line    ; Org planning information before the property drawer
  entry-text       ; raw text after the drawer and before the first subheading
  extra-properties
  extra-sections
  hints            ; number of Mentor hints received
  solution-seen    ; non-nil once the learner read the reference solution
  tests-edited     ; non-nil when cleared with Tests changed by the learner
  selection        ; code the learner sent when asking, kept only in memory
  drill-p)         ; non-nil for disposable concept drills under drills/

;;;; Path safety and validation

(defun dojo-org-root-dir ()
  "Return the canonicalized `dojo-directory' with a trailing slash."
  (when (file-remote-p dojo-directory)
    (error "Dojo storage must be local"))
  (let* ((dir (directory-file-name (expand-file-name dojo-directory)))
         (attrs (file-attributes dir)))
    (when (and attrs (not (eq t (file-attribute-type attrs))))
      (error "Dojo storage must be a directory, not a link or file"))
    (file-name-as-directory dir)))

(defun dojo-org-canonical-root (dir)
  "Return the canonical project root for DIR, or pass through :standalone."
  (if (eq dir :standalone)
      :standalone
    (unless (and (stringp dir) (not (string-empty-p dir)))
      (error "Dojo project root must be a non-empty string: %S" dir))
    (when (or (file-remote-p dir) (string-match-p "[\r\n]" dir))
      (user-error "Dojo requires a local project directory"))
    (directory-file-name (file-truename (expand-file-name dir)))))

(defun dojo-org-project-name (root)
  "Return the display name for project ROOT or :standalone."
  (if (eq root :standalone)
      "Standalone"
    (file-name-nondirectory (directory-file-name root))))

(defun dojo-org-slugify (text &optional fallback)
  "Turn TEXT into a safe lowercase slug, or FALLBACK if empty."
  (let* ((down (downcase (or text "")))
         (clean (replace-regexp-in-string "[^a-z0-9_-]+" "-" down))
         (trimmed (replace-regexp-in-string "\\`[-_]+\\|[-_]+\\'" "" clean)))
    (if (string-empty-p trimmed)
        (or fallback "item")
      trimmed)))

(defun dojo-org-validate-basename (filename)
  "Validate that FILENAME is a safe single-component exercise filename.
Rejects absolute paths, path separators, parent traversal, leading hyphens,
and empty strings.  Returns FILENAME."
  (unless (and (stringp filename)
               (string-match-p "\\`[A-Za-z0-9_][A-Za-z0-9_.-]*\\'" filename)
               (not (string-match-p "\\.\\." filename))
               (not (member filename '("." ".."))))
    (error "Invalid Dojo exercise filename: %S" filename))
  filename)

(defun dojo-org-credential-path-p (path)
  "Return non-nil for private file names excluded from exercises and context."
  (let ((case-fold-search t))
    (string-match-p
     (rx (or (seq (or string-start "/") (or ".ssh" ".gnupg" "secrets") "/")
             (seq (or string-start "/")
                  (or (seq ".env" (or "." string-end))
                      (seq (or ".netrc" ".authinfo" ".authinfo.gpg" "auth.json"
                               "oauth_creds.json" "credentials.json" ".credentials.json")
                           string-end)
                      (seq (or "api-key" "api_key" "apikey" "private_key" "private-key"
                               "privatekey" "token" "password" "secret" "credentials")
                           (or "." string-end))
                      (seq "id_" (or "rsa" "dsa" "ecdsa" "ed25519"))))
             (seq "." (or "key" "pem" "p12" "pfx" "gpg" "age") string-end)))
     path)))

(defun dojo-org-path-inside-p (path parent)
  "Return non-nil if PATH resolves inside local PARENT, including missing paths."
  (and (not (eq parent :standalone))
       (not (file-remote-p path))
       (not (file-remote-p parent))
       (let ((root (file-name-as-directory (file-truename parent)))
             (target (file-name-as-directory (file-truename path))))
         (string-prefix-p root target))))

(defun dojo-org-context-file (root relative)
  "Return RELATIVE only if it names a safe local source file under ROOT."
  (when (and (stringp root) (stringp relative)
             (not (file-remote-p root))
             (not (file-name-absolute-p relative))
             (not (string-match-p "[\r\n\0]" relative))
             (not (member ".." (split-string relative "/"))))
    (let ((file (expand-file-name relative root)))
      (when (and (dojo-org-path-inside-p file root)
                 (file-regular-p file) (file-readable-p file)
                 (eql (file-attribute-link-number (file-attributes file)) 1)
                 (not (dojo-org-credential-path-p relative))
                 (not (dojo-org-credential-path-p (file-truename file))))
        relative))))

(defun dojo-org-storage-path (path &optional directory-p)
  "Validate PATH under Dojo storage, allowing missing components.
Reject links, special files, and non-directories in directory positions."
  (let* ((root (dojo-org-root-dir))
         (abs (directory-file-name (expand-file-name path root)))
         (dir (directory-file-name root))
         (cursor abs))
    (unless (and (not (file-remote-p abs))
                 (string-prefix-p root abs)
                 (not (string-match-p (rx (or string-start "/") ".." (or "/" string-end)) path)))
      (error "Path outside Dojo storage"))
    (while (not (equal cursor dir))
      (when-let* ((attrs (file-attributes cursor)))
        (unless (if (or directory-p (not (equal cursor abs)))
                    (eq t (file-attribute-type attrs))
                  (and (null (file-attribute-type attrs))
                       (= 1 (file-attribute-link-number attrs))
                       (file-regular-p cursor)))
          (error "Unsafe Dojo storage path: %s" cursor)))
      (setq cursor (directory-file-name (file-name-directory cursor))))
    (if directory-p (file-name-as-directory abs) abs)))

(defun dojo-org-kata-abs-dir (kata)
  "Return the validated absolute directory for this project and attempt."
  (let* ((id (dojo-org-validate-basename (dojo-kata-id kata)))
         (expected (if (dojo-kata-drill-p kata)
                       (format "drills/%s/" id)
                     (format "katas/%s/%s/"
                             (dojo-org-project-key (dojo-kata-project-root kata)) id))))
    (unless (equal (dojo-kata-dir kata) expected)
      (error "Invalid Dojo exercise directory"))
    (dojo-org-storage-path expected t)))

(defun dojo-org-resolve-exercise-file (kata filename &optional allow-dotfile)
  "Resolve FILENAME in KATA.  ALLOW-DOTFILE permits only Dojo's own files."
  (if allow-dotfile
      (unless (member filename '(".stub-snapshot" ".test-snapshot" ".reference-solution"
                                  ".submitted-solution" ".submitted-test"
                                  ".later-solution" ".later-test"))
        (error "Disallowed Dojo metadata filename: %S" filename))
    (dojo-org-validate-basename filename)
    (when (or (dojo-org-credential-path-p filename)
              (equal (dojo-kata-solution-file kata) (dojo-kata-test-file kata)))
      (error "Unsafe Dojo exercise filename")))
  (dojo-org-storage-path (expand-file-name filename (dojo-org-kata-abs-dir kata))))

(defun dojo-org-solution-path (kata)
  "Return validated absolute path to KATA's solution file."
  (dojo-org-resolve-exercise-file kata (dojo-kata-solution-file kata)))

(defun dojo-org-test-path (kata)
  "Return validated absolute path to KATA's test file."
  (dojo-org-resolve-exercise-file kata (dojo-kata-test-file kata)))

(defun dojo-org-stub-snapshot-path (kata)
  "Return validated absolute path to KATA's `.stub-snapshot' file."
  (dojo-org-resolve-exercise-file kata ".stub-snapshot" t))

(defun dojo-org-test-snapshot-path (kata)
  "Return validated absolute path to KATA's `.test-snapshot' file."
  (dojo-org-resolve-exercise-file kata ".test-snapshot" t))

(defun dojo-org-reference-path (kata)
  "Return validated absolute path to KATA's hidden reference solution."
  (dojo-org-resolve-exercise-file kata ".reference-solution" t))

(defun dojo-org-submitted-path (kata kind &optional later)
  "Return the path of the submitted file of KATA.  KIND is `solution' or `test'.
With LATER, return the path for edits made after submitting."
  (dojo-org-resolve-exercise-file
   kata (format ".%s-%s" (if later "later" "submitted") kind) t))

(defun dojo-org-read-file (path)
  "Return the text of PATH, or nil when it cannot be read."
  (when (file-readable-p path)
    (with-temp-buffer
      (insert-file-contents path)
      (buffer-string))))

(defun dojo-org-exercise-files (kata spec)
  "Return an alist of (PATH . TEXT) for the files of KATA made from SPEC."
  (let ((solution (plist-get spec :solution-code))
        (tests (plist-get spec :test-code))
        (reference (plist-get spec :reference-code)))
    (append (list (cons (dojo-org-solution-path kata) solution)
                  (cons (dojo-org-test-path kata) tests)
                  (cons (dojo-org-stub-snapshot-path kata) solution)
                  (cons (dojo-org-test-snapshot-path kata) tests))
            (when reference
              (list (cons (dojo-org-reference-path kata) reference))))))

;;;; Project keying and Org file discovery

(defun dojo-org-projects-dir ()
  "Return directory holding per-project Org files."
  (dojo-org-storage-path "projects" t))

(defun dojo-org-stats-file ()
  "Return path to `stats.eld' under `dojo-directory'."
  (dojo-org-storage-path "stats.eld"))

(defun dojo-org--read-repo-property (org-file)
  "Quickly read `#+PROPERTY: REPO ...' from ORG-FILE, or nil."
  (when (file-readable-p org-file)
    (save-match-data
      (with-temp-buffer
        (insert-file-contents org-file nil 0 4096)
        (goto-char (point-min))
        (when (re-search-forward "^#\\+PROPERTY:[ \t]+REPO[ \t]+\\(.+\\)$" nil t)
          (string-trim (match-string 1)))))))

(defun dojo-org-project-key (project-root)
  "Return a collision-free filesystem key for PROJECT-ROOT.
Uses the sanitized directory basename when unoccupied, and appends an
8-character SHA-1 hash of the canonical root when another project already
owns that basename.  Leading underscores are reserved for standalone practice."
  (if (eq project-root :standalone)
      "_standalone"
    (dojo-org--repository-key (dojo-org-canonical-root project-root))))

(defun dojo-org--repository-key (canon)
  "Find or allocate the log key for canonical repository directory CANON."
  (let* ((slug (dojo-org-slugify (file-name-nondirectory canon) "project"))
         (proj-dir (dojo-org-projects-dir))
         (found-key nil))
    ;; Reuse the log whose REPO property matches the canonical root.
    (when (file-directory-p proj-dir)
      (dolist (file (directory-files proj-dir t "\\`[[:alnum:]][[:alnum:]_-]*\\.org\\'"))
        (unless found-key
          (let ((repo (dojo-org--read-repo-property (dojo-org-storage-path file))))
            (when (and repo
                       (equal (ignore-errors (dojo-org-canonical-root repo)) canon))
              (setq found-key (file-name-base file)))))))
    (or found-key
        (let ((key slug)
              (base (format "%s-%s" slug (substring (sha1 canon) 0 8)))
              (n 1))
          (while (file-exists-p (expand-file-name (concat key ".org") proj-dir))
            (setq key (if (= n 1) base (format "%s-%d" base n))
                  n (1+ n)))
          key))))

(defun dojo-org-project-file (project-root)
  "Return absolute path to the Dojo Org log for PROJECT-ROOT."
  (if (eq project-root :standalone)
      (dojo-org-storage-path "standalone.org")
    (dojo-org-storage-path
     (expand-file-name (concat (dojo-org-project-key project-root) ".org")
                       (dojo-org-projects-dir)))))

;;;; Org serialization and parsing

(defun dojo-org-format-timestamp (&optional time)
  "Format TIME (default current time) as local ISO-8601 `YYYY-MM-DDTHH:MM:SS'."
  (format-time-string "%Y-%m-%dT%H:%M:%S" (or time (current-time))))

(defun dojo-org-format-date (&optional time)
  "Format TIME (default current time) as `YYYY-MM-DD'."
  (format-time-string "%Y-%m-%d" (or time (current-time))))

(defun dojo-org--escape-body (text)
  "Escape leading Org heading stars in TEXT so subheadings remain valid."
  (let ((s (string-trim-right (or text ""))))
    (replace-regexp-in-string "^\\(,*\\*+ \\)" ",\\1" s)))

(defun dojo-org--unescape-body (text)
  "Reverse `dojo-org--escape-body' on TEXT."
  (replace-regexp-in-string "^,\\(,*\\*+ \\)" "\\1" (string-trim-right (or text ""))))

(defun dojo-org--sanitize-prop (value)
  "Normalize VALUE to a single-line Org property value."
  (string-trim
   (replace-regexp-in-string "[\r\n]+" " " (format "%s" (or value "")))))

(defun dojo-org--insert-prop (key value)
  "Insert Org property KEY with VALUE when VALUE is non-nil and non-empty."
  (when (and value (not (equal value "")))
    (let ((str (dojo-org--sanitize-prop value)))
      (unless (string-empty-p str)
        (insert (format ":%s: %s\n" key str))))))

(defun dojo-org--render-kata (kata)
  "Render KATA as a level-1 Org entry string."
  (when (string-blank-p (or (dojo-kata-id kata) ""))
    (user-error "Missing Dojo ID in %s" (dojo-kata-title kata)))
  (with-temp-buffer
    (let ((kw (if (eq (dojo-kata-status kata) 'done) "DONE" "ACTIVE")))
      (insert (format "* %s %s\n" kw (dojo-org--sanitize-prop (dojo-kata-title kata)))))
    (when-let* ((planning (dojo-kata-planning-line kata)))
      (insert planning "\n"))
    (insert ":PROPERTIES:\n")
    (dojo-org--insert-prop "ID" (dojo-kata-id kata))
    (dojo-org--insert-prop "ATTEMPT_ID" (or (dojo-kata-attempt-id kata) (dojo-kata-id kata)))
    (dojo-org--insert-prop "LANG" (dojo-kata-lang kata))
    (unless (eq (dojo-kata-project-root kata) :standalone)
      (dojo-org--insert-prop "ORIGIN_FILE" (dojo-kata-origin-file kata)))
    (dojo-org--insert-prop "PROMPT" (dojo-kata-prompt kata))
    (dojo-org--insert-prop "DIR" (dojo-kata-dir kata))
    (dojo-org--insert-prop "SOLUTION" (dojo-kata-solution-file kata))
    (dojo-org--insert-prop "TEST_FILE" (dojo-kata-test-file kata))
    (dojo-org--insert-prop "RECIPE" (dojo-kata-recipe kata))
    (dojo-org--insert-prop "TEST_CMD" (dojo-kata-test-cmd kata))
    (dojo-org--insert-prop "STARTED_AT" (dojo-kata-started-at kata))
    (dojo-org--insert-prop "CLEARED_AT" (dojo-kata-cleared-at kata))
    (dojo-org--insert-prop "ELAPSED_SEC" (number-to-string (or (dojo-kata-elapsed-sec kata) 0)))
    (when (dojo-kata-duration-min kata)
      (dojo-org--insert-prop "DURATION_MIN" (number-to-string (dojo-kata-duration-min kata))))
    (dojo-org--insert-prop "RETRAIN_OF" (dojo-kata-retrain-of kata))
    (when (> (or (dojo-kata-hints kata) 0) 0)
      (dojo-org--insert-prop "HINTS" (dojo-kata-hints kata)))
    (dojo-org--insert-prop "SOLUTION_SEEN" (dojo-kata-solution-seen kata))
    (dojo-org--insert-prop "TESTS_EDITED" (dojo-kata-tests-edited kata))
    (dolist (line (dojo-kata-extra-properties kata))
      (insert line "\n"))
    (insert ":END:\n")
    (when-let* ((text (dojo-kata-entry-text kata)))
      (insert text)
      (unless (bolp) (insert "\n")))
    (when (and (dojo-kata-instructions kata)
               (not (string-empty-p (string-trim (dojo-kata-instructions kata)))))
      (insert "** Instructions\n")
      (insert (dojo-org--escape-body (dojo-kata-instructions kata)) "\n"))
    (when (and (dojo-kata-what-clicked kata)
               (not (string-empty-p (string-trim (dojo-kata-what-clicked kata)))))
      (insert "** What clicked\n")
      (insert (dojo-org--escape-body (dojo-kata-what-clicked kata)) "\n"))
    (when (and (dojo-kata-senior-peek kata)
               (not (string-empty-p (string-trim (dojo-kata-senior-peek kata)))))
      (insert "** Senior Peek\n")
      (insert (dojo-org--escape-body (dojo-kata-senior-peek kata)) "\n"))
    (when (dojo-kata-apply-pointers kata)
      (insert "** Apply Pointers\n")
      (dolist (ptr (dojo-kata-apply-pointers kata))
        (let ((clean (dojo-org--sanitize-prop ptr)))
          (unless (string-empty-p clean)
            (insert "- " (replace-regexp-in-string "^- +" "" clean) "\n")))))
    (dolist (section (dojo-kata-extra-sections kata))
      (insert section)
      (unless (bolp) (insert "\n")))
    (buffer-string)))

(defun dojo-org--render-project-buffer (meta katas)
  "Render full Org document for project META and KATAS."
  (with-temp-buffer
    (insert (format "#+TITLE: %s\n"
                    (or (dojo-project-meta-title meta)
                        (format "Dojo — %s"
                                (dojo-org-project-name (dojo-project-meta-repo meta))))))
    (insert "#+TODO: ACTIVE | DONE\n")
    (unless (eq (dojo-project-meta-repo meta) :standalone)
      (insert (format "#+PROPERTY: REPO %s\n"
                      (dojo-org-canonical-root (dojo-project-meta-repo meta)))))
    (when (dojo-project-meta-lang meta)
      (insert (format "#+PROPERTY: LANG %s\n" (dojo-org--sanitize-prop (dojo-project-meta-lang meta)))))
    (when (dojo-project-meta-provider meta)
      (insert (format "#+PROPERTY: PROVIDER %s\n" (dojo-org--sanitize-prop (dojo-project-meta-provider meta)))))
    (when (dojo-project-meta-model meta)
      (insert (format "#+PROPERTY: MODEL %s\n" (dojo-org--sanitize-prop (dojo-project-meta-model meta)))))
    (when (dojo-project-meta-effort meta)
      (insert (format "#+PROPERTY: EFFORT %s\n" (dojo-org--sanitize-prop (dojo-project-meta-effort meta)))))
    (dolist (line (dojo-project-meta-extra-lines meta))
      (insert line "\n"))
    (when katas
      (insert "\n")
      (dolist (kata katas)
        (insert (dojo-org--render-kata kata))))
    (buffer-string)))

(defun dojo-org--parse-pointers (text)
  "Parse Apply Pointers bullet list from TEXT into a list of strings."
  (let (res)
    (dolist (line (split-string (or text "") "\n"))
      (let ((trimmed (string-trim line)))
        (unless (string-empty-p trimmed)
          (push (replace-regexp-in-string "^[-*+] +" "" trimmed) res))))
    (nreverse res)))

(defun dojo-org--parse-entry (text project-root project-name default-lang)
  "Parse a single level-1 Org entry string TEXT into a `dojo-kata'."
  (save-match-data
    (with-temp-buffer
      (insert text)
      (goto-char (point-min))
      (unless (looking-at "^\\* \\(ACTIVE\\|DONE\\)[ \t]+\\(.+\\)$")
        (error "Malformed Dojo Org heading: %s" (buffer-substring (point) (line-end-position))))
      (let ((status (if (string= (match-string 1) "DONE") 'done 'active))
            (title (string-trim (match-string 2)))
            planning-line entry-text extra-properties extra-sections
            (props (make-hash-table :test 'equal))
            (sections (make-hash-table :test 'equal)))
        (forward-line 1)
        ;; Org combines scheduling, deadlines and closure on a single line.
        (when (looking-at-p (rx (* blank) (or "SCHEDULED" "DEADLINE" "CLOSED") ":"))
          (setq planning-line (buffer-substring-no-properties (point) (line-end-position)))
          (forward-line 1))
        ;; Saving one attempt rewrites the log.  Stop if a drawer is damaged.
        (unless (looking-at-p "^[ \t]*:PROPERTIES:[ \t]*$")
          (user-error "Missing Dojo property drawer in %s" title))
        (forward-line 1)
        (while (not (looking-at-p "^[ \t]*:END:[ \t]*$"))
          (when (or (eobp)
                    (looking-at-p (rx (+ "*") blank))
                    (looking-at-p (rx (* blank) ":LOGBOOK:" (* blank) line-end)))
            (user-error "Unclosed Dojo property drawer in %s" title))
          (if (and (looking-at "^[ \t]*:\\([A-Za-z0-9_-]+\\):[ \t]*\\(.*\\)$")
                   (member (upcase (match-string 1))
                           '("ID" "ATTEMPT_ID" "LANG" "ORIGIN_FILE" "PROMPT" "DIR"
                             "SOLUTION" "TEST_FILE" "RECIPE" "TEST_CMD" "STARTED_AT"
                             "CLEARED_AT" "ELAPSED_SEC" "DURATION_MIN" "RETRAIN_OF"
                             "HINTS" "SOLUTION_SEEN" "TESTS_EDITED"))
                   ;; Keep a repeated line instead of losing one of them.
                   (not (gethash (upcase (match-string 1)) props)))
              (puthash (upcase (match-string 1)) (string-trim (match-string 2)) props)
            (push (buffer-substring (point) (line-end-position)) extra-properties))
          (forward-line 1))
        (when (string-blank-p (or (gethash "ID" props) ""))
          (user-error "Missing Dojo ID in %s" title))
        (forward-line 1)
        (let ((start (point)))
          (if (re-search-forward "^\\*\\* " nil t)
              (beginning-of-line)
            (goto-char (point-max)))
          (when (> (point) start)
            (setq entry-text (buffer-substring-no-properties start (point)))))
        ;; Parse level-2 subheadings.
        (while (re-search-forward "^\\*\\* \\(.+\\)$" nil t)
          (let* ((start (match-beginning 0))
                 (sec-name (string-trim (match-string 1)))
                 (body-start (progn (forward-line 1) (point)))
                 (body-end (if (re-search-forward "^\\*\\* " nil t)
                               (progn (beginning-of-line) (point))
                             (point-max)))
                 (raw (buffer-substring-no-properties body-start body-end)))
            (if (and (member sec-name '("Instructions" "What clicked" "Senior Peek" "Apply Pointers"))
                     ;; A repeated section may be the learner's own.
                     (not (gethash sec-name sections)))
                (puthash sec-name (dojo-org--unescape-body raw) sections)
              (push (buffer-substring start body-end) extra-sections))))
        (let* ((id (gethash "ID" props))
               (attempt-id (or (gethash "ATTEMPT_ID" props) id))
               (elapsed-str (gethash "ELAPSED_SEC" props))
               (dur-str (gethash "DURATION_MIN" props))
               (pointers-raw (gethash "Apply Pointers" sections)))
          (dojo-kata-create
           :id id
           :planning-line planning-line
           :entry-text entry-text
           :extra-properties (nreverse extra-properties)
           :extra-sections (nreverse extra-sections)
           :attempt-id attempt-id
           :status status
           :title title
           :project-root project-root
           :project-name project-name
           :lang (or (gethash "LANG" props) default-lang)
           :origin-file (unless (eq project-root :standalone)
                          (gethash "ORIGIN_FILE" props))
           :prompt (gethash "PROMPT" props)
           :dir (gethash "DIR" props)
           :solution-file (gethash "SOLUTION" props)
           :test-file (gethash "TEST_FILE" props)
           :recipe (gethash "RECIPE" props)
           :test-cmd (gethash "TEST_CMD" props)
           :started-at (gethash "STARTED_AT" props)
           :cleared-at (gethash "CLEARED_AT" props)
           :elapsed-sec (if elapsed-str (string-to-number elapsed-str) 0)
           :duration-min (when dur-str (string-to-number dur-str))
           :retrain-of (gethash "RETRAIN_OF" props)
           :hints (string-to-number (or (gethash "HINTS" props) "0"))
           :solution-seen (and (gethash "SOLUTION_SEEN" props) t)
           :tests-edited (and (gethash "TESTS_EDITED" props) t)
           :instructions (gethash "Instructions" sections)
           :what-clicked (gethash "What clicked" sections)
           :senior-peek (gethash "Senior Peek" sections)
           :apply-pointers (when pointers-raw
                             (dojo-org--parse-pointers pointers-raw))))))))

(defun dojo-org-load-project (project-root &optional org-file)
  "Load project metadata and Katas for PROJECT-ROOT.
ORG-FILE skips the search for the project's log.
Returns a cons cell (META . KATAS).  If no log exists yet, returns a default
META and nil KATAS."
  (save-match-data
    (let* ((canon (dojo-org-canonical-root project-root))
           (name (dojo-org-project-name canon))
           (org-file (or org-file (dojo-org-project-file canon))))
      (if (not (file-readable-p org-file))
          (cons (dojo-project-meta-create
                 :title (format "Dojo — %s" name)
                 :repo canon)
                nil)
        (with-temp-buffer
          (insert-file-contents org-file)
          (goto-char (point-min))
          (let ((meta (dojo-project-meta-create :repo canon
                                                :title (format "Dojo — %s" name)))
                (katas nil)
                (first-heading nil))
            (setq first-heading (save-excursion
                                  (if (re-search-forward "^\\* " nil t)
                                      (line-beginning-position)
                                    (point-max))))
            ;; Parse file header lines before first level-1 heading.
            (save-restriction
              (narrow-to-region (point-min) first-heading)
              (goto-char (point-min))
              (while (not (eobp))
                (cond
                 ((looking-at "^#\\+TITLE:[ \t]+\\(.+\\)$")
                  (setf (dojo-project-meta-title meta) (string-trim (match-string 1))))
                 ((looking-at "^#\\+PROPERTY:[ \t]+\\(REPO\\|LANG\\|PROVIDER\\|MODEL\\|EFFORT\\)[ \t]+\\(.+\\)$")
                  (let ((k (upcase (match-string 1)))
                        (v (string-trim (match-string 2))))
                    (pcase k
                      ("REPO" (unless (eq canon :standalone)
                                (setf (dojo-project-meta-repo meta)
                                      (dojo-org-canonical-root v))))
                      ("LANG" (setf (dojo-project-meta-lang meta) v))
                      ("PROVIDER" (setf (dojo-project-meta-provider meta) v))
                      ("MODEL" (setf (dojo-project-meta-model meta) v))
                      ("EFFORT" (setf (dojo-project-meta-effort meta) v)))))
                 ((not (looking-at-p "^\\(?:#\\+TODO: ACTIVE | DONE\\|[ \t]*\\)$"))
                  (push (buffer-substring (point) (line-end-position))
                        (dojo-project-meta-extra-lines meta))))
                (forward-line 1))
              (setf (dojo-project-meta-extra-lines meta)
                    (nreverse (dojo-project-meta-extra-lines meta))))
            ;; Split and parse each level-1 heading entry.
            (goto-char first-heading)
            (while (re-search-forward "^\\* " nil t)
              (let* ((start (line-beginning-position))
                     (end (save-excursion
                            (if (re-search-forward "^\\* " nil t)
                                (line-beginning-position)
                              (point-max)))))
                (push (dojo-org--parse-entry
                       (buffer-substring-no-properties start end)
                       (dojo-project-meta-repo meta)
                       name
                       (dojo-project-meta-lang meta))
                      katas)
                (goto-char end)))
            (cons meta (nreverse katas))))))))

(defun dojo-org-load-all ()
  "Load every Kata from every log under `dojo-directory'.
Return (KATAS . PROBLEMS).  A damaged log adds one message to PROBLEMS
and does not hide the other logs."
  (let ((standalone (dojo-org-project-file :standalone))
        (dir (dojo-org-projects-dir))
        katas problems)
    (dolist (file (cons standalone
                        (and (file-directory-p dir)
                             (directory-files dir t "\\`[[:alnum:]][[:alnum:]_-]*\\.org\\'"))))
      (condition-case err
          (let* ((path (dojo-org-storage-path file))
                 (root (if (equal file standalone) :standalone
                         (or (dojo-org--read-repo-property path)
                             (error "No REPO property")))))
            (when (file-exists-p path)
              (setq katas (append katas (cdr (dojo-org-load-project root path))))))
        (error (push (format "%s: %s" (file-name-nondirectory file) (error-message-string err))
                     problems))))
    (cons katas (nreverse problems))))

(defun dojo-org--write-file-atomic (path content)
  "Write CONTENT to PATH atomically, creating parent directories."
  (let* ((abs (dojo-org-storage-path path))
         (dir (file-name-directory abs))
         tmp
         (committed nil))
    (make-directory dir t)
    (unwind-protect
        (progn
          (setq tmp (make-temp-file (expand-file-name ".dojo-tmp-" dir)))
          (let ((coding-system-for-write 'utf-8-unix))
            (with-temp-file tmp
              (insert content)))
          (rename-file tmp abs t)
          (setq committed t)
          abs)
      (unless committed
        (when (and tmp (file-exists-p tmp))
          (ignore-errors (delete-file tmp)))))))

(defun dojo-org-save-project (project-root meta katas)
  "Persist META and KATAS to PROJECT-ROOT's Dojo Org log."
  (let* ((canon (dojo-org-canonical-root project-root))
         (org-file (dojo-org-project-file canon)))
    (when-let* ((buf (get-file-buffer org-file))
                ((buffer-modified-p buf)))
      (user-error "Save your edits to the Dojo Org log first"))
    (setf (dojo-project-meta-repo meta) canon)
    (dojo-org--write-file-atomic
     org-file
     (dojo-org--render-project-buffer meta katas))
    org-file))

(defun dojo-org-save-kata (kata &optional meta-updates)
  "Insert or update KATA in its project's Dojo Org log.
If an entry with the same `:id' already exists, update it in place; otherwise
prepend the new KATA to the project log.  Optional META-UPDATES is a plist
with keys `:lang', `:provider', `:model', `:effort'."
  (let* ((canon (dojo-org-canonical-root (dojo-kata-project-root kata)))
         (loaded (dojo-org-load-project canon))
         (meta (car loaded))
         (katas (cdr loaded))
         (found nil))
    (setf (dojo-kata-project-root kata) canon)
    (when (eq canon :standalone)
      (setf (dojo-kata-origin-file kata) nil))
    (when (or (eq canon :standalone) (not (dojo-kata-project-name kata)))
      (setf (dojo-kata-project-name kata) (dojo-org-project-name canon)))
    (unless (dojo-kata-attempt-id kata)
      (setf (dojo-kata-attempt-id kata) (dojo-kata-id kata)))
    (when (plist-get meta-updates :lang)
      (setf (dojo-project-meta-lang meta) (plist-get meta-updates :lang)))
    (when (plist-get meta-updates :provider)
      (setf (dojo-project-meta-provider meta) (plist-get meta-updates :provider)))
    (when (plist-get meta-updates :model)
      (setf (dojo-project-meta-model meta) (plist-get meta-updates :model)))
    (when (plist-get meta-updates :effort)
      (setf (dojo-project-meta-effort meta) (plist-get meta-updates :effort)))
    (setq katas
          (mapcar (lambda (existing)
                    (if (equal (dojo-kata-id existing) (dojo-kata-id kata))
                        (progn
                          (setq found t)
                          ;; Keep Org edits made after this workspace opened.
                          (setf (dojo-kata-planning-line kata) (dojo-kata-planning-line existing)
                                (dojo-kata-entry-text kata) (dojo-kata-entry-text existing)
                                (dojo-kata-extra-properties kata) (dojo-kata-extra-properties existing)
                                (dojo-kata-extra-sections kata) (dojo-kata-extra-sections existing))
                          kata)
                      existing))
                  katas))
    (unless found
      (setq katas (cons kata katas)))
    (dojo-org-save-project canon meta katas)
    kata))

(defun dojo-org-find-kata (project-root kata-id)
  "Find and return the `dojo-kata' with KATA-ID in PROJECT-ROOT, or nil."
  (seq-find (lambda (k) (equal (dojo-kata-id k) kata-id))
            (cdr (dojo-org-load-project project-root))))

(defun dojo-org-update-kata (kata &rest fields)
  "Set FIELDS, a plist of (SLOT VALUE), on KATA and its entry in the log.
Keep every other field of the entry as it is on disk."
  (let ((disk (unless (dojo-kata-drill-p kata)
                (dojo-org-find-kata (dojo-kata-project-root kata) (dojo-kata-id kata)))))
    (when disk
      (cl-loop for (slot value) on fields by #'cddr
               do (setf (cl-struct-slot-value 'dojo-kata slot disk) value))
      (dojo-org-save-kata disk))
    (cl-loop for (slot value) on fields by #'cddr
             do (setf (cl-struct-slot-value 'dojo-kata slot kata) value))))

(defun dojo-org-update-elapsed (kata elapsed-sec)
  "Update only `:elapsed-sec' on KATA's on-disk Org entry."
  (dojo-org-update-kata kata 'elapsed-sec elapsed-sec))

;;;; Exercise file creation and retraining

(defun dojo-org-generate-kata-id (project-root title &optional time)
  "Generate a unique Kata ID under PROJECT-ROOT for TITLE."
  (let* ((date (dojo-org-format-date time))
         (slug (dojo-org-slugify title "kata"))
         (base (format "%s-%s" date slug))
         (existing-ids (mapcar #'dojo-kata-id (cdr (dojo-org-load-project project-root))))
         (proj-key (dojo-org-project-key project-root))
         (candidate base)
         (n 2))
    (while (or (member candidate existing-ids)
               (file-exists-p
                (expand-file-name (format "katas/%s/%s" proj-key candidate)
                                  (dojo-org-root-dir))))
      (setq candidate (format "%s-%d" base n)
            n (1+ n)))
    candidate))

(defun dojo-org-create-kata (spec)
  "Validate SPEC plist, create exercise files under `dojo-directory', and save.

Required keys in SPEC:
  :project-root, :title, :lang, :solution-file, :test-file,
  :solution-code, :test-code, :instructions, :recipe

Optional keys:
  :id, :origin-file, :selection, :prompt, :test-cmd, :started-at,
  :retrain-of, :reference-code, :meta-updates

Use :standalone for :project-root to practice without a repository.
Standalone exercises ignore :origin-file.

Return the saved `dojo-kata'."
  (let* ((project-root (dojo-org-canonical-root (plist-get spec :project-root)))
         (project-name (dojo-org-project-name project-root))
         (title (plist-get spec :title))
         (lang (plist-get spec :lang))
         (sol-file (dojo-org-validate-basename (plist-get spec :solution-file)))
         (test-file (dojo-org-validate-basename (plist-get spec :test-file)))
         (sol-code (plist-get spec :solution-code))
         (test-code (plist-get spec :test-code))
         (instructions (plist-get spec :instructions))
         (recipe (plist-get spec :recipe)))
    ;; Validate before creating any directories or files.
    (when (dojo-org-path-inside-p (dojo-org-root-dir) project-root)
      (error "Dojo storage must be outside the learner project"))
    (unless (and (stringp title) (not (string-empty-p (string-trim title))))
      (error "Kata requires a non-empty :title"))
    (unless (and (stringp lang) (not (string-blank-p lang))
                 (not (string-match-p "[\r\n]" lang)))
      (error "Kata requires a non-empty :lang"))
    (unless (and (stringp sol-code) (stringp test-code))
      (error "Kata requires :solution-code and :test-code strings"))
    (unless (and (stringp instructions) (not (string-empty-p (string-trim instructions))))
      (error "Kata requires non-empty :instructions"))
    (unless (and recipe (not (equal recipe "")))
      (error "Kata requires a supported :recipe"))
    (when (equal sol-file test-file)
      (error "Solution and test filenames must differ: %s" sol-file))
    (let* ((proj-key (dojo-org-project-key project-root))
           (id (or (plist-get spec :id)
                   (dojo-org-generate-kata-id project-root title)))
           (rel-dir (format "katas/%s/%s/" proj-key (dojo-org-validate-basename id)))
           (kata (dojo-kata-create
                  :id id
                  :attempt-id (or (plist-get spec :attempt-id) id)
                  :status 'active
                  :title (string-trim title)
                  :project-root project-root
                  :project-name project-name
                  :lang lang
                  :origin-file (unless (eq project-root :standalone)
                                 (plist-get spec :origin-file))
                  :prompt (plist-get spec :prompt)
                  :dir rel-dir
                  :solution-file sol-file
                  :test-file test-file
                  :recipe (if (symbolp recipe) (symbol-name recipe) recipe)
                  :test-cmd (plist-get spec :test-cmd)
                  :started-at (or (plist-get spec :started-at)
                                  (dojo-org-format-timestamp))
                  :elapsed-sec 0
                  :retrain-of (plist-get spec :retrain-of)
                  :selection (plist-get spec :selection)
                  :instructions instructions)))
      (when (and (plist-get spec :id) (dojo-org-find-kata project-root id))
        (error "Dojo attempt already exists"))
      (let* ((dir (directory-file-name (dojo-org-kata-abs-dir kata)))
             (files (dojo-org-exercise-files kata spec))
             saved)
        (make-directory (file-name-directory dir) t)
        (make-directory dir)
        (unwind-protect
            (progn
              (dolist (file files)
                (dojo-org--write-file-atomic (car file) (cdr file)))
              (let ((inhibit-quit t))
                (setq saved (dojo-org-save-kata kata (plist-get spec :meta-updates)))))
          (unless saved
            (dolist (file files)
              (ignore-errors (delete-file (dojo-org-storage-path (car file)))))
            (ignore-errors (delete-directory dir))))))))

(defun dojo-org-retrain-kata (orig-kata &optional time)
  "Create a fresh active attempt from ORIG-KATA without altering history.
Restores the original stub from `.stub-snapshot' and original tests from
`.test-snapshot' (falling back to the existing test file) into a new exercise
directory, leaving ORIG-KATA's DONE entry and files untouched."
  (let* ((stub-path (dojo-org-stub-snapshot-path orig-kata))
         (test-snap (dojo-org-test-snapshot-path orig-kata))
         (test-path (if (file-readable-p test-snap)
                        test-snap
                      (dojo-org-test-path orig-kata)))
         (stub-code (or (dojo-org-read-file stub-path)
                        (error "Missing .stub-snapshot for Kata %s" (dojo-kata-id orig-kata))))
         (test-code (or (dojo-org-read-file test-path)
                        (error "Missing test file for Kata %s" (dojo-kata-id orig-kata))))
         (new-id (dojo-org-generate-kata-id (dojo-kata-project-root orig-kata)
                                            (dojo-kata-title orig-kata)
                                            time)))
    (dojo-org-create-kata
     (list :id new-id
           :attempt-id new-id
           :project-root (dojo-kata-project-root orig-kata)
           :title (dojo-kata-title orig-kata)
           :lang (dojo-kata-lang orig-kata)
           :origin-file (dojo-kata-origin-file orig-kata)
           :prompt (dojo-kata-prompt orig-kata)
           :solution-file (dojo-kata-solution-file orig-kata)
           :test-file (dojo-kata-test-file orig-kata)
           :solution-code stub-code
           :test-code test-code
           :reference-code (dojo-org-read-file (dojo-org-reference-path orig-kata))
           :instructions (dojo-kata-instructions orig-kata)
           :recipe (dojo-kata-recipe orig-kata)
           :test-cmd (dojo-kata-test-cmd orig-kata)
           :started-at (dojo-org-format-timestamp time)
           :retrain-of (or (dojo-kata-retrain-of orig-kata)
                           (dojo-kata-id orig-kata))))))

;;;; Clear counts (stats.eld)

(defun dojo-org-load-stats ()
  "Load statistics plist from `stats.eld', or return an empty default."
  (let ((file (dojo-org-stats-file)))
    (if (not (file-readable-p file))
        (list :version 1 :clears nil)
      (with-temp-buffer
        (insert-file-contents file)
        (goto-char (point-min))
        (condition-case nil
            (let* ((read-circle nil)
                   (data (read (current-buffer))))
              (if (and (proper-list-p data) (plist-member data :clears)
                       (proper-list-p (plist-get data :clears)))
                  data
                (list :version 1 :clears nil)))
          (error (list :version 1 :clears nil)))))))

(defun dojo-org-save-stats (stats)
  "Persist STATS plist to `stats.eld'."
  (let ((print-length nil)
        (print-level nil))
    (dojo-org--write-file-atomic
     (dojo-org-stats-file)
     (concat ";; -*- lisp-data -*-\n"
             (pp-to-string stats)))))

(defun dojo-org-record-clear (kata &optional time kind)
  "Record a clear for KATA in `stats.eld' at TIME (default now).
KIND defaults to `kata' (can also be `drill').
Counts each attempt at most once: returns non-nil if newly recorded, or nil
if this attempt was already counted."
  (let* ((stats (dojo-org-load-stats))
         (clears (plist-get stats :clears))
         (canon (dojo-org-canonical-root (dojo-kata-project-root kata)))
         (attempt-id (or (dojo-kata-attempt-id kata) (dojo-kata-id kata)))
         (already (seq-some
                   (lambda (entry)
                     (and (proper-list-p entry)
                          (equal (plist-get entry :project) canon)
                          (equal (plist-get entry :attempt-id) attempt-id)))
                   clears)))
    (if already
        nil
      (let* ((now (or time (current-time)))
             (entry (list :id (dojo-kata-id kata)
                          :attempt-id attempt-id
                          :project canon
                          :kind (or kind 'kata)
                          :date (dojo-org-format-date now)
                          :cleared-at (dojo-org-format-timestamp now))))
        (setq stats (plist-put stats :version 1))
        (setq stats (plist-put stats :clears (cons entry clears)))
        (dojo-org-save-stats stats)
        entry))))

(defun dojo-org-total-cleared ()
  "Return the number of cleared Kata attempts, without concept drills."
  (length
   (seq-uniq
    (cl-loop for entry in (plist-get (dojo-org-load-stats) :clears)
             for id = (and (proper-list-p entry)
                           (or (plist-get entry :attempt-id) (plist-get entry :id)))
             when (and id (not (eq (plist-get entry :kind) 'drill)))
             collect (cons (plist-get entry :project) id)))))

(provide 'dojo-org)
;;; dojo-org.el ends here
