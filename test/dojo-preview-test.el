;;; dojo-preview-test.el --- Streamed field preview tests -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(require 'seq)
(require 'dojo-preview)

(defun dojo-preview-test--events (&rest chunks)
  "Collect preview events from CHUNKS in arrival order."
  (let ((state (dojo-preview-create)) events)
    (dolist (chunk chunks)
      (dojo-preview-feed state chunk
                         (lambda (field value) (push (list field value) events))))
    (nreverse events)))

(ert-deftest dojo-preview-split-escapes-and-fences ()
  "Decoding must not depend on where tokens or escapes are split."
  (let ((text (concat "```json\n{\"ti\\u0074le\" : \"文字 \\uD83C\\uDF1F\","
                      "\"instructions\":\"a\\n\\\"b\\\" \\\\c\\/d\","
                      "\"primer\":\"\",\"question\":\"Why?\","
                      "\"goal\":\"Practice\",\"checks\":\"Count\"}\n```"))
        (expected '(("title" nil) ("title" "文字 🌟")
                    ("instructions" nil) ("instructions" "a\n\"b\" \\c/d")
                    ("primer" nil) ("primer" "")
                    ("question" nil) ("question" "Why?")
                    ("goal" nil) ("goal" "Practice")
                    ("checks" nil) ("checks" "Count"))))
    (should (equal expected (dojo-preview-test--events text)))
    (should (equal expected (apply #'dojo-preview-test--events
                                  (mapcar #'char-to-string text))))))

(ert-deftest dojo-preview-announces-value-before-completion ()
  (let ((state (dojo-preview-create)) events)
    (let ((receive (lambda (field value) (push (list field value) events))))
      (dojo-preview-feed state "{\"title\": " receive)
      (should-not events)
      (dojo-preview-feed state "\"A" receive)
      (should (equal events '(("title" nil))))
      (dojo-preview-feed state "B\"" receive)
      (should (equal events '(("title" "AB") ("title" nil)))))))

(ert-deftest dojo-preview-skips-sensitive-and-nested-values ()
  (should
   (equal
    (dojo-preview-test--events
     "{\"solution_code\":\"\\\"title\\\":\\\"hidden\\\" }\","
     "\"" (make-string 500 ?x) "\":{\"title\":\"nested\"},"
     "\"test_code\":\"private\",\"test_cmd\":\"secret\",\"solution_file\":\"private.c\","
     "\"tool\":{\"title\":\"nested\",\"a\":[{\"question\":\"ignore ] } \\\"\"}]},"
     "\"pointers\":[{\"goal\":\"hidden\"}],\"verdict\":\"faulty\","
     "\"explanation\":\"private\",\"corrected_assertion\":\"assert(false)\","
     "\"checks\":[\"ignored\"],\"primer\":null,\"other\":-1.0e3,\"flag\":false,"
     "\"title\":\"Visible\"} {\"question\":\"second object\"}")
    '(("solution_code" nil) ("test_code" nil) ("pointers" nil) ("verdict" nil)
      ("explanation" nil) ("corrected_assertion" nil) ("checks" nil)
      ("primer" nil) ("title" nil) ("title" "Visible")))))

(ert-deftest dojo-preview-bounds-and-truncation ()
  "A cut through an escaped surrogate pair retains only its complete prefix."
  (let* ((prefix (make-string 1013 ?x))
         (events (dojo-preview-test--events
                  "{\"instructions\":\"" prefix "\\uD83C\\uDF1F"
                  (make-string 5000 ?x) "\",\"title\":\"Next\"}")))
    (should (equal events
                   `(("instructions" nil) ("instructions" ,(concat prefix "…"))
                     ("title" nil) ("title" "Next")))))
  (let ((state (dojo-preview-create)))
    (dojo-preview-feed state "{\"solution_code\":\"secret" #'ignore)
    (should-not (dojo-preview-chars state))
    (dojo-preview-feed state (make-string 600000 ?a) #'ignore)
    (should (eq (dojo-preview-phase state) 'done))
    (should-not (dojo-preview-chars state))))

(ert-deftest dojo-preview-malformed-and-incomplete ()
  (dolist (text '("[{\"title\":\"nested\"}]"
                  "{\"bad\":[{\"x\":1],\"title\":\"misleading\"}"
                  "{\"title\":\"unfinished"
                  "{\"title\":\"\\uD800\"}"
                  "{\"title\":\"\\q\"}"))
    (should-not (seq-some #'cadr (dojo-preview-test--events text)))))

(provide 'dojo-preview-test)
;;; dojo-preview-test.el ends here
