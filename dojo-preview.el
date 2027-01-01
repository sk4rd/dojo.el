;;; dojo-preview.el --- Incremental field previews for Dojo -*- lexical-binding: t; -*-

;; Copyright (C) 2026 dojo.el contributors

;;; Commentary:

;; Observe a single streamed JSON object.  Keep only a key or a short
;; prefix of a display field.  The normal response validator still checks
;; the complete object before Dojo uses it.

;;; Code:

(require 'cl-lib)

(defconst dojo-preview--display-fields
  '("title" "instructions" "question" "primer" "goal" "checks"))

(defconst dojo-preview--stage-fields
  '("reference_solution" "solution_code" "test_code" "pointers" "verdict" "explanation" "corrected_assertion"))

(defconst dojo-preview--key-limit 128
  "Maximum raw key length, allowing Unicode escapes for every known field.")

(defconst dojo-preview--text-limit 1024
  "Maximum raw length retained for one preview string.")

(cl-defstruct (dojo-preview (:constructor dojo-preview-create))
  (phase 'start) field seen stack escaped chars (size 0) (remaining 524288))

(defun dojo-preview--decode (chars truncated)
  "Decode a JSON string from reversed CHARS, possibly TRUNCATED.
A cut can leave up to eleven bytes of an unfinished Unicode surrogate pair."
  (let* ((raw (apply #'string (nreverse chars)))
         (end (length raw))
         (minimum (if truncated (max 0 (- end 11)) end))
         value)
    (while (and (not value) (>= end minimum))
      (setq value (ignore-errors
                    (aref (json-parse-string (concat "[\"" (substring raw 0 end) "\"]")) 0)))
      (cl-decf end))
    (when value
      (if truncated (concat value "…") value))))

(defun dojo-preview-feed (state text callback)
  "Feed the next chunk TEXT to preview STATE.
Call CALLBACK with (FIELD nil) when a recognized top-level value starts,
then (FIELD STRING) for completed display strings only.  Stop at the first
object, a malformed structure or the preview size limit."
  (cl-symbol-macrolet ((phase (dojo-preview-phase state))
                       (field (dojo-preview-field state))
                       (stack (dojo-preview-stack state))
                       (escaped (dojo-preview-escaped state))
                       (chars (dojo-preview-chars state))
                       (size (dojo-preview-size state)))
    (let ((i 0)
          (end (min (length text) (dojo-preview-remaining state))))
      (when (< end (length text))
        (setq text (substring-no-properties text 0 end)))
      (while (and (< i end) (not (eq phase 'done)))
        (let* ((ch (aref text i))
               (space (memq ch '(?\s ?\t ?\r ?\n))))
          (cl-incf i)
          (when (and (eq phase 'value) field (not space))
            (push field (dojo-preview-seen state))
            (funcall callback field nil))
          (cond
           ((memq phase '(name display skip))
            (cond
             ((< ch 32) (setq phase 'done))
             ((and (not escaped) (= ch ?\"))
              (pcase phase
                ('name
                 (let ((key (and (<= size dojo-preview--key-limit)
                                 (dojo-preview--decode chars nil))))
                   (setq field (and (or (member key dojo-preview--display-fields)
                                        (member key dojo-preview--stage-fields))
                                    (not (member key (dojo-preview-seen state)))
                                    key)
                         phase (if (or key (> size dojo-preview--key-limit)) 'colon 'done))))
                ('display
                 (setq phase 'after)
                 (when-let* ((value (dojo-preview--decode chars (> size dojo-preview--text-limit))))
                   (funcall callback field value)))
                ('skip (setq phase (if stack 'nested 'after))))
              (setq chars nil size 0))
             (t
              (setq escaped (and (not escaped) (= ch ?\\)))
              (unless (eq phase 'skip)
                (cl-incf size)
                (when (<= size (if (eq phase 'name) dojo-preview--key-limit
                                 dojo-preview--text-limit))
                  (push ch chars)))
              ;; Jump over long stretches of ignored source in one scan.
              (when (and (not escaped)
                         (or (eq phase 'skip) (> size dojo-preview--text-limit)))
                (setq i (or (save-match-data
                              (string-match (rx (any "\x00-\x1f\"\\")) text i))
                            end))))))
           (space)
           ((eq phase 'start)
            ;; Accept a Markdown fence before the object, never an array.
            (cond ((= ch ?{) (setq phase 'key))
                  ((memq ch '(?\[ ?\")) (setq phase 'done))))
           ((eq phase 'key) (setq phase (if (= ch ?\") 'name 'done)))
           ((eq phase 'colon) (setq phase (if (= ch ?:) 'value 'done)))
           ((and (memq phase '(value nested)) (memq ch '(?{ ?\[)))
            (if (>= (length stack) 64)
                (setq phase 'done)
              (push (if (= ch ?{) ?} ?\]) stack)
              (setq phase 'nested)))
           ((eq phase 'nested)
            (cond ((= ch ?\") (setq phase 'skip))
                  ((memq ch '(?} ?\]))
                   (cond ((/= ch (pop stack)) (setq phase 'done))
                         ((null stack) (setq phase 'after))))))
           ((eq phase 'value)
            (setq phase (cond ((= ch ?\")
                               (if (member field dojo-preview--display-fields) 'display 'skip))
                              ((or (<= ?0 ch ?9) (memq ch '(?- ?t ?f ?n))) 'atom)
                              (t 'done))))
           ((= ch ?,) (setq phase 'key))
           ((and (eq phase 'atom)
                 (or (<= ?0 ch ?9) (memq ch '(?+ ?- ?. ?e ?E ?a ?l ?s ?u ?r)))))
           (t (setq phase 'done)))))
      (cl-decf (dojo-preview-remaining state) i)
      (when (zerop (dojo-preview-remaining state))
        (setq phase 'done))
      (when (eq phase 'done)
        (setq chars nil stack nil)))))

(provide 'dojo-preview)
;;; dojo-preview.el ends here
